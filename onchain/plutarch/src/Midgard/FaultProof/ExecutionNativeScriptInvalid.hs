{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Execution-native-script-invalid fault-proof family (P074): ports
@onchain/aiken/lib/midgard/fraud-proofs/execution-native-script-invalid/{types,entry,lookup,signers,evaluate,spend-rank,terminal}.ak@
and all seven validators under
@onchain/aiken/validators/fraud-proofs/execution-native-script-invalid/@:

* @family_entry.main@: forwards @BoundIndexV1@ to @purpose_select@ (@Observe@)
  or @spend_key@ (@SpendKey@), or closes directly to @terminal@ with
  @NoExecution@ for an invalid recorded coordinate (@Contradict@) or an
  out-of-range observer/spend ordinal (@ObserveAbsent@, @SpendAbsent@).
* @lookup.main@: resolves an absent selected purpose (@Resolve@) or authenticates
  the source MPF entry (@Lookup@), routing absent/non-native sources to
  @terminal@ and native sources to @signers@ with the compact validity bounds.
* @signers.main@: builds the address-witness signer frontier across field 7
  (@address_witnesses@, fixed stride 103) and hands off to @evaluate@.
* @evaluate.main@: paged native-script evaluation over authenticated
  @ChunkProofV1@ windows, carried @NativeScriptFrameV1@ stack frames, and
  address-witness signer frontier queries, terminating at @terminal@.
* @spend_key.main@: opens a key-locked spend input and ranks its first batch
  across field 0, handing off to @spend_rank@.
* @spend_rank.main@: advances the spend-rank walk across field 0 (@Scan@) and
  proves the key-locked spend matches the recorded coordinate (@Finish@).
* @terminal.main@: finalizes into a fraud proof when the recorded coordinate
  is contradicted or a false native evaluation beats the leaf under phase-9
  @ExecutionFault(_, NativeScriptEvaluation)@ precedence.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/execution-native-script-invalid/@
decodes only step datums (@ExecutionNativeScriptInvalid*Datum@), never any
spend redeemer. Every written output datum matches the canonical wire layout
verbatim, and spend redeemers are read by position (D1).
-}
module Midgard.FaultProof.ExecutionNativeScriptInvalid (
  -- * Constants
  executionNativeScriptFalseTag,
  nativeLanguageTag,
  nativeScriptEvaluationSubcheck,

  -- * Validators
  executionNativeScriptInvalidFamilyEntry,
  executionNativeScriptInvalidLookup,
  executionNativeScriptInvalidSigners,
  executionNativeScriptInvalidEvaluate,
  executionNativeScriptInvalidSpendKey,
  executionNativeScriptInvalidSpendRank,
  executionNativeScriptInvalidTerminal,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.DirectScriptDerivation.Core (
  ppurposeWorkersLookupV1,
  purposeObserve,
  purposeSpend,
 )
import Midgard.FaultProof.DirectScriptDerivation.Purpose (
  padvanceSpendRankV1,
  pfoldSpendRankV1,
  pspendCredentialInViewV1,
 )
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (scanBatch)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor, WitnessAnchor),
  addressWitnessesFieldIndex,
  popenedFieldView,
  popenedFieldWalk,
  requiredObserversFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.FirstFault (
  ExecutionFaultPosition (ExecutionFaultPosition),
  LaterFaultPosition (ExecutionFault),
  PurposeCoordinate (PurposeCoordinate),
  pleafAdmitsLaterFault,
  ppurposeCoordinateIsValid,
 )
import Midgard.FaultProof.NativeScriptEval (
  PWalkOut (..),
  pencodePending,
  pfoldrFramesV1,
  prunNativeScriptEval,
 )
import Midgard.FaultProof.Step (Move (..), classicStep, finalizer, indexedStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (pterminalContradictionV1)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Compact.Source (pdecodeTxCompactViewV1)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..), pfieldItemCount)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete)
import Midgard.Lib.NativeTx.MachineWalk.Opening (pfieldWalkCheckpointHash)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (pappendLeaf, pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))

-- Constants -------------------------------------------------------------------

-- | Constructor index of @RejectionReasonV1.ExecutionNativeScriptFalse@ (phase 9).
executionNativeScriptFalseTag :: Integer
executionNativeScriptFalseTag = 38

-- | @script_proof_v1.language_tag(NativeCardanoScript)@.
nativeLanguageTag :: Integer
nativeLanguageTag = 0

-- | @ExecutionSubcheckV1.NativeScriptEvaluation@ (subcheck 1).
nativeScriptEvaluationSubcheck :: Integer
nativeScriptEvaluationSubcheck = 1

-- | Fixed stride of field 7 (@address_witnesses@): @58 65@ wrapper + 101-byte item.
addressWitnessStride :: Integer
addressWitnessStride = 103

-- Shared state constructors & coordinate reader -------------------------------

-- | @entry.recorded_coordinate_v1(bound)@: yields @(coordData, kind, index)@.
precordedCoordinateV1 ::
  Term s PData ->
  (Term s PData -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
precordedCoordinateV1 boundD k =
  let subjectD = pat 0 (pconstrFields boundD)
   in pconstr (pat 5 (pconstrFields subjectD)) $ \optTag optFs ->
        pguard (optTag #== 0) $
          pconstr (pat 0 optFs) $ \rTag rFs ->
            pguard (rTag #== pconstant executionNativeScriptFalseTag) $
              pfieldsN 2 rFs $ \case
                [kindD, idxD] -> \_ ->
                  k (pconstrOf 0 [kindD, idxD]) (pasInt # kindD) (pasInt # idxD)
                _ -> \_ -> perror

-- | @FinalV1 { bound, fact: NoExecution { coordinate } }@.
pfinalNoExecution :: Term s PData -> Term s PData -> Term s PData
pfinalNoExecution boundD coordD = pconstrOf 0 [boundD, pconstrOf 0 [coordD]]

-- | @FinalV1 { bound, fact: Evaluated { coordinate, satisfied } }@.
pfinalEvaluated :: Term s PData -> Term s PData -> Term s PBool -> Term s PData
pfinalEvaluated boundD coordD sat = pconstrOf 0 [boundD, pconstrOf 1 [coordD, pboolData sat]]

-- =============================================================================
-- 1. family_entry.main
--    params: purpose_select_hash, spend_key_hash, terminal_hash,
--            thread_policy, certificate_policy

executionNativeScriptInvalidFamilyEntry ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
executionNativeScriptInvalidFamilyEntry = plam $ \purposeSelectHashD spendKeyHashD terminalHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest boundIndexD move ->
        let boundD = pat 0 (pconstrFields boundIndexD)
            -- Share one compiled body-field door across ObserveAbsent and SpendAbsent.
            checkAbsent = plam $ \fieldIdx expectedKind openingD ->
              plet boundD $ \b ->
                precordedCoordinateV1 b $ \coordD cKind cIdx ->
                  pats [2, 3] (pconstrFields (pat 0 (pconstrFields b))) $ \case
                    [sourceKindD, txIdD] ->
                      popenedFieldView
                        openingD
                        (BodyAnchor (pasByteStr # txIdD) (pasInt # sourceKindD))
                        fieldIdx
                        (pasList # move.field txReferenceInputs)
                        (pasByteStr # certPolicyD)
                        $ \view ->
                          cKind #== expectedKind
                            #&& pfieldItemCount view #<= cIdx
                            #&& move.nextHash #== pasByteStr # terminalHashD
                            #&& move.nextState #== pfinalNoExecution b coordD
                    _ -> perror
         in plet checkAbsent $ \absentDoor ->
              pcaseInt
                arm
                [ -- 0: Observe
                  move.nextHash #== pasByteStr # purposeSelectHashD #&& move.nextState #== boundIndexD
                , -- 1: Contradict
                  plet boundD $ \b ->
                    precordedCoordinateV1 b $ \coordD cKind cIdx ->
                      pinvert (ppurposeCoordinateIsValid (PurposeCoordinate cKind cIdx))
                        #&& move.nextHash #== pasByteStr # terminalHashD
                        #&& move.nextState #== pfinalNoExecution b coordD
                , -- 2: ObserveAbsent { opening }
                  absentDoor # pconstant requiredObserversFieldIndex # pconstant purposeObserve # pat 0 rest
                , -- 3: SpendAbsent { opening }
                  absentDoor # pconstant spendInputsFieldIndex # pconstant purposeSpend # pat 0 rest
                , -- 4: SpendKey
                  move.nextHash #== pasByteStr # spendKeyHashD #&& move.nextState #== boundIndexD
                ]
    )
    ctx

-- =============================================================================
-- 2. lookup.main
--    params: signers_hash, terminal_hash, thread_policy

executionNativeScriptInvalidLookup ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
executionNativeScriptInvalidLookup = plam $ \signersHashD terminalHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \arm rest selectionD move ->
        pfieldsN 4 (pconstrFields selectionD) $ \case
          [boundD, _sourceIdxD, coordD, purposeOptD] -> \_ ->
            let noNative =
                  move.nextHash #== pasByteStr # terminalHashD
                    #&& move.nextState #== pfinalNoExecution boundD coordD
             in pcaseInt
                  arm
                  [ -- 0: Resolve
                    pisNone # purposeOptD #&& noNative
                  , -- 1: Lookup { source, proof }
                    pfieldsN 2 rest $ \case
                      [sourceOptD, proofD] -> \_ ->
                        ppurposeWorkersLookupV1 selectionD sourceOptD (pasList # proofD) $ \_ mSrc ->
                          case mSrc of
                            Nothing -> noNative
                            Just srcD ->
                              pfieldsN 7 (pconstrFields srcD) $ \case
                                [_, _, _, langTagD, _, _, itemCommD] -> \_ ->
                                  pif
                                    (pasInt # langTagD #== pconstant nativeLanguageTag)
                                    ( pfieldsN 2 (pconstrFields boundD) $ \case
                                        [subjectD, compactD] -> \_ ->
                                          pdecodeTxCompactViewV1
                                            (pasInt # pat 2 (pconstrFields subjectD))
                                            (pasByteStr # compactD)
                                            $ \view ->
                                              move.nextHash #== pasByteStr # signersHashD
                                                #&& move.nextState
                                                  #== pconstrOf
                                                    0
                                                    [ boundD
                                                    , coordD
                                                    , itemCommD
                                                    , pI view.body.validityIntervalStart
                                                    , pI view.body.validityIntervalEnd
                                                    , pconstant (I 0)
                                                    , pconstant (List [])
                                                    , pconstant (I 0)
                                                    , pconstant (I 0)
                                                    , pconstant (B "")
                                                    , pconstant (I 0)
                                                    , pconstant (Constr 1 [])
                                                    ]
                                        _ -> \_ -> perror
                                    )
                                    noNative
                                _ -> \_ -> perror
                      _ -> \_ -> perror
                  , -- 2: LookupScan
                    perror
                  ]
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 3. signers.main
--    params: evaluate_hash, thread_policy, certificate_policy

executionNativeScriptInvalidSigners ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
executionNativeScriptInvalidSigners = plam $ \evaluateHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest stateD move ->
        pguard (arm #== 0) $
          pfieldsN 2 rest $ \case
            [openingD, budgetD] -> \_ ->
              plet (pasInt # budgetD) $ \budget ->
                pguard (0 #< budget) $
                  pfieldsN 12 (pconstrFields stateD) $ \case
                    [boundD, coordD, itemCommD, vStartD, vEndD, sCntD, sPeaksD, totLenD, curD, stRootD, stDepthD, pendD] -> \_ ->
                      pfieldsN 2 (pconstrFields boundD) $ \case
                        [subjectD, compactD] -> \_ ->
                          pats [2, 3] (pconstrFields subjectD) $ \case
                            [sourceKindD, txIdD] ->
                              plet (pasInt # sourceKindD) $ \sourceKind ->
                                pdecodeTxCompactViewV1 sourceKind (pasByteStr # compactD) $ \compactView ->
                                  popenedFieldView
                                    openingD
                                    (WitnessAnchor (pasByteStr # txIdD) compactView.witnessSetHash sourceKind)
                                    (pconstant addressWitnessesFieldIndex)
                                    (pasList # move.field txReferenceInputs)
                                    (pasByteStr # certPolicyD)
                                    $ \view ->
                                      plet (pasInt # sCntD) $ \signerCnt ->
                                        plet (pfieldItemCount view - signerCnt) $ \remaining ->
                                          plet (pif (remaining #< budget) remaining budget) $ \takeN ->
                                            plet
                                              ( pif
                                                  (takeN #== 0)
                                                  (pasList # sPeaksD)
                                                  ( pguard (0 #<= signerCnt #&& 0 #< takeN) $
                                                      plet (view.fvRead # (view.fvHeaderLen + pconstant addressWitnessStride * signerCnt) # (pconstant addressWitnessStride * takeN)) $ \encoded ->
                                                        let go = pfix $ \self -> plam $ \idx cnt peaks ->
                                                              pif
                                                                (idx #== takeN)
                                                                peaks
                                                                ( plet (pconstant addressWitnessStride * idx) $ \off ->
                                                                    -- Stride 103: canonical 2-byte wrapper `58 65` (101-byte payload),
                                                                    -- vkey is item[3..34] = encoded[off + 5 .. off + 36].
                                                                    pguard (pbyteAt encoded off #== 0x58 #&& pbyteAt encoded (off + 1) #== 0x65) $
                                                                      let leaf = pblake2b_256 # (pblake2b_224 # (psliceBS # (off + 5) # 32 # encoded))
                                                                       in self # (idx + 1) # (cnt + 1) # (pappendLeaf # cnt # peaks # leaf)
                                                                )
                                                         in go # (0 :: Term _ PInteger) # signerCnt # (pasList # sPeaksD)
                                                  )
                                              )
                                              $ \newPeaks ->
                                                move.nextHash #== pif (takeN #== remaining) (pasByteStr # evaluateHashD) move.thread.ownHash
                                                  #&& move.nextState
                                                    #== pconstrOf
                                                      0
                                                      [ boundD
                                                      , coordD
                                                      , itemCommD
                                                      , vStartD
                                                      , vEndD
                                                      , pI (signerCnt + takeN)
                                                      , plistData # newPeaks
                                                      , totLenD
                                                      , curD
                                                      , stRootD
                                                      , stDepthD
                                                      , pendD
                                                      ]
                            _ -> perror
                        _ -> \_ -> perror
                    _ -> \_ -> perror
            _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 4. evaluate.main
--    params: terminal_hash, thread_policy

-- | @evaluate.signer_holds_v1@ over the address-witness frontier.
psignerHoldsV1 :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PByteString :--> PBool)
psignerHoldsV1 = phoistAcyclic $ plam $ \signerCnt signerPeaks queryD keyHash ->
  let checkWitness pos witD checkOrder =
        pfieldsN 2 (pconstrFields witD) $ \case
          [khD, sibsD] -> \_ ->
            plet (pasByteStr # khD) $ \kh ->
              pverifyMembership # signerCnt # signerPeaks # pos # (pblake2b_256 # kh) # (pasList # sibsD)
                #&& checkOrder kh
          _ -> \_ -> perror
   in pconstr queryD $ \qTag qFs ->
        pcaseInt
          qTag
          [ -- 0: SignerPresent { position, siblings }
            pfieldsN 2 qFs $ \case
              [posD, sibsD] -> \_ ->
                pguard
                  (pverifyMembership # signerCnt # signerPeaks # (pasInt # posD) # (pblake2b_256 # keyHash) # (pasList # sibsD))
                  (pconstant True)
              _ -> \_ -> perror
          , -- 1: SignerAbsent { position, below, above }
            pfieldsN 3 qFs $ \case
              [posD, belowOptD, aboveOptD] -> \_ ->
                plet (pasInt # posD) $ \pos ->
                  pguard
                    ( pconstr belowOptD (\bTag bFs -> pcaseInt bTag [checkWitness (pos - 1) (pat 0 bFs) (#< keyHash), pos #== 0])
                        #&& pconstr aboveOptD (\aTag aFs -> pcaseInt aTag [checkWitness pos (pat 0 aFs) (keyHash #<), pos #== signerCnt])
                    )
                    (pconstant False)
              _ -> \_ -> perror
          ]

executionNativeScriptInvalidEvaluate ::
  Term s (PData :--> PData :--> PData :--> PUnit)
executionNativeScriptInvalidEvaluate = plam $ \terminalHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \arm rest stateD move ->
        pguard (arm #== 0) $
          pfieldsN 4 rest $ \case
            [chunksD, framesD, signersD, budgetD] -> \_ ->
              plet (pasInt # budgetD) $ \budget ->
                pguard (0 #< budget) $
                  pfieldsN 12 (pconstrFields stateD) $ \case
                    [boundD, coordD, itemCommD, vStartD, vEndD, sCntD, sPeaksD, totLenD, curD, stRootD, stDepthD, pendD] -> \_ ->
                      prunNativeScriptEval
                        ( \useSigner ->
                            plet (pasInt # sCntD) $ \signerCnt ->
                              plet (pasList # sPeaksD) $ \signerPeaks ->
                                useSigner (\qD keyHash -> psignerHoldsV1 # signerCnt # signerPeaks # qD # keyHash)
                        )
                        itemCommD
                        vStartD
                        vEndD
                        totLenD
                        curD
                        stRootD
                        stDepthD
                        pendD
                        chunksD
                        framesD
                        signersD
                        budget
                        $ \startedTotLen walkOut ->
                          pmatch walkOut $ \(PWalkOut wCur wPend wLocal wLDepth wRoot wDepth) ->
                            plet (wDepth + wLDepth) $ \newDepth ->
                              pif
                                (0 #<= wPend #&& newDepth #== 0)
                                ( wCur #== startedTotLen
                                    #&& move.nextHash #== pasByteStr # terminalHashD
                                    #&& move.nextState #== pfinalEvaluated boundD coordD (wPend #== 1)
                                )
                                ( plet (pfoldrFramesV1 # wLocal # wRoot) $ \newRoot ->
                                    move.nextHash #== move.thread.ownHash
                                      #&& move.nextState
                                        #== pconstrOf
                                          0
                                          [ boundD
                                          , coordD
                                          , itemCommD
                                          , vStartD
                                          , vEndD
                                          , sCntD
                                          , sPeaksD
                                          , pI startedTotLen
                                          , pI wCur
                                          , pB newRoot
                                          , pI newDepth
                                          , pencodePending wPend
                                          ]
                                )
                    _ -> \_ -> perror
            _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 5. spend_key.main
--    params: spend_rank_hash, thread_policy, certificate_policy (Env-parameterized)

executionNativeScriptInvalidSpendKey ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
executionNativeScriptInvalidSpendKey env = plam $ \spendRankHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs, txRedeemers]
    ( \arm rest boundIndexD move ->
        pguard (arm #== 0) $
          pfieldsN 5 rest $ \case
            [rawIdxD, openingD, descCborD, membershipD, budgetD] -> \_ ->
              plet (pasInt # budgetD) $ \budget ->
                pguard (0 #< budget #&& budget #<= pconstant scanBatch) $
                  plet (pat 0 (pconstrFields boundIndexD)) $ \boundD ->
                    pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
                      [sourceKindD, txIdD] ->
                        popenedFieldWalk
                          openingD
                          (BodyAnchor (pasByteStr # txIdD) (pasInt # sourceKindD))
                          (pconstant spendInputsFieldIndex)
                          (pasList # move.field txReferenceInputs)
                          (pasByteStr # certPolicyD)
                          $ \view position ->
                            pspendCredentialInViewV1
                              env
                              boundD
                              view
                              (pasInt # rawIdxD)
                              (pasByteStr # descCborD)
                              membershipD
                              (pasMap # move.field txRedeemers)
                              $ \isScript _ subjectBytes ->
                                pguard (pinvert isScript) $
                                  pfoldSpendRankV1 view position budget (0 :: Term _ PInteger) subjectBytes $ \rank advanced ->
                                    let cursorD =
                                          pconstrOf
                                            0
                                            [ boundD
                                            , pconstant (I spendInputsFieldIndex)
                                            , pconstant (Constr 1 []) -- Walking
                                            , pB (pfieldWalkCheckpointHash advanced)
                                            ]
                                     in move.nextHash #== pasByteStr # spendRankHashD
                                          #&& move.nextState
                                            #== pconstrOf
                                              0
                                              [ cursorD
                                              , pB subjectBytes
                                              , pI rank
                                              , pboolData (pwalkIsComplete advanced)
                                              ]
                      _ -> perror
            _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 6. spend_rank.main
--    params: terminal_hash, thread_policy, certificate_policy

executionNativeScriptInvalidSpendRank ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
executionNativeScriptInvalidSpendRank = plam $ \terminalHashD threadPolicy certPolicyD ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pconstr action $ \arm args ->
          pcaseInt
            arm
            [ -- 0: Scan { args: ProgressArgsV1 { input_index, output_index, opening, checkpoint_bytes, budget } }
              pfieldsN 5 (pconstrFields (pat 0 args)) $ \case
                [inIdxD, outIdxD, openingD, cpBytesD, budgetD] -> \_ ->
                  continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                    pconstr move.thread.state $ \optTag optFs ->
                      pguard (optTag #== 0) $
                        pfieldsN 4 (pconstrFields (pat 0 optFs)) $ \case
                          [cursorD, subjectD, rankD, completeD] -> \_ ->
                            pguard (pinvert (pfromBoolData # completeD)) $
                              padvanceSpendRankV1
                                cursorD
                                (pasByteStr # subjectD)
                                (pasInt # rankD)
                                openingD
                                (pasByteStr # cpBytesD)
                                (pasInt # budgetD)
                                (pasList # move.field txReferenceInputs)
                                (pasByteStr # certPolicyD)
                                $ \nextCursor newRank newComplete ->
                                  move.nextHash #== move.thread.ownHash
                                    #&& move.nextState
                                      #== pconstrOf 0 [nextCursor, subjectD, pI newRank, pboolData newComplete]
                          _ -> \_ -> perror
                _ -> \_ -> perror
            , -- 1: Finish { input_index, output_index }
              pfieldsN 2 args $ \case
                [inIdxD, outIdxD] -> \_ ->
                  continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                    pconstr move.thread.state $ \optTag optFs ->
                      pguard (optTag #== 0) $
                        pfieldsN 4 (pconstrFields (pat 0 optFs)) $ \case
                          [cursorD, _subjectD, rankD, completeD] -> \_ ->
                            plet (pat 0 (pconstrFields cursorD)) $ \boundD ->
                              precordedCoordinateV1 boundD $ \coordD cKind cIdx ->
                                pfromBoolData # completeD
                                  #&& cKind #== pconstant purposeSpend
                                  #&& pasInt # rankD #== cIdx
                                  #&& move.nextHash #== pasByteStr # terminalHashD
                                  #&& move.nextState #== pfinalNoExecution boundD coordD
                          _ -> \_ -> perror
                _ -> \_ -> perror
            ]
    )
    ctx

-- =============================================================================
-- 7. terminal.main
--    params: fraud_policy, fraud_address, thread_policy

executionNativeScriptInvalidTerminal ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
executionNativeScriptInvalidTerminal = finalizer $ \thread ->
  pconstr thread.state $ \opt optFs ->
    pcaseInt
      opt
      [ pfieldsN 2 (pconstrFields (pat 0 optFs)) $ \case
          [boundD, factD] -> \_ ->
            pats [0, 2] (pconstrFields boundD) $ \case
              [subjectD, netOrderCtxD] ->
                pconstr factD $ \factTag factFs ->
                  pnonEmpty factFs $ \coordD afterCoord ->
                    pfieldsN 2 (pconstrFields coordD) $ \case
                      [cKindD, cIdxD] -> \_ ->
                        plet (pasInt # cKindD) $ \cKind ->
                          plet (pasInt # cIdxD) $ \cIdx ->
                            plet (factTag #== 1 #&& pinvert (pfromBoolData # pat 0 afterCoord)) $ \falsified ->
                              plet
                                ( pconstr (pat 5 (pconstrFields subjectD)) $ \rOptTag rOptFs ->
                                    rOptTag #== 0
                                      #&& pconstr
                                        (pat 0 rOptFs)
                                        ( \rTag rFs ->
                                            rTag #== pconstant executionNativeScriptFalseTag
                                              #&& pfieldsN
                                                2
                                                rFs
                                                ( \case
                                                    [kD, iD] -> \_ -> pasInt # kD #== cKind #&& pasInt # iD #== cIdx
                                                    _ -> \_ -> perror
                                                )
                                        )
                                )
                                $ \namesCoordinate ->
                                  pif
                                    namesCoordinate
                                    (pterminalContradictionV1 # subjectD # falsified)
                                    ( falsified
                                        #&& pinvert
                                          ( pleafAdmitsLaterFault
                                              subjectD
                                              (pfromBoolData # pat 0 (pconstrFields netOrderCtxD))
                                              ( ExecutionFault
                                                  ( ExecutionFaultPosition
                                                      (PurposeCoordinate cKind cIdx)
                                                      (pconstant nativeScriptEvaluationSubcheck)
                                                  )
                                              )
                                          )
                                    )
                      _ -> \_ -> perror
              _ -> perror
          _ -> \_ -> perror
      ]
