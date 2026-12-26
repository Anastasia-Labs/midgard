{-# LANGUAGE DuplicateRecordFields #-}

{- | Mint-declared-asset-limit fault-proof family (P042):
ports @onchain/aiken/lib/midgard/fraud-proofs/mint-declared-asset-limit/rule.ak@
and steps 01–03 under
@onchain/aiken/validators/fraud-proofs/mint-declared-asset-limit/@
(@step_04.main@ is byte-identical to @observer_order_invalid/step_04.main@ and
registered beside it in "Midgard.FaultProof.ObserverOrderInvalid"):

* @step_01.main@: opens an accepted or forced @VerdictSubjectV1@, binds
  @policy_index@ (requiring exact @MintDeclaredAssetLimit { policy_index }@ on
  wrongful rejections and @policy_index >= 0@ on wrongful acceptances), and
  emits @Bound { bound }@.
* @step_02.main@: authenticates the mint field (field 5) directly
  (@AuthenticateDirect@) or through staged grammar certification
  (@StartGrammar@ / @ResumeGrammar@ / @FinishGrammar@, 24 items/step) into
  @FoldStateV1@ for @step_03@, or certifies policy absence
  (@AuthenticateAbsent@, short-circuiting @policy_index < 0@) directly into
  @DecisionStateV1@ for @step_04@.
* @step_03.main@: resumes the field-5 walk and advances the constant-size
  @FoldStateV1@ cursor within @budget@ (1..192 work units, policy open costing
  8 units and each consumed asset entry costing 1 unit); self-loops on progress
  while scanning and routes to @step_04@ once @outcome@ reaches crossing (1) or
  non-crossing (2).

Off-chain decoder audit: @demo/midgard-fault-proofs/src/mint-declared-asset-limit/@
encodes spend redeemers and never decodes them. All written output datums match
the canonical constructor and field layout exactly, and every spend redeemer is
read by position (D1).
-}
module Midgard.FaultProof.MintDeclaredAssetLimit (
  -- * Constants
  maxDistinctAssetCount,
  outcomeScanning,
  outcomeCrossing,
  outcomeNonCrossing,
  mintDeclaredAssetLimitReasonTag,

  -- * Rule helpers
  ppolicyHeaderV1,
  ppolicyHeaderV1Total,

  -- * Validators
  mintDeclaredAssetLimitStep01,
  mintDeclaredAssetLimitStep02,
  mintDeclaredAssetLimitStep03,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  mintFieldIndex,
  presumeOpenedFieldWalk,
 )
import Midgard.FaultProof.Step (Move (..), indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pboolData, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  popenedRejectionReasonV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.Context (txReferenceInputs)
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
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Codec.Heads (
  pdecodeCanonicalBytesAt,
  pdecodeCanonicalMapHeaderAt,
  pdecodeDefiniteArrayHeaderAt,
 )
import Midgard.Lib.NativeTx.Compact (pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.FieldAccess (pitemsEnd)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (Resumable),
  FieldView (..),
  Half (BodyField),
  Verified (Verified),
  noWitnessSet,
  pfieldItemAt,
  pfieldItemHeaderAt,
  pfieldView,
 )
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete, pwalkNext)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint (..),
  pdecodeFieldGrammarCheckpoint,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Constants -------------------------------------------------------------------

maxDistinctAssetCount, stagedPolicyBudget, stagedFoldBudget, foldPolicyCost :: Integer
maxDistinctAssetCount = 16_384
stagedPolicyBudget = 24
stagedFoldBudget = 192
foldPolicyCost = 8

outcomeScanning, outcomeCrossing, outcomeNonCrossing :: Integer
outcomeScanning = 0
outcomeCrossing = 1
outcomeNonCrossing = 2

-- | Constructor index of @RejectionReasonV1.MintDeclaredAssetLimit { policy_index }@.
mintDeclaredAssetLimitReasonTag :: Integer
mintDeclaredAssetLimitReasonTag = 30

-- Policy header & initial fold ------------------------------------------------

{- | @mint_declared_asset_limit/rule.policy_header_v1(item)@.
Reads the 2-element array header, 28-byte canonical policy id, and canonical
map header (> 0 entries, assets offset strictly inside the item).
-}
ppolicyHeaderV1 ::
  Term s PByteString ->
  (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
ppolicyHeaderV1 itemTerm k =
  plet itemTerm $ \item ->
    pdecodeDefiniteArrayHeaderAt item 0 $ \off1 itemCount ->
      pguard (itemCount #== 2) $
        pdecodeCanonicalBytesAt item off1 $ \off2 policyId ->
          pguard (plengthBS # policyId #== 28) $
            pdecodeCanonicalMapHeaderAt item off2 $ \assetsOffset declaredCount ->
              pguard (0 #< declaredCount #&& assetsOffset #< plengthBS # item) $
                k policyId declaredCount assetsOffset

{- | Total version of 'ppolicyHeaderV1' using canonical bounds-checked heads:
invokes @onMalformed@ on any malformed or non-canonical policy header, and
@onValid policyId declaredCount assetsOffset@ otherwise.
-}
ppolicyHeaderV1Total ::
  Term s PByteString ->
  Term s r ->
  (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
ppolicyHeaderV1Total itemTerm onMalformed onValid =
  plet itemTerm $ \item ->
    plet (plengthBS # item) $ \itemLen ->
      pif
        (33 #<= itemLen #&& pbyteAt item 0 #== 0x82 #&& pbyteAt item 1 #== 0x58 #&& pbyteAt item 2 #== 0x1c)
        ( pmatch (pheadAtMajor 5 item 31) $ \case
            PNoCborHeadV1 -> onMalformed
            PCborHeadV1 assetsOff declaredCount ->
              pif
                (0 #< declaredCount #&& declaredCount #< pconstant 4_294_967_296 #&& assetsOff #< itemLen)
                (onValid (psliceBS # 3 # 28 # item) declaredCount assetsOff)
                onMalformed
        )
        onMalformed

{- | Certifies up to @budget@ mint item envelopes while capturing the target
@policyIndex@ item's @(payloadOff, payloadLen)@ extent in O(1) for @FinishGrammar@.
-}
pcertifyMintGrammarBudget ::
  FieldView s ->
  FieldGrammarCheckpoint s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  (FieldGrammarCheckpoint s -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pcertifyMintGrammarBudget view gc policyIndex tOff0 tLen0 budget k =
  plet (plam $ \next off tOff tLen -> k gc {gcNext = next, gcOffset = off} tOff tLen) $ \done ->
    pif
      (pfieldGrammarIsComplete gc)
      (done # gc.gcNext # gc.gcOffset # tOff0 # tLen0)
      ( pguard (gc.gcNext #< gc.gcDeclared) $
          ( pfix $ \self -> plam $ \rem next offset tOff tLen ->
              pfieldItemHeaderAt view offset $ \payload len ->
                plet (payload + len) $ \end ->
                  plet (next #== policyIndex) $ \hit ->
                    plet (pif hit payload tOff) $ \tOff' ->
                      plet (pif hit len tLen) $ \tLen' ->
                        plet (next + 1) $ \reached ->
                          pif
                            (reached #== gc.gcDeclared)
                            (pguard (end #== gc.gcTotal) (done # reached # end # tOff' # tLen'))
                            ( pguard (end #< gc.gcTotal) $
                                pif
                                  (rem #== 1)
                                  (done # reached # end # tOff' # tLen')
                                  (self # (rem - 1) # reached # end # tOff' # tLen')
                            )
          )
            # budget
            # gc.gcNext
            # gc.gcOffset
            # tOff0
            # tLen0
      )

-- Step 01 ---------------------------------------------------------------------

{- | @fraud_proofs/mint_declared_asset_limit/step_01.main@.

Parameters in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@, @ctx@.
-}
mintDeclaredAssetLimitStep01 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
mintDeclaredAssetLimitStep01 env = plam $ \step02HashData threadPolicy hub ctx ->
  psubjectStep01
    env
    False
    step02HashData
    threadPolicy
    hub
    ( \ss ->
        plet (pat 0 ss.ssExtraArgs) $ \policyIndexD ->
          plet (pasInt # policyIndexD) $ \policyIndex ->
            pguard
              ( pif
                  (pasInt # pat 1 (pconstrFields ss.ssSubject) #== pconstant directionWrongfulRejection)
                  (popenedRejectionReasonV1 # ss.ssSubject #== pconstrOf mintDeclaredAssetLimitReasonTag [policyIndexD])
                  (0 #<= policyIndex)
              )
              $ pconstrOf 0 [pconstrOf 0 [ss.ssSubject, policyIndexD]]
    )
    ctx

-- Step 02 ---------------------------------------------------------------------

pvalidPolicyBudget :: Term s PInteger -> Term s PBool
pvalidPolicyBudget b = 0 #< b #&& b #<= pconstant stagedPolicyBudget

{- | @fraud_proofs/mint_declared_asset_limit/step_02.main@.

Parameters in blueprint order: @step_03_validator_script_hash@,
@step_04_validator_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@, @ctx@.
-}
mintDeclaredAssetLimitStep02 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
mintDeclaredAssetLimitStep02 = plam $ \step03HashD step04HashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest stateD move ->
        plet (pasList # move.field txReferenceInputs) $ \refs ->
          plet (pasByteStr # certPolicyD) $ \certPolicy ->
            pconstr stateD $ \stTag stFs ->
              plet (pat 0 stFs) $ \boundD ->
                pfieldsN 2 (pconstrFields boundD) $ \case
                  [subjectD, policyIndexD] -> \_ ->
                    pats [1, 2, 3] (pconstrFields subjectD) $ \case
                      [dirD, sourceKindD, txIdD] ->
                        plet (pasInt # policyIndexD) $ \policyIndex ->
                          plet (pasByteStr # txIdD) $ \txId ->
                            plet (pasInt # dirD #== pconstant directionWrongfulRejection) $ \isDirB ->
                              plet
                                ( pdelay $
                                    move.nextHash #== pasByteStr # step04HashD
                                      #&& move.nextState #== pconstrOf 0 [subjectD, policyIndexD, pconstant (Constr 0 [])]
                                )
                                $ \absentOutD ->
                                  let f5 = pconstant mintFieldIndex
                                      absentOut = pforce absentOutD
                                   in plet
                                        ( plam $ \openingD onOpened ->
                                            pconstr openingD $ \oTag oFs ->
                                              pguard (oTag #== 0) $
                                                pfieldsN 2 oFs $ \case
                                                  [compactD, carriage] -> \_ ->
                                                    pverifyTxCompactCborV1 (pasInt # sourceKindD) txId (pasByteStr # compactD) $ \cView ->
                                                      pfieldView BodyField Resumable (Verified txId cView) noWitnessSet f5 carriage refs certPolicy $ \comm view ->
                                                        onOpened
                                                          # pconstr carriage (\cTag _ -> cTag #< 2)
                                                          # comm
                                                          # view.fvDeclared
                                                          # view.fvHeaderLen
                                                          # view.fvTotal
                                                          # view.fvRead
                                                          # view.fvByteAt
                                                  _ -> \_ -> perror
                                        )
                                        $ \openMint ->
                                          plet
                                            ( plam $ \decl total readRange byteAt comm next off tOff0 tLen0 budget ->
                                                let view = FieldView 0 decl 0 total (pconstant True) readRange byteAt
                                                    prior = FieldGrammarCheckpoint txId f5 comm total decl next off
                                                 in pcertifyMintGrammarBudget view prior policyIndex tOff0 tLen0 budget $ \nextGc tOff' tLen' ->
                                                      let extOptD =
                                                            pif
                                                              (0 #<= tOff')
                                                              (pconstrOf 0 [pconstrOf 0 [pI tOff', pI tLen']])
                                                              (pconstant (Constr 1 []))
                                                       in move.nextHash #== move.thread.ownHash
                                                            #&& move.nextState #== pconstrOf 1 [boundD, pB (pfieldGrammarCheckpointHash nextGc), extOptD]
                                            )
                                            $ \runGrammar ->
                                              plet
                                                ( plam $ \decl headerLen total targetItem ->
                                                    ppolicyHeaderV1Total
                                                      targetItem
                                                      (pguard isDirB absentOut)
                                                      ( \policyId declaredCount _ ->
                                                          let start = FieldWalkCheckpoint txId f5 total decl 0 headerLen
                                                           in move.nextHash #== pasByteStr # step03HashD
                                                                #&& move.nextState
                                                                #== pconstrOf
                                                                  0
                                                                  [ subjectD
                                                                  , policyIndexD
                                                                  , pB policyId
                                                                  , pI declaredCount
                                                                  , pB (pfieldWalkCheckpointHash start)
                                                                  , pconstant (I 0)
                                                                  , pconstant (B "")
                                                                  , pconstant (B "")
                                                                  , pconstant (I 0)
                                                                  , pconstant (I 0)
                                                                  , pconstant (I 0)
                                                                  , pconstant (B "")
                                                                  , pconstant (I outcomeScanning)
                                                                  ]
                                                      )
                                                )
                                                $ \finishTarget ->
                                                  plet
                                                    ( plam $ \openingD ckBytes onResumed ->
                                                        openMint # openingD # plam
                                                          ( \_ comm decl headerLen total readRange byteAt ->
                                                              let view = FieldView 0 decl headerLen total (pconstant True) readRange byteAt
                                                               in pdecodeFieldGrammarCheckpoint ckBytes $ \gc ->
                                                                    pguard
                                                                      ( pblake2b_256 # (pconstant grammarCheckpointDomain <> ckBytes) #== pasByteStr # pat 1 stFs
                                                                          #&& gc.gcTxId #== txId
                                                                          #&& gc.gcFieldIndex #== f5
                                                                          #&& gc.gcCommitment #== comm
                                                                          #&& gc.gcTotal #== total
                                                                          #&& gc.gcDeclared #== decl
                                                                          #&& headerLen #<= gc.gcOffset
                                                                          #&& pif
                                                                            (gc.gcNext #== decl)
                                                                            (gc.gcOffset #== total)
                                                                            (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= total)
                                                                      )
                                                                      (onResumed # comm # decl # headerLen # total # readRange # byteAt # gc.gcNext # gc.gcOffset)
                                                          )
                                                    )
                                                    $ \resumeGrammar ->
                                                      let runDirect isAbsent openingD =
                                                            openMint # openingD # plam
                                                              ( \isWhole _ decl headerLen total readRange byteAt ->
                                                                  pguard (isWhole #&& pitemsEnd # (readRange # 0 # total) # headerLen # decl #== total) $
                                                                    pif
                                                                      isAbsent
                                                                      (pguard (decl #<= policyIndex) absentOut)
                                                                      ( let view = FieldView 0 decl headerLen total (pconstant False) readRange byteAt
                                                                         in finishTarget # decl # headerLen # total # pfieldItemAt view policyIndex
                                                                      )
                                                              )
                                                          runFinishGram isAbsent openingD ckBytes =
                                                            resumeGrammar # openingD # ckBytes # plam
                                                              ( \_ decl headerLen total readRange _ gcNext gcOff ->
                                                                  pguard (gcNext #== decl #&& gcOff #== total) $
                                                                    pif
                                                                      isAbsent
                                                                      (pguard (decl #<= policyIndex) absentOut)
                                                                      ( pconstr (pat 2 stFs) $ \eTag eFs ->
                                                                          pguard (eTag #== 0 #&& 0 #<= policyIndex #&& policyIndex #< decl) $
                                                                            pfieldsN 2 (pconstrFields (pat 0 eFs)) $ \case
                                                                              [tOffD, tLenD] -> \_ ->
                                                                                plet (pasInt # tOffD) $ \tOff ->
                                                                                  plet (pasInt # tLenD) $ \tLen ->
                                                                                    pguard (headerLen #<= tOff #&& 0 #<= tLen #&& tOff + tLen #<= total) $
                                                                                      finishTarget # decl # headerLen # total # (readRange # tOff # tLen)
                                                                              _ -> error "pfieldsN 2 binds two fields"
                                                                      )
                                                              )
                                                       in pcaseInt
                                                            arm
                                                            [ -- 0: AuthenticateDirect { opening }
                                                              pguard (stTag #== 0) (runDirect (pconstant False) (pat 0 rest))
                                                            , -- 1: StartGrammar { opening, item_budget }
                                                              pfieldsN 2 rest $ \case
                                                                [openingD, budgetD] -> \_ ->
                                                                  plet (pasInt # budgetD) $ \budget ->
                                                                    pguard (pvalidPolicyBudget budget #&& stTag #== 0) $
                                                                      openMint # openingD # plam
                                                                        ( \_ comm decl headerLen total readRange byteAt ->
                                                                            runGrammar # decl # total # readRange # byteAt # comm # 0 # headerLen # (-1) # (-1) # budget
                                                                        )
                                                                _ -> error "pfieldsN 2 binds two fields"
                                                            , -- 2: ResumeGrammar { opening, checkpoint_bytes, item_budget }
                                                              pfieldsN 3 rest $ \case
                                                                [openingD, ckBytesD, budgetD] -> \_ ->
                                                                  plet (pasInt # budgetD) $ \budget ->
                                                                    pguard (pvalidPolicyBudget budget #&& stTag #== 1) $
                                                                      resumeGrammar # openingD # (pasByteStr # ckBytesD) # plam
                                                                        ( \comm decl _ total readRange byteAt gcNext gcOff ->
                                                                            pguard (pinvert (gcNext #== decl #&& gcOff #== total)) $
                                                                              pconstr (pat 2 stFs) $ \eTag eFs ->
                                                                                pcaseInt
                                                                                  eTag
                                                                                  [ pfieldsN 2 (pconstrFields (pat 0 eFs)) $ \case
                                                                                      [tOffD, tLenD] -> \_ ->
                                                                                        pguard (0 #<= policyIndex #&& policyIndex #< gcNext) $
                                                                                          runGrammar # decl # total # readRange # byteAt # comm # gcNext # gcOff # (pasInt # tOffD) # (pasInt # tLenD) # budget
                                                                                      _ -> error "pfieldsN 2 binds two fields"
                                                                                  , pguard (policyIndex #< 0 #|| gcNext #<= policyIndex) $
                                                                                      runGrammar # decl # total # readRange # byteAt # comm # gcNext # gcOff # (-1) # (-1) # budget
                                                                                  ]
                                                                        )
                                                                _ -> error "pfieldsN 3 binds three fields"
                                                            , -- 3: FinishGrammar { opening, checkpoint_bytes }
                                                              pfieldsN 2 rest $ \case
                                                                [openingD, ckBytesD] -> \_ ->
                                                                  pguard (stTag #== 1) (runFinishGram (pconstant False) openingD (pasByteStr # ckBytesD))
                                                                _ -> error "pfieldsN 2 binds two fields"
                                                            , -- 4: AuthenticateAbsent { opening, checkpoint_bytes }
                                                              pfieldsN 2 rest $ \case
                                                                [openingD, ckBytesD] -> \_ ->
                                                                  pguard (stTag #== 0 #|| stTag #== 1) $
                                                                    pif
                                                                      (policyIndex #< 0)
                                                                      absentOut
                                                                      ( pcaseInt
                                                                          stTag
                                                                          [ pguard (pasByteStr # ckBytesD #== mempty) (runDirect (pconstant True) openingD)
                                                                          , runFinishGram (pconstant True) openingD (pasByteStr # ckBytesD)
                                                                          ]
                                                                      )
                                                                _ -> error "pfieldsN 2 binds two fields"
                                                            ]
                      _ -> perror
                  _ -> error "pfieldsN 2 binds two fields"
    )
    ctx

-- Step 03 ---------------------------------------------------------------------

{- | Total inner entry-consumption loop matching @consume_entries@ (@rule.ak:282-332@).
Carries unboxed scalars, invokes @onInvalid@ on any malformed/unsorted/crossing
entry, and passes the final 6-tuple to @k@ otherwise.
-}
pconsumeEntriesTotal ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s r ->
  (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pconsumeEntriesTotal item itemLen cur0 rem0 assetCur0 prev0 count0 bud0 onInvalid k =
  let loop = pfix $ \self -> plam $ \cur rem assetCur prev count bud ->
        pif
          (bud #== 0 #|| rem #== 0)
          (k cur rem assetCur prev count bud)
          ( pmatch (pheadAtMajor 2 item cur) $ \case
              PNoCborHeadV1 -> onInvalid
              PCborHeadV1 nameStart nameLen ->
                plet (nameStart + nameLen) $ \qtyOff ->
                  pif
                    (nameLen #<= 32 #&& qtyOff #< itemLen)
                    ( let afterQty nextCur qtyOk =
                            plet (psliceBS # nameStart # nameLen # item) $ \assetName ->
                              plet (count + 1) $ \nextCount ->
                                pif
                                  ( qtyOk
                                      #&& nextCount #<= pconstant maxDistinctAssetCount
                                      #&& (assetCur #== 0 #|| prev #< assetName)
                                      #&& pif (rem #== 1) (nextCur #== itemLen) (nextCur #< itemLen)
                                  )
                                  (self # nextCur # (rem - 1) # (assetCur + 1) # assetName # nextCount # (bud - 1))
                                  onInvalid
                       in pmatch (pheadAtMajor 0 item qtyOff) $ \case
                            PCborHeadV1 nextCur qVal -> afterQty nextCur (qVal #/= 0)
                            PNoCborHeadV1 ->
                              pmatch (pheadAtMajor 1 item qtyOff) $ \case
                                PCborHeadV1 nextCur _ -> afterQty nextCur (pconstant True)
                                PNoCborHeadV1 -> onInvalid
                    )
                    onInvalid
          )
   in loop # cur0 # rem0 # assetCur0 # prev0 # count0 # bud0

{- | @fraud_proofs/mint_declared_asset_limit/step_03.main@.

Parameters in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
mintDeclaredAssetLimitStep03 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
mintDeclaredAssetLimitStep03 = plam $ \step04HashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest stateD move ->
        pguard (arm #== 0) $
          pfieldsN 3 rest $ \case
            [openingD, ckBytesD, budgetD] -> \_ ->
              plet (pasInt # budgetD) $ \budget0 ->
                pguard (0 #< budget0 #&& budget0 #<= pconstant stagedFoldBudget) $
                  pfieldsN 13 (pconstrFields stateD) $ \case
                    [ subjectD
                      , policyIndexD
                      , targetPolIdD
                      , targetDeclCountD
                      , ckHashD
                      , accCountD
                      , prevPolD
                      , activePolD
                      , itemCurD
                      , assetsRemD
                      , polAssetCurD
                      , prevAssetD
                      , outcomeD
                      ] -> \_ ->
                        pguard (pasInt # outcomeD #== pconstant outcomeScanning) $
                          pats [1, 2, 3] (pconstrFields subjectD) $ \case
                            [dirD, sourceKindD, txIdD] ->
                              presumeOpenedFieldWalk
                                openingD
                                (BodyAnchor (pasByteStr # txIdD) (pasInt # sourceKindD))
                                (pconstant mintFieldIndex)
                                (pasByteStr # ckHashD)
                                (pasByteStr # ckBytesD)
                                (pasList # move.field txReferenceInputs)
                                (pasByteStr # certPolicyD)
                                $ \view resumed ->
                                  plet (pasInt # policyIndexD) $ \policyIndex ->
                                    plet (pasByteStr # targetPolIdD) $ \targetPolId ->
                                      plet (pasInt # targetDeclCountD) $ \targetDeclCount ->
                                        plet (pasInt # accCountD) $ \acc0 ->
                                          plet (pasByteStr # prevPolD) $ \prevPol0 ->
                                            plet (pasByteStr # activePolD) $ \activePol0 ->
                                              plet (pasInt # itemCurD) $ \itemCur0 ->
                                                plet (pasInt # assetsRemD) $ \assetsRem0 ->
                                                  plet (pasInt # polAssetCurD) $ \polAssetCur0 ->
                                                    plet (pasByteStr # prevAssetD) $ \prevAsset0 ->
                                                      plet (pasInt # dirD #== pconstant directionWrongfulRejection) $ \isDirB ->
                                                        plet
                                                          ( plam $ \isCrossing ->
                                                              move.nextHash #== pasByteStr # step04HashD
                                                                #&& move.nextState
                                                                #== pconstrOf 0 [subjectD, policyIndexD, pboolData isCrossing]
                                                          )
                                                          $ \finishTerminal ->
                                                            plet
                                                              ( plam $ \acc prevPol activePol itemCur assetsRem polAssetCur prevAsset ckNext ckOff ->
                                                                  let nextWc = resumed {wcNext = ckNext, wcOffset = ckOff}
                                                                      changed =
                                                                        acc #/= acc0
                                                                          #|| pinvert (prevPol #== prevPol0)
                                                                          #|| pinvert (activePol #== activePol0)
                                                                          #|| itemCur #/= itemCur0
                                                                          #|| assetsRem #/= assetsRem0
                                                                          #|| polAssetCur #/= polAssetCur0
                                                                          #|| pinvert (prevAsset #== prevAsset0)
                                                                   in pguard (changed #&& pinvert (pwalkIsComplete nextWc)) $
                                                                        move.nextHash #== move.thread.ownHash
                                                                          #&& move.nextState
                                                                          #== pconstrOf
                                                                            0
                                                                            [ subjectD
                                                                            , policyIndexD
                                                                            , targetPolIdD
                                                                            , targetDeclCountD
                                                                            , pB (pfieldWalkCheckpointHash nextWc)
                                                                            , pI acc
                                                                            , pB prevPol
                                                                            , pB activePol
                                                                            , pI itemCur
                                                                            , pI assetsRem
                                                                            , pI polAssetCur
                                                                            , pB prevAsset
                                                                            , pconstant (I outcomeScanning)
                                                                            ]
                                                              )
                                                              $ \finishScan ->
                                                                plet (pdelay (pguard isDirB (finishTerminal # pconstant False))) $ \onInvalidD ->
                                                                  let onInvalid = pforce onInvalidD
                                                                      advance = pfix $ \self -> plam $ \acc prevPol activePol itemCur assetsRem polAssetCur prevAsset ckNext ckOff bud ->
                                                                        plet (activePol #== mempty) $ \isNewPol ->
                                                                          pif
                                                                            (isNewPol #&& bud #< pconstant foldPolicyCost)
                                                                            (finishScan # acc # prevPol # activePol # itemCur # assetsRem # polAssetCur # prevAsset # ckNext # ckOff)
                                                                            ( pwalkNext view resumed {wcNext = ckNext, wcOffset = ckOff} $ \item nextWc ->
                                                                                plet
                                                                                  ( plam $ \aP iC aR pAC pA remBud ->
                                                                                      pconsumeEntriesTotal item (plengthBS # item) iC aR pAC pA acc remBud onInvalid $ \cur' rem' assetCur' prev' count' leftBud ->
                                                                                        pif
                                                                                          (rem' #== 0)
                                                                                          ( pif
                                                                                              (ckNext #== policyIndex)
                                                                                              (finishTerminal # pconstant False)
                                                                                              ( self
                                                                                                  # count'
                                                                                                  # aP
                                                                                                  # mempty
                                                                                                  # 0
                                                                                                  # 0
                                                                                                  # 0
                                                                                                  # mempty
                                                                                                  # nextWc.wcNext
                                                                                                  # nextWc.wcOffset
                                                                                                  # leftBud
                                                                                              )
                                                                                          )
                                                                                          (finishScan # count' # prevPol # aP # cur' # rem' # assetCur' # prev' # ckNext # ckOff)
                                                                                  )
                                                                                  $ \consume ->
                                                                                    pif
                                                                                      isNewPol
                                                                                      ( pguard
                                                                                          ( 0 #<= ckNext
                                                                                              #&& ckNext #<= policyIndex
                                                                                              #&& 0 #<= acc
                                                                                              #&& acc #<= pconstant maxDistinctAssetCount
                                                                                          )
                                                                                          $ ppolicyHeaderV1Total item onInvalid
                                                                                          $ \polId declCount assetsOff ->
                                                                                            pif
                                                                                              (ckNext #== 0 #|| prevPol #< polId)
                                                                                              ( plet (acc + declCount) $ \nextCount ->
                                                                                                  pif
                                                                                                    (pconstant maxDistinctAssetCount #< nextCount)
                                                                                                    ( pif
                                                                                                        (ckNext #== policyIndex)
                                                                                                        (pguard (polId #== targetPolId #&& declCount #== targetDeclCount) (finishTerminal # pconstant True))
                                                                                                        onInvalid
                                                                                                    )
                                                                                                    ( pguard (ckNext #/= policyIndex #|| (polId #== targetPolId #&& declCount #== targetDeclCount)) $
                                                                                                        pif
                                                                                                          (bud #== pconstant foldPolicyCost)
                                                                                                          (finishScan # acc # prevPol # polId # assetsOff # declCount # 0 # mempty # ckNext # ckOff)
                                                                                                          (consume # polId # assetsOff # declCount # 0 # mempty # (bud - pconstant foldPolicyCost))
                                                                                                    )
                                                                                              )
                                                                                              onInvalid
                                                                                      )
                                                                                      ( pguard (plengthBS # activePol #== 28 #&& 0 #< assetsRem #&& 0 #<= polAssetCur) $
                                                                                          consume # activePol # itemCur # assetsRem # polAssetCur # prevAsset # bud
                                                                                      )
                                                                            )
                                                                   in advance
                                                                        # acc0
                                                                        # prevPol0
                                                                        # activePol0
                                                                        # itemCur0
                                                                        # assetsRem0
                                                                        # polAssetCur0
                                                                        # prevAsset0
                                                                        # resumed.wcNext
                                                                        # resumed.wcOffset
                                                                        # budget0
                            _ -> perror
                    _ -> error "pfieldsN 13 binds thirteen fields"
            _ -> error "pfieldsN 3 binds three fields"
    )
    ctx
