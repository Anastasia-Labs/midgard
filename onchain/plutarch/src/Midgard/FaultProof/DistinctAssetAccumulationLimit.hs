{-# LANGUAGE DuplicateRecordFields #-}

{- | Distinct-asset-accumulation-limit fault-proof family (P058): ports
@onchain/aiken/lib/midgard/fraud-proofs/distinct-asset-accumulation-limit/{fold,terminal,workers}.ak@
and all nine validators under
@onchain/aiken/validators/fraud-proofs/distinct-asset-accumulation-limit/@:

* @family_entry.main@ ('daalFamilyEntry'): opens field 0 (@spend_inputs@) over
  @BoundV1@; routes empty field straight to @outputs_grammar@ and nonempty to
  @inputs@
* @inputs.main@ ('daalInputs'): takes a nonempty batch of spent-input items
  from field 0 and hands @PendingInputsV1@ (recording its own hash) to
  @inputs_resolve@
* @inputs_resolve.main@ ('daalInputsResolve'): folds each pending spent input's
  ledger descriptor @asset_count@ under @event_pre_root@; routes a crossing to
  @input_rank@, exhausted field 0 to @outputs_grammar@, or back to
  @pending.resume_script_hash@
* @input_rank.main@ ('daalInputRank'): ranks the crossing spent input among
  field 1 (@reference_inputs@) to derive its input-resolution schedule position
  and hands @TerminalV1@ to @terminal@
* @outputs_grammar.main@ ('daalOutputsGrammar'): opens field 2 (@outputs@) once
  field 0 is complete and certifies its grammar in bounded batches, sharing a
  single compiled body-only resumable door across @Open@ and @Certify@
* @outputs.main@ ('daalOutputs'): counts output asset entries with a bounded
  work budget (resuming inside multi-policy outputs via @OutputResumeV1@)
* @mint_grammar.main@ ('daalMintGrammar'): opens field 5 (@mint@) once field 2
  is complete and certifies its grammar in bounded batches, terminating with
  @crossing = None@ when empty
* @mint.main@ ('daalMint'): counts mint policy declared asset counts from their
  41-byte prefixes, terminating on crossing or field exhaustion
* @terminal.main@ ('daalTerminal'): adjudicates @TerminalV1@ via
  @value_position_of_reason_v1@, @leaf_admits_later_fault_v1@, and
  @terminal_contradiction_v1@

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/distinct-asset-accumulation-limit/walk.ts@
decodes only step datums (@DistinctAsset{Walk,Pending,Rank,Terminal}Datum@),
never any spend redeemers. All written output datums match Aiken's wire layout
byte for byte, spend redeemers are read by position (D1), and all nine
validators enforce D2 same-name sibling-thread uniqueness via 'pthreadInput'.
-}
module Midgard.FaultProof.DistinctAssetAccumulationLimit (
  -- * Validators (P058)
  daalFamilyEntry,
  daalInputs,
  daalInputsResolve,
  daalInputRank,
  daalOutputsGrammar,
  daalOutputs,
  daalMintGrammar,
  daalMint,
  daalTerminal,
) where

import Midgard.FaultProof.DirectScriptDerivation.Core (pcursorInitialWalkV1)
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (pcursorAfterWalkV1)
import Midgard.FaultProof.DirectScriptDerivation.Source (pcursorResumeBodyV1)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  mintFieldIndex,
  outputsFieldIndex,
  popenedFieldView,
  referenceInputsFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.FirstFault (
  LaterFaultPosition (ValueFault),
  ValueFaultPosition (..),
  pleafAdmitsLaterFault,
  pvaluePositionOfReason,
 )
import Midgard.FaultProof.MintDeclaredAssetLimit (maxDistinctAssetCount, ppolicyHeaderV1Total)
import Midgard.FaultProof.Step (Move (..), finalizer, indexedStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (directionWrongfulRejection, pterminalContradictionV1)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCanonicalSchema)
import Midgard.Lib.Mpf.Proof (phas)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.Components (pdecodeMidgardTxInputCbor)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (Resumable),
  FieldView (..),
  Half (BodyField),
  Verified (Verified),
  noWitnessSet,
  pfieldItemAt,
  pfieldItemCount,
  pfieldItemHeaderAt,
  pfieldView,
  pprovisionalFieldItemCount,
 )
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete, pwalkNext, pwalkNextExtent)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint (..),
  pcertifyFieldGrammarBudget,
  pdecodeFieldGrammarCheckpoint,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
  pwalkAtStartWithCount,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (Constr, I))

plistToData :: Term s (PBuiltinList PData :--> PData)
plistToData = punsafeBuiltin PLC.ListData

-- Shared grammar step for WalkV1 (fields 2 and 5) -----------------------------

pgrammarCheckpointHashFn ::
  Term s (PByteString :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
pgrammarCheckpointHashFn = phoistAcyclic $ plam $ \txId fieldIdx commitment total declared next offset ->
  pfieldGrammarCheckpointHash (FieldGrammarCheckpoint txId fieldIdx commitment total declared next offset)

{- | Shared body-field grammar step (@Open@ arm 0 / @Certify@ arm 1) over
@WalkV1@, compiling a single body-only resumable door for both arms.
Calls @k nextWalkD boundD isWalking complete@.
-}
pdaalGrammarStepV1 ::
  Integer ->
  Integer ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PData -> Term s PBool -> Term s PBool -> Term s r) ->
  Term s r
pdaalGrammarStepV1 prevField targetField arm rest stateD refs certPolicy k =
  pfieldsN 5 (pconstrFields stateD) $ \case
    [cursorD, completeD, entryCountD, resumeD, mintIndexD] -> \_ ->
      pfieldsN 4 (pconstrFields cursorD) $ \case
        [boundD, curFieldIdxD, curPhaseD, curCpHashD] -> \_ ->
          pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
            [sourceKindD, txIdD] ->
              plet (pasByteStr # txIdD) $ \txId ->
                plet (pasInt # sourceKindD) $ \sourceKind ->
                  plet
                    ( plam $ \nextCursor isWalking complete ->
                        k
                          (pconstrOf 0 [nextCursor, pboolData complete, entryCountD, resumeD, mintIndexD])
                          boundD
                          isWalking
                          complete
                    )
                    $ \done ->
                      plet
                        ( plam $ \openingD onOpened ->
                            pconstr openingD $ \oTag oFields ->
                              pguard (oTag #== 0) $
                                pfieldsN 2 oFields $ \case
                                  [compactD, carriageD] -> \_ ->
                                    pverifyTxCompactCborV1 sourceKind txId (pasByteStr # compactD) $ \compactView ->
                                      pfieldView BodyField Resumable (Verified txId compactView) noWitnessSet (pconstant targetField) carriageD refs certPolicy $ \commitment view ->
                                        plet (pprovisionalFieldItemCount view) $ \declared ->
                                          onOpened # commitment # view.fvHeaderLen # view.fvTotal # declared # view.fvRead # view.fvByteAt
                                  _ -> \_ -> perror
                        )
                        $ \openBodyResumable ->
                          pcaseInt
                            arm
                            [ -- 0: Open { opening }
                              pguard (pfromBoolData # completeD #&& pasInt # curFieldIdxD #== pconstant prevField) $
                                openBodyResumable
                                  # pat 0 rest
                                  # plam
                                    ( \commitment headerLen total declared _ _ ->
                                        let gcHash = pgrammarCheckpointHashFn # txId # pconstant targetField # commitment # total # declared # 0 # headerLen
                                         in done
                                              # pconstrOf 0 [boundD, pconstant (I targetField), pconstant (Constr 0 []), pB gcHash]
                                              # pconstant False
                                              # pconstant False
                                    )
                            , -- 1: Certify { opening, checkpoint_bytes, budget }
                              pfieldsN 3 rest $ \case
                                [openingD, cpBytesD, budgetD] -> \_ ->
                                  plet (pasInt # budgetD) $ \budget ->
                                    pguard (0 #< budget #&& pasInt # curFieldIdxD #== pconstant targetField #&& pconstr curPhaseD (\t _ -> t #== 0)) $
                                      plet (pasByteStr # cpBytesD) $ \cpBytes ->
                                        pdecodeFieldGrammarCheckpoint cpBytes $ \gc ->
                                          pguard
                                            ( gc.gcFieldIndex #== pconstant targetField
                                                #&& gc.gcTxId #== txId
                                                #&& pblake2b_256 # (pconstant grammarCheckpointDomain <> cpBytes) #== pasByteStr # curCpHashD
                                            )
                                            $ openBodyResumable
                                              # openingD
                                              # plam
                                                ( \commitment headerLen total declared readRange byteAt ->
                                                    let view = FieldView 0 declared headerLen total (pconstant True) readRange byteAt
                                                     in pguard
                                                          ( gc.gcCommitment #== commitment
                                                              #&& gc.gcTotal #== total
                                                              #&& gc.gcDeclared #== declared
                                                              #&& headerLen #<= gc.gcOffset
                                                              #&& pif
                                                                (gc.gcNext #== declared)
                                                                (gc.gcOffset #== gc.gcTotal)
                                                                (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= gc.gcTotal)
                                                          )
                                                          $ pcertifyFieldGrammarBudget view gc budget $ \advanced ->
                                                            pif
                                                              (pfieldGrammarIsComplete advanced)
                                                              ( let semantic = pwalkAtStartWithCount txId (pconstant targetField) view declared
                                                                 in done
                                                                      # pconstrOf 0 [boundD, pconstant (I targetField), pconstant (Constr 1 []), pB (pfieldWalkCheckpointHash semantic)]
                                                                      # pconstant True
                                                                      # pwalkIsComplete semantic
                                                              )
                                                              ( done
                                                                  # pconstrOf 0 [boundD, pconstant (I targetField), pconstant (Constr 0 []), pB (pfieldGrammarCheckpointHash advanced)]
                                                                  # pconstant False
                                                                  # pconstant False
                                                              )
                                                )
                                _ -> \_ -> perror
                            ]
            _ -> perror
        _ -> \_ -> perror
    _ -> \_ -> perror

-- Output value entry counting helpers (@fold.ak:367-477@) ---------------------

{- | Total @count_output_v1@ in unboxed CPS form:
calls @onCounted entryCount left@, @onPaused entryCount offset polRem assRem assIdx@,
@onCrosses assetIndex@, or @onMalformed@.
-}
pcountOutputV1 ::
  Term
    s
    ( PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> (PInteger :--> PInteger :--> r)
        :--> (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> r)
        :--> (PInteger :--> r)
        :--> PDelayed r
        :--> r
    )
pcountOutputV1 = phoistAcyclic $ plam $ \item itemLen ->
  pfix $ \self -> plam $ \offset polRem assRem assIdx entryCount budget onCounted onPaused onCrosses onMalformed ->
    pif
      (assRem #== 0)
      ( pif
          (polRem #== 0)
          (onCounted # entryCount # budget)
          ( pif
              (budget #== 0)
              (onPaused # entryCount # offset # polRem # 0 # assIdx)
              ( pif
                  (offset + 30 #< itemLen #&& pbyteAt item offset #== 0x58 #&& pbyteAt item (offset + 1) #== 0x1c)
                  ( pmatch (pheadAtMajor 5 item (offset + 30)) $ \case
                      PNoCborHeadV1 -> pforce onMalformed
                      PCborHeadV1 nextOff assets ->
                        pif
                          (0 #< assets #&& nextOff + assets * 2 #<= itemLen)
                          ( plet (entryCount + assets) $ \counted ->
                              pif
                                (pconstant maxDistinctAssetCount #< counted)
                                (onCrosses # (assIdx + pconstant maxDistinctAssetCount - entryCount))
                                ( pif
                                    (polRem #== 1)
                                    (onCounted # counted # (budget - 1))
                                    (self # nextOff # (polRem - 1) # assets # (assIdx + assets) # counted # (budget - 1) # onCounted # onPaused # onCrosses # onMalformed)
                                )
                          )
                          (pforce onMalformed)
                  )
                  (pforce onMalformed)
              )
          )
      )
      ( pif
          (budget #== 0)
          (onPaused # entryCount # offset # polRem # assRem # assIdx)
          ( pmatch (pheadAtMajor 2 item offset) $ \case
              PNoCborHeadV1 -> pforce onMalformed
              PCborHeadV1 nameStart nameLen ->
                plet (nameStart + nameLen) $ \qtyOff ->
                  pif
                    (nameLen #<= 32 #&& qtyOff #< itemLen)
                    ( pmatch (pheadAtMajor 0 item qtyOff) $ \case
                        PNoCborHeadV1 -> pforce onMalformed
                        PCborHeadV1 nextOff qty ->
                          pif
                            (0 #< qty #&& nextOff #<= itemLen)
                            ( self
                                # nextOff
                                # polRem
                                # (assRem - 1)
                                # assIdx
                                # entryCount
                                # (budget - 1)
                                # onCounted
                                # onPaused
                                # onCrosses
                                # onMalformed
                            )
                            (pforce onMalformed)
                    )
                    (pforce onMalformed)
          )
      )

-- 1. distinct_asset_accumulation_limit/family_entry.main ----------------------

{- | @fraud_proofs/distinct_asset_accumulation_limit/family_entry.main@.

Parameters in blueprint order: @inputs_hash@, @outputs_grammar_hash@,
@thread_policy@, @certificate_policy@.
-}
daalFamilyEntry :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
daalFamilyEntry = plam $ \inputsHashD outputsGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest boundD move ->
        pcursorInitialWalkV1
          boundD
          spendInputsFieldIndex
          (pat 0 rest)
          (pasList # move.field txReferenceInputs)
          (pasByteStr # certPolicyD)
          $ \cursorD complete ->
            move.nextHash #== pif complete (pasByteStr # outputsGrammarHashD) (pasByteStr # inputsHashD)
              #&& move.nextState
                #== pconstrOf
                  0
                  [ cursorD
                  , pboolData complete
                  , pconstant (I 0)
                  , pconstant (Constr 1 [])
                  , pconstant (I 0)
                  ]
    )
    ctx

-- 2. distinct_asset_accumulation_limit/inputs.main ----------------------------

{- | @fraud_proofs/distinct_asset_accumulation_limit/inputs.main@.

Parameters in blueprint order: @resolve_hash@, @thread_policy@,
@certificate_policy@.
-}
daalInputs :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
daalInputs = plam $ \resolveHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest stateD move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            plet (pasInt # budgetD) $ \count ->
              pguard (0 #< count) $
                pfieldsN 5 (pconstrFields stateD) $ \case
                  [cursorD, _, entryCountD, resumeD, mintIndexD] -> \_ ->
                    pcursorResumeBodyV1
                      cursorD
                      (pconstant spendInputsFieldIndex)
                      openingD
                      (pasByteStr # cpBytesD)
                      (pasList # move.field txReferenceInputs)
                      (pasByteStr # certPolicyD)
                      $ \boundD _ view start ->
                        let takeLoop = pfix $ \self -> plam $ \next off rem k ->
                              pif
                                (rem #== 0)
                                (k # pcon PNil # next # off)
                                ( pwalkNext view start {wcNext = next, wcOffset = off} $ \item adv ->
                                    self # adv.wcNext # adv.wcOffset # (rem - 1) # plam
                                      (\xs lastN lastO -> k # (pconsBuiltin # pB item # xs) # lastN # lastO)
                                )
                         in takeLoop # start.wcNext # start.wcOffset # count # plam
                              ( \pending lastN lastO ->
                                  let lastCp = start {wcNext = lastN, wcOffset = lastO}
                                      nextWalk =
                                        pconstrOf
                                          0
                                          [ pcursorAfterWalkV1 boundD spendInputsFieldIndex lastCp
                                          , pboolData (pwalkIsComplete lastCp)
                                          , entryCountD
                                          , resumeD
                                          , mintIndexD
                                          ]
                                   in move.nextHash #== pasByteStr # resolveHashD
                                        #&& move.nextState
                                          #== pconstrOf
                                            0
                                            [ pB move.thread.ownHash
                                            , nextWalk
                                            , pI start.wcNext
                                            , plistToData # pending
                                            ]
                              )
                  _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 3. distinct_asset_accumulation_limit/inputs_resolve.main --------------------

{- | @fraud_proofs/distinct_asset_accumulation_limit/inputs_resolve.main@.

Parameters in blueprint order: @rank_hash@, @outputs_grammar_hash@,
@thread_policy@.
-}
daalInputsResolve :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
daalInputsResolve = plam $ \rankHashD outputsGrammarHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest pendingD move ->
        pfieldsN 4 (pconstrFields pendingD) $ \case
          [resumeHashD, walkD, firstOrdinalD, pendingItemsD] -> \_ ->
            pfieldsN 5 (pconstrFields walkD) $ \case
              [cursorD, completeD, entryCountD, resumeD, mintIndexD] -> \_ ->
                plet (pat 0 (pconstrFields cursorD)) $ \boundD ->
                  plet (pasByteStr # pat 3 (pconstrFields boundD)) $ \eventPreRoot ->
                    let go = pfix $ \self -> plam $ \entryCount ordinal items wits ->
                          pcaseList
                            items
                            ( pnoMore wits $
                                move.nextHash #== pif (pfromBoolData # completeD) (pasByteStr # outputsGrammarHashD) (pasByteStr # resumeHashD)
                                  #&& move.nextState #== pconstrOf 0 [cursorD, completeD, pI entryCount, resumeD, mintIndexD]
                            )
                            ( \itemD restItems ->
                                pnonEmpty wits $ \witD restWits ->
                                  plet (pasByteStr # itemD) $ \item ->
                                    -- Canonical 38-byte field-0 item validated by pdecodeMidgardTxInputCbor is byte-identical to ledger_outref_key.
                                    pdecodeMidgardTxInputCbor item $ \_ ->
                                      pfieldsN 2 (pconstrFields witD) $ \case
                                        [descCborD, proofD] -> \_ ->
                                          plet (pasByteStr # descCborD) $ \descCbor ->
                                            pguard (phas # eventPreRoot # item # descCbor # (pasList # proofD)) $
                                              pmatch (pdecodeCanonicalSchema # descCbor) $ \desc ->
                                                plet (entryCount + desc.assetCount) $ \nextCount ->
                                                  pif
                                                    (pconstant maxDistinctAssetCount #< nextCount)
                                                    ( move.nextHash #== pasByteStr # rankHashD
                                                        #&& move.nextState
                                                          #== pconstrOf
                                                            0
                                                            [ boundD
                                                            , pI ordinal
                                                            , itemD
                                                            , pI (pconstant maxDistinctAssetCount - entryCount)
                                                            ]
                                                    )
                                                    (self # nextCount # (ordinal + 1) # restItems # restWits)
                                        _ -> \_ -> perror
                            )
                     in go # (pasInt # entryCountD) # (pasInt # firstOrdinalD) # (pasList # pendingItemsD) # (pasList # pat 0 rest)
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 4. distinct_asset_accumulation_limit/input_rank.main ------------------------

{- | @fraud_proofs/distinct_asset_accumulation_limit/input_rank.main@.

Parameters in blueprint order: @terminal_hash@, @thread_policy@,
@certificate_policy@.
-}
daalInputRank :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
daalInputRank = plam $ \terminalHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest rankStateD move ->
        pfieldsN 2 rest $ \case
          [openingD, rankD] -> \_ ->
            pfieldsN 4 (pconstrFields rankStateD) $ \case
              [boundD, inputOrdD, inputItemD, assetIdxD] -> \_ ->
                pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
                  [srcKindD, txIdD] ->
                    popenedFieldView
                      openingD
                      (BodyAnchor (pasByteStr # txIdD) (pasInt # srcKindD))
                      (pconstant referenceInputsFieldIndex)
                      (pasList # move.field txReferenceInputs)
                      (pasByteStr # certPolicyD)
                      $ \view ->
                        plet (pasInt # rankD) $ \rank ->
                          plet (pasByteStr # inputItemD) $ \key ->
                            pguard
                              ( (rank #== 0 #|| pfieldItemAt view (rank - 1) #< key)
                                  #&& (rank #== pfieldItemCount view #|| key #<= pfieldItemAt view rank)
                              )
                              $ move.nextHash #== pasByteStr # terminalHashD
                                #&& move.nextState
                                  #== pconstrOf
                                    0
                                    [ boundD
                                    , pconstrOf 0 [pconstrOf 0 [pI (pasInt # inputOrdD + rank), assetIdxD]]
                                    ]
                  _ -> perror
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 5. distinct_asset_accumulation_limit/outputs_grammar.main -------------------

{- | @fraud_proofs/distinct_asset_accumulation_limit/outputs_grammar.main@.

Parameters in blueprint order: @outputs_hash@, @mint_grammar_hash@,
@thread_policy@, @certificate_policy@.
-}
daalOutputsGrammar :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
daalOutputsGrammar = plam $ \outputsHashD mintGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest stateD move ->
        pdaalGrammarStepV1
          spendInputsFieldIndex
          outputsFieldIndex
          arm
          rest
          stateD
          (pasList # move.field txReferenceInputs)
          (pasByteStr # certPolicyD)
          $ \nextWalkD _ isWalking complete ->
            move.nextHash
              #== pif
                isWalking
                (pif complete (pasByteStr # mintGrammarHashD) (pasByteStr # outputsHashD))
                move.thread.ownHash
              #&& move.nextState #== nextWalkD
    )
    ctx

-- 6. distinct_asset_accumulation_limit/outputs.main ---------------------------

{- | @fraud_proofs/distinct_asset_accumulation_limit/outputs.main@.

Parameters in blueprint order: @mint_grammar_hash@, @terminal_hash@,
@thread_policy@, @certificate_policy@.
-}
daalOutputs :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
daalOutputs = plam $ \mintGrammarHashD terminalHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest stateD move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            plet (pasInt # budgetD) $ \initBudget ->
              pguard (0 #< initBudget) $
                pfieldsN 5 (pconstrFields stateD) $ \case
                  [cursorD, completeD, entryCountD, resumeOptD, mintIndexD] -> \_ ->
                    pcursorResumeBodyV1
                      cursorD
                      (pconstant outputsFieldIndex)
                      openingD
                      (pasByteStr # cpBytesD)
                      (pasList # move.field txReferenceInputs)
                      (pasByteStr # certPolicyD)
                      $ \boundD _ view start ->
                        plet (pasInt # pat 1 (pconstrFields (pat 0 (pconstrFields boundD))) #== pconstant directionWrongfulRejection) $ \isDirB ->
                          plet
                            ( pdelay $
                                pguard isDirB $
                                  move.nextHash #== pasByteStr # terminalHashD
                                    #&& move.nextState #== pconstrOf 0 [boundD, pconstant (Constr 1 [])]
                            )
                            $ \onMalformed ->
                              let go = pfix $ \self -> plam $ \curCp curCompleteD curEntry curResumeOpt curNext curOff bud ->
                                    pwalkNextExtent view start {wcNext = curNext, wcOffset = curOff} $ \itemOff itemLen adv ->
                                      plet (view.fvRead # itemOff # itemLen) $ \item ->
                                        let onCounted = plam $ \newEntry left ->
                                              plet (pwalkIsComplete adv) $ \advComp ->
                                                plet (pcursorAfterWalkV1 boundD outputsFieldIndex adv) $ \advCursor ->
                                                  plet (pboolData advComp) $ \advCompD ->
                                                    pif
                                                      (advComp #|| left #== 0)
                                                      ( move.nextHash #== pif advComp (pasByteStr # mintGrammarHashD) move.thread.ownHash
                                                          #&& move.nextState #== pconstrOf 0 [advCursor, advCompD, pI newEntry, pconstant (Constr 1 []), mintIndexD]
                                                      )
                                                      (self # advCursor # advCompD # newEntry # pconstant (Constr 1 []) # adv.wcNext # adv.wcOffset # left)
                                            onPaused = plam $ \newEntry off polRem assRem assIdx ->
                                              move.nextHash #== pif (pfromBoolData # curCompleteD) (pasByteStr # mintGrammarHashD) move.thread.ownHash
                                                #&& move.nextState
                                                  #== pconstrOf
                                                    0
                                                    [ curCp
                                                    , curCompleteD
                                                    , pI newEntry
                                                    , pconstrOf 0 [pconstrOf 0 [pI off, pI polRem, pI assRem, pI assIdx]]
                                                    , mintIndexD
                                                    ]
                                            onCrosses = plam $ \assIdx ->
                                              move.nextHash #== pasByteStr # terminalHashD
                                                #&& move.nextState
                                                  #== pconstrOf
                                                    0
                                                    [ boundD
                                                    , pconstrOf 0 [pconstrOf 1 [pI curNext, pI assIdx]]
                                                    ]
                                         in pconstr curResumeOpt $ \rTag rFs ->
                                              pcaseInt
                                                rTag
                                                [ -- 0: Some(OutputResumeV1)
                                                  pfieldsN 4 (pconstrFields (pat 0 rFs)) $ \case
                                                    [oD, pD, aD, iD] -> \_ ->
                                                      pcountOutputV1 # item # itemLen # (pasInt # oD) # (pasInt # pD) # (pasInt # aD) # (pasInt # iD) # curEntry # bud # onCounted # onPaused # onCrosses # onMalformed
                                                    _ -> \_ -> perror
                                                , -- 1: None
                                                  pif
                                                    (35 #<= itemLen)
                                                    ( plet (pbyteAt item 0 - 0xa0) $ \entries ->
                                                        pif
                                                          (2 #<= entries #&& entries #<= 4 #&& pbyteAt item 1 #== 0 #&& pbyteAt item 2 #== 0x58)
                                                          ( plet (pbyteAt item 3) $ \addrLen ->
                                                              plet (pbyteAt item 4) $ \hdr ->
                                                                plet (4 + addrLen) $ \valKeyOff ->
                                                                  pif
                                                                    ( pif
                                                                        (addrLen #== 29)
                                                                        (95 #< hdr #&& hdr #< 128)
                                                                        (addrLen #== 57 #&& hdr #< 64)
                                                                        #&& valKeyOff + 2 #< itemLen
                                                                        #&& pbyteAt item valKeyOff #== 1
                                                                        #&& pbyteAt item (valKeyOff + 1) #== 0x82
                                                                    )
                                                                    ( pmatch (pheadAtMajor 0 item (valKeyOff + 2)) $ \case
                                                                        PNoCborHeadV1 -> pforce onMalformed
                                                                        PCborHeadV1 polMapOff _ ->
                                                                          pmatch (pheadAtMajor 5 item polMapOff) $ \case
                                                                            PNoCborHeadV1 -> pforce onMalformed
                                                                            PCborHeadV1 mapOff pols ->
                                                                              pif
                                                                                (mapOff + pols * 33 #<= itemLen)
                                                                                (pcountOutputV1 # item # itemLen # mapOff # pols # 0 # 0 # curEntry # (bud - 1) # onCounted # onPaused # onCrosses # onMalformed)
                                                                                (pforce onMalformed)
                                                                    )
                                                                    (pforce onMalformed)
                                                          )
                                                          (pforce onMalformed)
                                                    )
                                                    (pforce onMalformed)
                                                ]
                               in go # cursorD # completeD # (pasInt # entryCountD) # resumeOptD # start.wcNext # start.wcOffset # initBudget
                  _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 7. distinct_asset_accumulation_limit/mint_grammar.main ----------------------

{- | @fraud_proofs/distinct_asset_accumulation_limit/mint_grammar.main@.

Parameters in blueprint order: @mint_hash@, @terminal_hash@, @thread_policy@,
@certificate_policy@.
-}
daalMintGrammar :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
daalMintGrammar = plam $ \mintHashD terminalHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest stateD move ->
        pdaalGrammarStepV1
          outputsFieldIndex
          mintFieldIndex
          arm
          rest
          stateD
          (pasList # move.field txReferenceInputs)
          (pasByteStr # certPolicyD)
          $ \nextWalkD boundD isWalking complete ->
            pif
              isWalking
              ( pif
                  complete
                  ( move.nextHash #== pasByteStr # terminalHashD
                      #&& move.nextState #== pconstrOf 0 [boundD, pconstant (Constr 1 [])]
                  )
                  ( move.nextHash #== pasByteStr # mintHashD
                      #&& move.nextState #== nextWalkD
                  )
              )
              ( move.nextHash #== move.thread.ownHash
                  #&& move.nextState #== nextWalkD
              )
    )
    ctx

-- 8. distinct_asset_accumulation_limit/mint.main ------------------------------

{- | @fraud_proofs/distinct_asset_accumulation_limit/mint.main@.

Parameters in blueprint order: @terminal_hash@, @thread_policy@,
@certificate_policy@.
-}
daalMint :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
daalMint = plam $ \terminalHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest stateD move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            plet (pasInt # budgetD) $ \initCount ->
              pguard (0 #< initCount) $
                pfieldsN 5 (pconstrFields stateD) $ \case
                  [cursorD, completeD, entryCountD, resumeD, mintIndexD] -> \_ ->
                    pcursorResumeBodyV1
                      cursorD
                      (pconstant mintFieldIndex)
                      openingD
                      (pasByteStr # cpBytesD)
                      (pasList # move.field txReferenceInputs)
                      (pasByteStr # certPolicyD)
                      $ \boundD _ view start ->
                        plet (pasInt # pat 1 (pconstrFields (pat 0 (pconstrFields boundD))) #== pconstant directionWrongfulRejection) $ \isDirB ->
                          plet
                            ( pdelay $
                                move.nextHash #== pasByteStr # terminalHashD
                                  #&& move.nextState #== pconstrOf 0 [boundD, pconstant (Constr 1 [])]
                            )
                            $ \exitNone ->
                              let go = pfix $ \self -> plam $ \entryCount mintIdx next off rem ->
                                    let curCp = start {wcNext = next, wcOffset = off}
                                     in pif
                                          (pwalkIsComplete curCp)
                                          (pforce exitNone)
                                          ( pif
                                              (rem #== 0)
                                              ( move.nextHash #== move.thread.ownHash
                                                  #&& move.nextState
                                                    #== pconstrOf
                                                      0
                                                      [ pcursorAfterWalkV1 boundD mintFieldIndex curCp
                                                      , completeD
                                                      , pI entryCount
                                                      , resumeD
                                                      , pI mintIdx
                                                      ]
                                              )
                                              ( pwalkNextExtent view curCp $ \itemOff itemLen adv ->
                                                  plet (view.fvRead # itemOff # pif (itemLen #< 41) itemLen 41) $ \prefix ->
                                                    ppolicyHeaderV1Total prefix (pguard isDirB (pforce exitNone)) $ \_ declared _ ->
                                                      plet (entryCount + declared) $ \nextEntry ->
                                                        pif
                                                          (pconstant maxDistinctAssetCount #< nextEntry)
                                                          ( move.nextHash #== pasByteStr # terminalHashD
                                                              #&& move.nextState
                                                                #== pconstrOf
                                                                  0
                                                                  [ boundD
                                                                  , pconstrOf 0 [pconstrOf 2 [pI (mintIdx + pconstant maxDistinctAssetCount - entryCount)]]
                                                                  ]
                                                          )
                                                          (self # nextEntry # (mintIdx + declared) # adv.wcNext # adv.wcOffset # (rem - 1))
                                              )
                                          )
                               in go # (pasInt # entryCountD) # (pasInt # mintIndexD) # start.wcNext # start.wcOffset # initCount
                  _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 9. distinct_asset_accumulation_limit/terminal.main --------------------------

{- | @fraud_proofs/distinct_asset_accumulation_limit/terminal.main@.

Parameters in blueprint order: @fraud_policy@, @fraud_address@,
@thread_policy@.
-}
daalTerminal :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
daalTerminal = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFs ->
    pguard (optTag #== 0) $
      pfieldsN 2 (pconstrFields (pat 0 optFs)) $ \case
        [boundD, crossingOptD] -> \_ ->
          pats [0, 2] (pconstrFields boundD) $ \case
            [subjectD, netCtxD] ->
              plet (pat 5 (pconstrFields subjectD)) $ \reasonOptD ->
                plet
                  ( pconstr reasonOptD $ \rOptTag rOptFs ->
                      pcaseInt
                        rOptTag
                        [ -- 0: Some(reason)
                          pvaluePositionOfReason
                            (pat 0 rOptFs)
                            ( -- Not an accumulation-limit reason
                              pconstr crossingOptD $ \cOptTag cOptFs ->
                                pcaseInt
                                  cOptTag
                                  [ -- 0: Some(crossing)
                                    pconstr (pat 0 cOptFs) $ \cTag cFs ->
                                      pleafAdmitsLaterFault
                                        subjectD
                                        (pfromBoolData # pat 0 (pconstrFields netCtxD))
                                        ( ValueFault
                                            ValueFaultPosition
                                              { vfKind = cTag
                                              , vfIndex = pasInt # pat 0 cFs
                                              , vfAsset = pif (cTag #== 2) 0 (pasInt # pat 1 cFs)
                                              }
                                        )
                                  , -- 1: None
                                    pconstant True
                                  ]
                            )
                            ( \recorded ->
                                pconstr crossingOptD $ \cOptTag cOptFs ->
                                  cOptTag #== 0
                                    #&& pconstr
                                      (pat 0 cOptFs)
                                      ( \cTag cFs ->
                                          cTag #== recorded.vfKind
                                            #&& pasInt # pat 0 cFs #== recorded.vfIndex
                                            #&& (cTag #== 2 #|| pasInt # pat 1 cFs #== recorded.vfAsset)
                                      )
                            )
                        , -- 1: None (accepted tx: crossing != None)
                          pconstr crossingOptD (\cOptTag _ -> cOptTag #== 0)
                        ]
                  )
                  $ \faultHolds ->
                    pterminalContradictionV1 # subjectD # faultHolds
            _ -> perror
        _ -> \_ -> perror
