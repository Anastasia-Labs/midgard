{-# LANGUAGE DuplicateRecordFields #-}

{- | Resolved-output-non-canonical fault-proof family (P064): ports
@onchain/aiken/lib/midgard/fraud-proofs/resolved-output-non-canonical/rule.ak@
and all seven validators under
@onchain/aiken/validators/fraud-proofs/resolved-output-non-canonical/@:

* @step_01.main@ ('resolvedOutputNonCanonicalStep01'): opens an accepted or
  forced @VerdictSubjectV1@ and binds @(source_kind, input_index)@ into
  @PendingInputV1@ (requiring exact @InputSpentOutputNonCanonical@ [tag 19] on
  wrongful rejections)
* @step_01_pre_state.main@ ('resolvedOutputNonCanonicalStep01PreState'):
  binds the subject's event pre-state UTxO root into @BoundInputV1@
* @step_02.main@ ('resolvedOutputNonCanonicalStep02'): opens field 0 or 1 via
  the body door, either contradicting an out-of-range coordinate directly to
  @step_05@ or authenticating the selected @OutputReference@ to @step_03@
* @step_03.main@ ('resolvedOutputNonCanonicalStep03'): proves the ledger
  descriptor under @prior_root@ via @verify_membership_carried@ and initializes
  @ReconstructionV1@ for @step_04@
* @step_04.main@ ('resolvedOutputNonCanonicalStep04'): advances the resumable
  ledger-output envelope scan over authenticated @ChunkProofV1@ windows
  (@Advance@) or closes a canonical envelope (@FinalizeCanonical@) into
  @step_04_datum@ (if an inline datum is present) or @step_05@
* @step_04_datum.main@ ('resolvedOutputNonCanonicalStep04Datum'): advances the
  resumable canonical Plutus Data stream over authenticated @ChunkProofV1@
  windows and a revealed container stack bound to @stack_root@
* @step_05.main@ ('resolvedOutputNonCanonicalStep05'): finalizes via
  @terminal_contradiction_v1@

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/resolved-output-non-canonical/@ encodes spend
redeemers via @Data.to@ and never decodes spend redeemers. All written output
datums match Aiken's wire layout byte for byte, spend redeemers are read by
position (D1), and all seven validators enforce D2 same-name sibling-thread
uniqueness via 'pthreadInput'.
-}
module Midgard.FaultProof.ResolvedOutputNonCanonical (
  -- * Constants
  inputSpentOutputNonCanonicalReasonTag,

  -- * Validators (P064)
  resolvedOutputNonCanonicalStep01,
  resolvedOutputNonCanonicalStep01PreState,
  resolvedOutputNonCanonicalStep02,
  resolvedOutputNonCanonicalStep03,
  resolvedOutputNonCanonicalStep04,
  resolvedOutputNonCanonicalStep04Datum,
  resolvedOutputNonCanonicalStep05,
) where

import Midgard.Env (Env, defaultProfile)
import Midgard.FaultProof.Common (phash28)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  popenedFieldView,
  referenceInputsFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.FirstFault (
  pleafAdmitsPhase,
  pnetworkOrderContext,
  presolutionCoordinateOfReason,
  presolutionSubcheckOfReason,
 )
import Midgard.FaultProof.Inclusion (pverifyMembershipCarried)
import Midgard.FaultProof.Step (Move (..), finalizer, indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pfromBoolData, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  EventPreState (..),
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  popenedRejectionReasonV1,
  psubjectEventPreRootV1,
  psubjectEventStepIndexV1,
  psubjectIsCanonical,
  psubjectSelectedEventPreStateV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.CanonicalPlutusData (emptyStackRoot, prunV1, pstackRoot)
import Midgard.Lib.Cbor.BoundedItem (chunkBytes, pchunkCount, pverifyChunk)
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
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (
  PCommitment (..),
  outputFieldIndex,
  pdecodeCanonicalSchema,
 )
import Midgard.Lib.LedgerOutput.Scan (
  pcontrolIsWellFormed,
  pfinishWellFormed,
  pfromControlData,
  pinitialControl,
  pstepWellFormed,
  pterminalIsExactWellFormed,
  ptoControlData,
 )
import Midgard.Lib.LinkedList (pnodeKey)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pspendInputAt, pspendInputCount)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr))

-- Constants -------------------------------------------------------------------

-- | Constructor index of @RejectionReasonV1.InputSpentOutputNonCanonical@.
inputSpentOutputNonCanonicalReasonTag :: Integer
inputSpentOutputNonCanonicalReasonTag = 19

pminInt :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminInt a b = plet a $ \a' -> plet b $ \b' -> pif (a' #< b') a' b'

-- 1. resolved_output_non_canonical/step_01.main -------------------------------

{- | @fraud_proofs/resolved_output_non_canonical/step_01.main@.

Parameters in blueprint order: @step_01_pre_state_hash@, @thread_policy@,
@hub_oracle@.
-}
resolvedOutputNonCanonicalStep01 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
resolvedOutputNonCanonicalStep01 env = plam $ \step01PreStateHash threadPolicy hub ctx ->
  plet
    ( plam $ \subject bodyMismatch sourceKindD inputIndexD ->
        plet (pasInt # sourceKindD) $ \sourceKind ->
          plet (pasInt # inputIndexD) $ \inputIndex ->
            plet ((sourceKind #== 0 #|| sourceKind #== 1) #&& 0 #<= inputIndex) $ \inDomain ->
              pguard
                ( pif
                    (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
                    ( plet (popenedRejectionReasonV1 # subject) $ \reason ->
                        reason #== pconstrOf inputSpentOutputNonCanonicalReasonTag [sourceKindD, inputIndexD]
                          #|| ( inDomain
                                  #&& ( pinvert (pleafAdmitsPhase subject bodyMismatch 7)
                                          #|| presolutionCoordinateOfReason
                                            reason
                                            (pconstant False)
                                            (\rSk rIdx -> rSk #== sourceKind #&& rIdx #== inputIndex #&& 1 #< presolutionSubcheckOfReason reason)
                                      )
                              )
                    )
                    inDomain
                )
                (pconstrOf 0 [subject, sourceKindD, inputIndexD])
    )
    $ \pendInput ->
      psubjectStep01
        env
        False
        step01PreStateHash
        threadPolicy
        hub
        ( \ss ->
            pfieldsN 2 ss.ssExtraArgs $ \case
              [sourceKindD, inputIndexD] -> \_ ->
                pendInput # ss.ssSubject # pnetworkOrderContext ss.ssView.body ss.ssHeaderFields # sourceKindD # inputIndexD
              _ -> \_ -> perror
        )
        ctx

-- 2. resolved_output_non_canonical/step_01_pre_state.main ---------------------

{- | @fraud_proofs/resolved_output_non_canonical/step_01_pre_state.main@.

Parameters in blueprint order: @step_02_hash@, @thread_policy@.

Supports three @Continue@ arms:

* Arm 0 (@BindInline@): 1-hop inline fast path on @PendingInputV1@ (@Constr 0@).
* Arm 1 (@StageEvent@): hop 1 of resumable carried self-loop using
  'psubjectEventStepIndexV1' (direct @phas@ or @mpf_chunked_verify@), emitting
  @StagedEventV1@ (@Constr 1 [subject, sourceKind, inputIndex, stepIndex]@) to self.
* Arm 2 (@FinishStep@): hop 2 of resumable carried self-loop using
  'psubjectSelectedEventPreStateV1' on @StagedEventV1@, emitting @BoundInputV1@
  (@Constr 0 [subject, sourceKind, inputIndex, priorRoot]@) to @step_02@.
-}
resolvedOutputNonCanonicalStep01PreState :: Term s (PData :--> PData :--> PData :--> PUnit)
resolvedOutputNonCanonicalStep01PreState = plam $ \step02Hash threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txRedeemers]
    ( \arm rest state move ->
        pconstr state $ \stTag stFs ->
          pcaseInt
            arm
            [ -- 0: BindInline (1-hop inline fast path)
              pguard (stTag #== 0) $
                pfieldsN 3 rest $ \case
                  [header, eventMembership, stepMembership] -> \_ ->
                    pfieldsN 3 stFs $ \case
                      [subject, sourceKindD, inputIndexD] -> \_ ->
                        plet (psubjectEventPreRootV1 # move.thread.name # subject # header # eventMembership # stepMembership) $ \priorRoot ->
                          pguard (plengthBS # priorRoot #== 32) $
                            move.nextHash #== pasByteStr # step02Hash
                              #&& move.nextState #== pconstrOf 0 [subject, sourceKindD, inputIndexD, pB priorRoot]
                      _ -> \_ -> perror
                  _ -> \_ -> perror
            , -- 1: StageEvent (carried event_to_step -> StagedEventV1 self-loop)
              pguard (stTag #== 0) $
                pfieldsN 2 rest $ \case
                  [header, eventCarriedMembership] -> \_ ->
                    pfieldsN 3 stFs $ \case
                      [subject, sourceKindD, inputIndexD] -> \_ ->
                        pguard (phash28 header #== pnodeKey 4 move.thread.name) $
                          plet
                            ( psubjectEventStepIndexV1
                                defaultProfile
                                header
                                subject
                                eventCarriedMembership
                                (pasMap # move.field txRedeemers)
                            )
                            $ \stepIdx ->
                              move.nextHash #== move.thread.ownHash
                                #&& move.nextState #== pconstrOf 1 [subject, sourceKindD, inputIndexD, pI stepIdx]
                      _ -> \_ -> perror
                  _ -> \_ -> perror
            , -- 2: FinishStep (carried transition_trace -> BoundInputV1 at step_02)
              pguard (stTag #== 1) $
                pfieldsN 2 rest $ \case
                  [header, stepCarriedMembership] -> \_ ->
                    pfieldsN 4 stFs $ \case
                      [subject, sourceKindD, inputIndexD, stepIdxD] -> \_ ->
                        pguard (phash28 header #== pnodeKey 4 move.thread.name) $
                          psubjectSelectedEventPreStateV1
                            defaultProfile
                            header
                            subject
                            (pasInt # stepIdxD)
                            stepCarriedMembership
                            (pasMap # move.field txRedeemers)
                            $ \preState ->
                              pguard (plengthBS # preState.preRoot #== 32) $
                                move.nextHash #== pasByteStr # step02Hash
                                  #&& move.nextState #== pconstrOf 0 [subject, sourceKindD, inputIndexD, pB preState.preRoot]
                      _ -> \_ -> perror
                  _ -> \_ -> perror
            ]
    )
    ctx

-- 3. resolved_output_non_canonical/step_02.main -------------------------------

{- | @fraud_proofs/resolved_output_non_canonical/step_02.main@.

Parameters in blueprint order: @step_03_hash@, @step_05_hash@,
@thread_policy@, @certificate_policy@.
-}
resolvedOutputNonCanonicalStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
resolvedOutputNonCanonicalStep02 = plam $ \step03HashD step05HashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest bound move ->
        pfieldsN 4 (pconstrFields bound) $ \case
          [subject, sourceKindD, inputIndexD, priorRootD] -> \_ ->
            plet (pasInt # sourceKindD) $ \sourceKind ->
              plet (pasInt # inputIndexD) $ \inputIndex ->
                plet
                  ( pdelay $
                      move.nextHash #== pasByteStr # step05HashD
                        #&& move.nextState #== pconstrOf 0 [subject, pconstant (Constr 0 [])]
                  )
                  $ \absentExit ->
                    pconstr (pat 0 rest) $ \oTag oFs ->
                      pcaseInt
                        oTag
                        [ -- 0: Some(opening)
                          pats [2, 3] (pconstrFields subject) $ \case
                            [subjSrcKindD, txIdD] ->
                              popenedFieldView
                                (pat 0 oFs)
                                (BodyAnchor (pasByteStr # txIdD) (pasInt # subjSrcKindD))
                                (pif (sourceKind #== 0) (pconstant spendInputsFieldIndex) (pconstant referenceInputsFieldIndex))
                                (pasList # move.field txReferenceInputs)
                                (pasByteStr # certPolicyD)
                                $ \view ->
                                  pif
                                    (pspendInputCount view #<= inputIndex)
                                    (pforce absentExit)
                                    ( pspendInputAt view inputIndex $ \inp ->
                                        pguard (plengthBS # inp.inputTxId #== 32 #&& 0 #<= inp.inputOutputIndex) $
                                          move.nextHash #== pasByteStr # step03HashD
                                            #&& move.nextState
                                              #== pconstrOf
                                                0
                                                [ subject
                                                , priorRootD
                                                , pconstrOf 0 [pB inp.inputTxId, pI inp.inputOutputIndex]
                                                ]
                                    )
                            _ -> perror
                        , -- 1: None (outside_input_fields_v1)
                          ((sourceKind #/= 0 #&& sourceKind #/= 1) #|| inputIndex #< 0)
                            #&& pforce absentExit
                        ]
          _ -> \_ -> perror
    )
    ctx

-- 4. resolved_output_non_canonical/step_03.main -------------------------------

{- | @fraud_proofs/resolved_output_non_canonical/step_03.main@.

Parameters in blueprint order: @step_04_hash@, @thread_policy@.
-}
resolvedOutputNonCanonicalStep03 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
resolvedOutputNonCanonicalStep03 env = plam $ \step04HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txRedeemers]
    ( \_ rest authenticated move ->
        pfieldsN 2 rest $ \case
          [descriptorCborD, membership] -> \_ ->
            pfieldsN 3 (pconstrFields authenticated) $ \case
              [subject, priorRootD, outRefD] -> \_ ->
                pfieldsN 2 (pconstrFields outRefD) $ \case
                  [refTxIdD, refOutIdxD] -> \_ ->
                    plet (pasInt # refOutIdxD) $ \refOutIdx ->
                      plet (pasByteStr # descriptorCborD) $ \descriptorCbor ->
                        pguard
                          ( pverifyMembershipCarried
                              env
                              membership
                              (pasByteStr # priorRootD)
                              (pencodeMidgardTxInput (pasByteStr # refTxIdD) refOutIdx)
                              descriptorCbor
                              (pasMap # move.field txRedeemers)
                          )
                          $ pmatch (pdecodeCanonicalSchema # descriptorCbor)
                          $ \desc ->
                            pguard (desc.outputIndex #== refOutIdx #&& 0 #< desc.totalLength) $
                              move.nextHash #== pasByteStr # step04HashD
                                #&& move.nextState #== pconstrOf 0 [subject, descriptorCborD, ptoControlData pinitialControl]
                  _ -> \_ -> perror
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 5. resolved_output_non_canonical/step_04.main -------------------------------

{- | @fraud_proofs/resolved_output_non_canonical/step_04.main@.

Parameters in blueprint order: @step_04_datum_hash@, @step_05_hash@,
@thread_policy@.
-}
resolvedOutputNonCanonicalStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
resolvedOutputNonCanonicalStep04 = plam $ \step04DatumHashD step05HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest state move ->
        pfieldsN 3 (pconstrFields state) $ \case
          [subject, descriptorCborD, controlD] -> \_ ->
            pmatch (pdecodeCanonicalSchema # (pasByteStr # descriptorCborD)) $ \desc ->
              plet (pfromControlData controlD) $ \control ->
                plet (pcontrolIsWellFormed # control) $ \ctrlWf ->
                  plet (plam $ \target expected -> move.nextHash #== target #&& move.nextState #== expected) $ \emit ->
                    let pvalidChunk proofD =
                          pats [1, 2, 3] (pconstrFields proofD) $ \case
                            [fIdxD, iIdxD, totD] ->
                              pasInt # fIdxD #== pconstant outputFieldIndex
                                #&& pasInt # iIdxD #== desc.outputIndex
                                #&& pasInt # totD #== desc.totalLength
                                #&& pverifyChunk # desc.itemCommitment # proofD
                            _ -> perror
                     in pconstr (pat 0 rest) $ \aTag aFs ->
                          pcaseInt
                            aTag
                            [ -- 0: Advance { chunk_proof, next_chunk_proof }
                              pfieldsN 2 aFs $ \case
                                [chunkProofD, nextChunkOptD] -> \_ ->
                                  pguard
                                    ( pif
                                        ctrlWf
                                        (pmatch (pfinishWellFormed # control # desc.totalLength) (\case PNothing -> pconstant True; PJust _ -> pconstant False))
                                        (pconstant True)
                                    )
                                    $ pguard (pvalidChunk chunkProofD)
                                    $ plet (pasInt # pat 2 (pto control))
                                    $ \cursor ->
                                      pats [4, 5] (pconstrFields chunkProofD) $ \case
                                        [chunkIdxD, chunkBytesD] ->
                                          plet (pasInt # chunkIdxD) $ \chunkIdx ->
                                            pguard (chunkIdx #== pdiv # cursor # pconstant chunkBytes) $
                                              plet (chunkIdx + 1 #< pchunkCount # desc.totalLength) $ \hasNext ->
                                                plet
                                                  ( pif
                                                      hasNext
                                                      ( pconstr nextChunkOptD $ \nTag nFs ->
                                                          pguard (nTag #== 0) $
                                                            plet (pat 0 nFs) $ \nextProofD ->
                                                              pats [4, 5] (pconstrFields nextProofD) $ \case
                                                                [nextIdxD, nextBytesD] ->
                                                                  pguard (pasInt # nextIdxD #== chunkIdx + 1 #&& pvalidChunk nextProofD) $
                                                                    pasByteStr # chunkBytesD <> pasByteStr # nextBytesD
                                                                _ -> perror
                                                      )
                                                      (pguard (pisNone # nextChunkOptD) (pasByteStr # chunkBytesD))
                                                  )
                                                  $ \window ->
                                                    let stepped =
                                                          pif
                                                            ctrlWf
                                                            (pstepWellFormed # control # desc.totalLength # window # (cursor - chunkIdx * pconstant chunkBytes))
                                                            (pcon PNothing)
                                                     in pmatch stepped $ \case
                                                          PJust nextCtrl ->
                                                            emit
                                                              # move.thread.ownHash
                                                              # pconstrOf 0 [subject, descriptorCborD, ptoControlData nextCtrl]
                                                          PNothing ->
                                                            emit
                                                              # (pasByteStr # step05HashD)
                                                              # pconstrOf 0 [subject, pconstant (Constr 1 [])]
                                        _ -> perror
                                _ -> \_ -> perror
                            , -- 1: FinalizeCanonical
                              pguard ctrlWf $
                                pmatch (pfinishWellFormed # control # desc.totalLength) $ \case
                                  PNothing -> perror
                                  PJust terminal ->
                                    pguard (pterminalIsExactWellFormed # terminal # desc.totalLength) $
                                      pats [16, 17] (pto terminal) $ \case
                                        [datumOffD, datumLenD] ->
                                          plet (pasInt # datumOffD) $ \datumOff ->
                                            pif
                                              (0 #<= datumOff)
                                              ( emit
                                                  # (pasByteStr # step04DatumHashD)
                                                  # pconstrOf
                                                    0
                                                    [ subject
                                                    , pB desc.itemCommitment
                                                    , datumOffD
                                                    , pI (datumOff + pasInt # datumLenD)
                                                    , datumOffD
                                                    , pconstant (B emptyStackRoot)
                                                    ]
                                              )
                                              ( emit
                                                  # (pasByteStr # step05HashD)
                                                  # pconstrOf 0 [subject, pconstant (Constr 0 [])]
                                              )
                                        _ -> perror
                            ]
          _ -> \_ -> perror
    )
    ctx

-- 6. resolved_output_non_canonical/step_04_datum.main -------------------------

{- | @fraud_proofs/resolved_output_non_canonical/step_04_datum.main@.

Parameters in blueprint order: @step_05_hash@, @thread_policy@.
-}
resolvedOutputNonCanonicalStep04Datum :: Term s (PData :--> PData :--> PData :--> PUnit)
resolvedOutputNonCanonicalStep04Datum = plam $ \step05HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest state move ->
        pfieldsN 5 rest $ \case
          [chunkProofD, nextChunkOptD, revealedD, tailRootD, nodeBudgetD] -> \_ ->
            pfieldsN 6 (pconstrFields state) $ \case
              [subject, itemCommD, datumStartD, datumEndD, cursorD, stackRootD] -> \_ ->
                plet (pasList # revealedD) $ \revealed ->
                  plet (pasByteStr # tailRootD) $ \tailRoot ->
                    pguard (pstackRoot # revealed # tailRoot #== pasByteStr # stackRootD) $
                      plet (pasByteStr # itemCommD) $ \itemComm ->
                        pguard (pverifyChunk # itemComm # chunkProofD) $
                          pats [3, 4, 5] (pconstrFields chunkProofD) $ \case
                            [totalLenD, chunkIdxD, chunkBytesD] ->
                              plet (pasInt # cursorD) $ \cursor ->
                                plet (pdiv # pminInt cursor (pasInt # totalLenD - 1) # pconstant chunkBytes) $ \chunkIndex ->
                                  pguard (pasInt # chunkIdxD #== chunkIndex) $
                                    plet (chunkIndex * pconstant chunkBytes) $ \base ->
                                      plet (pasByteStr # chunkBytesD) $ \chunk ->
                                        plet (base + plengthBS # chunk) $ \currentEnd ->
                                          plet (pasInt # datumEndD) $ \datumEnd ->
                                            plet
                                              ( pconstr nextChunkOptD $ \nTag nFs ->
                                                  pcaseInt
                                                    nTag
                                                    [ -- 0: Some(next_proof)
                                                      plet (pat 0 nFs) $ \nextProofD ->
                                                        pats [4, 5] (pconstrFields nextProofD) $ \case
                                                          [nextIdxD, nextBytesD] ->
                                                            pguard
                                                              ( currentEnd #< datumEnd
                                                                  #&& pasInt # nextIdxD #== chunkIndex + 1
                                                                  #&& pverifyChunk # itemComm # nextProofD
                                                              )
                                                              (chunk <> pasByteStr # nextBytesD)
                                                          _ -> perror
                                                    , -- 1: None
                                                      pguard (datumEnd #<= currentEnd) chunk
                                                    ]
                                              )
                                              $ \window ->
                                                plet (datumEnd #<= base + plengthBS # window) $ \full ->
                                                  plet (pif full (psliceBS # 0 # (datumEnd - base) # window) window) $ \bytes ->
                                                    plet (plam $ \target expected -> move.nextHash #== target #&& move.nextState #== expected) $ \emit ->
                                                      prunV1
                                                        bytes
                                                        full
                                                        (pasInt # datumStartD - base)
                                                        (cursor - base)
                                                        revealed
                                                        tailRoot
                                                        (pasInt # nodeBudgetD)
                                                        (emit # (pasByteStr # step05HashD) # pconstrOf 0 [subject, pconstant (Constr 0 [])])
                                                        (emit # (pasByteStr # step05HashD) # pconstrOf 0 [subject, pconstant (Constr 1 [])])
                                                        ( \offset frames _ ->
                                                            emit
                                                              # move.thread.ownHash
                                                              # pconstrOf
                                                                0
                                                                [ subject
                                                                , itemCommD
                                                                , datumStartD
                                                                , datumEndD
                                                                , pI (base + offset)
                                                                , pB (pstackRoot # frames # tailRoot)
                                                                ]
                                                        )
                            _ -> perror
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 7. resolved_output_non_canonical/step_05.main -------------------------------

{- | @fraud_proofs/resolved_output_non_canonical/step_05.main@.

Parameters in blueprint order: @fraud_policy@, @fraud_address@,
@thread_policy@.
-}
resolvedOutputNonCanonicalStep05 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
resolvedOutputNonCanonicalStep05 = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFs ->
    pguard (optTag #== 0) $
      pfieldsN 2 (pconstrFields (pat 0 optFs)) $ \case
        [subject, isNonCanonD] -> \_ ->
          pguard (psubjectIsCanonical # subject) $
            plet (pfromBoolData # isNonCanonD) $ \isNonCanon ->
              pif
                (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulAcceptance)
                isNonCanon
                ( pconstr (popenedRejectionReasonV1 # subject) $ \rTag _ ->
                    pif
                      (rTag #== pconstant inputSpentOutputNonCanonicalReasonTag)
                      (pinvert isNonCanon)
                      ( isNonCanon
                          #&& ( pinvert (pleafAdmitsPhase subject (pconstant False) 7)
                                  #|| (19 #< rTag #&& rTag #< 24)
                              )
                      )
                )
        _ -> \_ -> perror
