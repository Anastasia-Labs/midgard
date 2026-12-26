{-# LANGUAGE DuplicateRecordFields #-}

{- | The nine @direct_script_derivation/source_*.main@ validators (P050 + P051):

* @source_lookup.main@: authenticates a purpose's optional @SourceV1@ against
  the completed source MPF, keeping the exact wire shape of @Option<SourceV1>@
  (per @PORT-STATE.md@ because @missing_script_source@ and @claim_terminal@ read
  that field by position).
* @source_start.main@: opens field 0 (spend inputs) and seeds @StateV1@.
* @source_resolved.main@: collects a bounded batch of input out-refs (field 0
  or 1) to @source_authenticate@, or hands a complete field to
  @source_input_finish@.
* @source_authenticate.main@: authenticates each out-ref's ledger output
  descriptor against @event_pre_root@ and hands optional candidates to
  @source_map@.
* @source_map.main@: admits each candidate into the source MPF under
  @priority_precedes_v1@ and returns to @resume_script_hash@.
* @source_input_finish.main@: independently reopens field 0 or 1 to confirm
  exhaustion and transitions @0 -> 1@ (to @resume_script_hash@) or @1 -> 6@ (to
  @source_grammar@).
* @source_grammar.main@: certifies field-6 envelopes in batches, looping to
  itself while certifying and advancing to @source_witnesses@ once complete.
* @source_witnesses.main@: collects a bounded batch of field-6 witness scripts
  to @source_map@, or hands a complete state to @source_finish@.
* @source_finish.main@: independently reopens field 6 to confirm exhaustion and
  emits @BoundIndexV1@ to the family entry.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/direct-purpose-family/{source-walk,purpose-routes,submit}.ts@
encode spend redeemers (@Data.to@) and decode only step datums. All written
output datums match the canonical wire layout byte for byte, and spend
redeemers are read by position (D1) except @source_lookup@'s @source@ field
which keeps its exact shape.
-}
module Midgard.FaultProof.DirectScriptDerivation.SourceValidators (
  dsdSourceLookup,
  dsdSourceStart,
  dsdSourceResolved,
  dsdSourceAuthenticate,
  dsdSourceMap,
  dsdSourceInputFinish,
  dsdSourceGrammar,
  dsdSourceWitnesses,
  dsdSourceFinish,
) where

import Midgard.FaultProof.DirectScriptDerivation.Source (
  padmitPendingV1,
  padvanceFieldV1,
  pauthenticateResolvedInputsV1,
  pcertifyWitnessesV1,
  ppurposeWorkersStrictLookupV1,
  pselectResolvedInputsV1,
  pselectWitnessBatchV1,
  psourceScanFinishV1,
  psourceScanInitialV1,
 )
import Midgard.FaultProof.Step (Move (..), indexedStep)
import Midgard.FaultProof.SubjectStep (pfromBoolData)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  (#&&),
  pat,
  pcaseInt,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @fraud_proofs/direct_script_derivation/source_lookup.main@.

Parameters in blueprint order: @next_step_script_hash@,
@computation_thread_token_policy_id@, @ctx@.
-}
dsdSourceLookup :: Term s (PData :--> PData :--> PData :--> PUnit)
dsdSourceLookup = plam $ \nextStepHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest selection move ->
        pfieldsN 2 rest $ \case
          [sourceOptD, proofD] -> \_ ->
            move.nextHash #== pasByteStr # nextStepHashD
              #&& move.nextState #== ppurposeWorkersStrictLookupV1 selection sourceOptD (pasList # proofD)
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/source_start.main@.

Parameters in blueprint order: @resolved_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdSourceStart :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdSourceStart = plam $ \resolvedHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest bound move ->
        move.nextHash #== pasByteStr # resolvedHashD
          #&& move.nextState
            #== psourceScanInitialV1
              bound
              (pat 0 rest)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/source_resolved.main@.

Parameters in blueprint order: @authenticate_script_hash@,
@input_finish_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@, @ctx@.
-}
dsdSourceResolved :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
dsdSourceResolved = plam $ \authHashD inputFinishHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest state move ->
        pcaseInt
          arm
          [ -- 0: ResolveScan { input_index, output_index, opening, checkpoint, budget }
            pfieldsN 3 rest $ \case
              [openingD, cpBytesD, budgetD] -> \_ ->
                let resolved =
                      pselectResolvedInputsV1
                        state
                        openingD
                        (pasByteStr # cpBytesD)
                        (pasInt # budgetD)
                        (pasList # move.field txReferenceInputs)
                        (pasByteStr # certPolicyD)
                 in move.nextHash #== pasByteStr # authHashD
                      #&& move.nextState #== pconstrOf 0 [pB move.thread.ownHash, resolved]
              _ -> \_ -> perror
          , -- 1: Advance { input_index, output_index }
            pguard (pfromBoolData # pat 2 (pconstrFields state)) $
              move.nextHash #== pasByteStr # inputFinishHashD
                #&& move.nextState #== pconstrOf 0 [pB move.thread.ownHash, state]
          ]
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/source_authenticate.main@.

Parameters in blueprint order: @map_script_hash@,
@computation_thread_token_policy_id@, @ctx@.
-}
dsdSourceAuthenticate :: Term s (PData :--> PData :--> PData :--> PUnit)
dsdSourceAuthenticate = plam $ \mapHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest state move ->
        pfieldsN 2 (pconstrFields state) $ \case
          [resumeHashD, resolvedD] -> \_ ->
            move.nextHash #== pasByteStr # mapHashD
              #&& move.nextState
                #== pconstrOf 0 [resumeHashD, pauthenticateResolvedInputsV1 resolvedD (pasList # pat 0 rest)]
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/source_map.main@.

Parameters in blueprint order: @computation_thread_token_policy_id@, @ctx@.
-}
dsdSourceMap :: Term s (PData :--> PData :--> PUnit)
dsdSourceMap = plam $ \threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest state move ->
        pfieldsN 2 (pconstrFields state) $ \case
          [resumeHashD, pendingD] -> \_ ->
            move.nextHash #== pasByteStr # resumeHashD
              #&& move.nextState #== padmitPendingV1 pendingD (pasList # pat 0 rest)
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/source_input_finish.main@.

Parameters in blueprint order: @witness_grammar_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdSourceInputFinish :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdSourceInputFinish = plam $ \witnessGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest resumeState move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, nextOpeningD] -> \_ ->
            pfieldsN 2 (pconstrFields resumeState) $ \case
              [resumeHashD, scanStateD] -> \_ ->
                padvanceFieldV1
                  scanStateD
                  openingD
                  (pasByteStr # cpBytesD)
                  nextOpeningD
                  (pasList # move.field txReferenceInputs)
                  (pasByteStr # certPolicyD)
                  $ \expected isField6 ->
                    move.nextHash #== pif isField6 (pasByteStr # witnessGrammarHashD) (pasByteStr # resumeHashD)
                      #&& move.nextState #== expected
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/source_grammar.main@.

Parameters in blueprint order: @witness_scan_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdSourceGrammar :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdSourceGrammar = plam $ \witnessScanHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest scanState move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            pcertifyWitnessesV1
              scanState
              openingD
              (pasByteStr # cpBytesD)
              (pasInt # budgetD)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
              $ \expected isWalking ->
                move.nextHash #== pif isWalking (pasByteStr # witnessScanHashD) move.thread.ownHash
                  #&& move.nextState #== expected
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/source_witnesses.main@.

Parameters in blueprint order: @map_script_hash@, @finish_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdSourceWitnesses :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
dsdSourceWitnesses = plam $ \mapHashD finishHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest state move ->
        pcaseInt
          arm
          [ -- 0: WitnessScan { input_index, output_index, opening, checkpoint, budget }
            pfieldsN 3 rest $ \case
              [openingD, cpBytesD, budgetD] -> \_ ->
                let pending =
                      pselectWitnessBatchV1
                        state
                        openingD
                        (pasByteStr # cpBytesD)
                        (pasInt # budgetD)
                        (pasList # move.field txReferenceInputs)
                        (pasByteStr # certPolicyD)
                 in move.nextHash #== pasByteStr # mapHashD
                      #&& move.nextState #== pconstrOf 0 [pB move.thread.ownHash, pending]
              _ -> \_ -> perror
          , -- 1: Finish { input_index, output_index }
            pguard (pfromBoolData # pat 2 (pconstrFields state)) $
              move.nextHash #== pasByteStr # finishHashD
                #&& move.nextState #== state
          ]
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/source_finish.main@.

Parameters in blueprint order: @next_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdSourceFinish :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdSourceFinish = plam $ \nextHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 2 rest $ \case
          [openingD, cpBytesD] -> \_ ->
            move.nextHash #== pasByteStr # nextHashD
              #&& move.nextState
                #== psourceScanFinishV1
                  state
                  openingD
                  (pasByteStr # cpBytesD)
                  (pasList # move.field txReferenceInputs)
                  (pasByteStr # certPolicyD)
          _ -> \_ -> perror
    )
    ctx
