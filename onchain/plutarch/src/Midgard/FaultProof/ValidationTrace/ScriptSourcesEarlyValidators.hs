{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-trace ScriptSources early-stage semantic validators (7 real
blueprint validators, 14 handlers `.spend` + `.else`) under
@onchain/aiken/validators/fraud-proofs/validation-trace/@:

* @script_sources_stage_zero_begin_semantic_v1.main@ ('vtSsStageZeroBeginSemanticV1')
* @script_sources_stage_zero_finish_semantic_v1.main@ ('vtSsStageZeroFinishSemanticV1')
* @script_sources_stage_zero_hash_advance_semantic_v1.main@ ('vtSsStageZeroHashAdvanceSemanticV1')
* @script_sources_stage_zero_hash_block_semantic_v1.main@ ('vtSsStageZeroHashBlockSemanticV1')
* @script_sources_stage_zero_hash_terminal_semantic_v1.main@ ('vtSsStageZeroHashTerminalSemanticV1')
* @script_sources_stage_one_finish_semantic_v1.main@ ('vtSsStageOneFinishSemanticV1')
* @script_sources_stage_one_redeemer_semantic_v1.main@ ('vtSsStageOneRedeemerSemanticV1')

All 7 validators are @Env@-free and route through
"Midgard.FaultProof.ValidationTrace.Resolution"'s 'pcontinueWinning' /
'semanticWinningValidator', enforcing @Anyone@ mover, @ThreadFee
maxDisputeMoveFeeLovelace@, and D2 same-name sibling-thread uniqueness via
'pthreadInput'.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ never decodes spend
redeemers for any of these 7 validators (it builds transactions and reads
datums / auxiliary evidence only).
-}
module Midgard.FaultProof.ValidationTrace.ScriptSourcesEarlyValidators (
  vtSsStageZeroBeginSemanticV1,
  vtSsStageZeroFinishSemanticV1,
  vtSsStageZeroHashAdvanceSemanticV1,
  vtSsStageZeroHashBlockSemanticV1,
  vtSsStageZeroHashTerminalSemanticV1,
  vtSsStageOneFinishSemanticV1,
  vtSsStageOneRedeemerSemanticV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.ScriptSourcesEarlyStages (
  auxNoAuxiliaryWitness,
  auxScriptSourceHashBlockWitness,
  auxTransactionFieldChunkWitness,
  auxTransactionRedeemerItemBeginWitness,
  pverifyScriptSourcesStageOneBeginRawSemantics,
  pverifyScriptSourcesStageOneFinishRawSemanticsV1,
  pverifyScriptSourcesStageZeroBeginSemanticsV1,
  pverifyScriptSourcesStageZeroFinishSemanticsV1,
  pverifyScriptSourcesStageZeroHashAdvanceSemanticsV1,
  pverifyScriptSourcesStageZeroHashBlockSemanticsV1,
  pverifyScriptSourcesStageZeroHashTerminalSemanticsV1,
 )
import Midgard.FaultProof.ValidationTrace.Core (phaseScriptSources)
import Midgard.FaultProof.ValidationTrace.Resolution (
  semanticWinningActionValidator,
  semanticWinningActionValidator4,
 )
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pconstrFields,
  pconstrOf,
  pfieldsN,
 )
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (Constr))

-- Shared builders -------------------------------------------------------------

-- | 2-param @NoAuxiliaryWitness@ ScriptSources semantic validator.
noAuxScriptSourcesValidator ::
  Env ->
  (forall s. Term s (PData :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
noAuxScriptSourcesValidator env verifyFn =
  semanticWinningActionValidator env phaseScriptSources $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr auxNoAuxiliaryWitness []))
          (\pre -> verifyFn # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | 4-param ScriptSources semantic validator taking @(award_script_hash,
-- computation_thread_policy_id, field_preimage_certificate_policy_id,
-- field_grammar_certificate_policy_id)@.
grammarDoorScriptSourcesValidator ::
  Env ->
  ( forall s.
    Term s (PBuiltinList PData) ->
    MachineFieldDoor s ->
    Term s PByteString ->
    (Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData -> (Term s PData -> Term s PBool) -> Term s PBool) ->
    Term s PBool
  ) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
grammarDoorScriptSourcesValidator env runAction =
  semanticWinningActionValidator4 env phaseScriptSources $ \preimageCertPolicy grammarCertPolicy action tx k ->
    runAction
      (pconstrFields action)
      (MachineFieldDoor (pasList # pat txReferenceInputs tx) preimageCertPolicy)
      grammarCertPolicy
      k

-- 1. script_sources_stage_zero_begin_semantic_v1.main -------------------------

{- | @fraud_proofs/validation_trace/script_sources_stage_zero_begin_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @field_preimage_certificate_policy_id@,
@field_grammar_certificate_policy_id@.
-}
vtSsStageZeroBeginSemanticV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsStageZeroBeginSemanticV1 env =
  grammarDoorScriptSourcesValidator env $ \aFs door grammarPolicy k ->
    pfieldsN 7 aFs $ \case
      [inIdxD, outIdxD, transition, fiD, iiD, carriage, route] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxTransactionFieldChunkWitness [fiD, iiD, carriage])
          ( \pre ->
              pverifyScriptSourcesStageZeroBeginSemanticsV1
                door
                grammarPolicy
                route
                (pasInt # fiD)
                (pasInt # iiD)
                carriage
                pre
                transition
          )
      _ -> \_ -> error "pfieldsN 7 binds seven fields"

-- 2. script_sources_stage_zero_finish_semantic_v1.main ------------------------

{- | @fraud_proofs/validation_trace/script_sources_stage_zero_finish_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtSsStageZeroFinishSemanticV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageZeroFinishSemanticV1 env =
  noAuxScriptSourcesValidator env pverifyScriptSourcesStageZeroFinishSemanticsV1

-- 3. script_sources_stage_zero_hash_advance_semantic_v1.main ------------------

{- | @fraud_proofs/validation_trace/script_sources_stage_zero_hash_advance_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtSsStageZeroHashAdvanceSemanticV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageZeroHashAdvanceSemanticV1 env =
  noAuxScriptSourcesValidator env pverifyScriptSourcesStageZeroHashAdvanceSemanticsV1

-- 4. script_sources_stage_zero_hash_block_semantic_v1.main --------------------

{- | @fraud_proofs/validation_trace/script_sources_stage_zero_hash_block_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtSsStageZeroHashBlockSemanticV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageZeroHashBlockSemanticV1 env =
  semanticWinningActionValidator env phaseScriptSources $ \action _ k ->
    pfieldsN 5 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, chunkProof, nextChunkProof] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxScriptSourceHashBlockWitness [chunkProof, nextChunkProof])
          (\pre -> pverifyScriptSourcesStageZeroHashBlockSemanticsV1 # pre # transition # chunkProof # nextChunkProof)
      _ -> \_ -> error "pfieldsN 5 binds five fields"

-- 5. script_sources_stage_zero_hash_terminal_semantic_v1.main -----------------

{- | @fraud_proofs/validation_trace/script_sources_stage_zero_hash_terminal_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtSsStageZeroHashTerminalSemanticV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageZeroHashTerminalSemanticV1 env =
  noAuxScriptSourcesValidator env pverifyScriptSourcesStageZeroHashTerminalSemanticsV1

-- 6. script_sources_stage_one_finish_semantic_v1.main -------------------------

{- | @fraud_proofs/validation_trace/script_sources_stage_one_finish_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtSsStageOneFinishSemanticV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageOneFinishSemanticV1 env =
  noAuxScriptSourcesValidator env pverifyScriptSourcesStageOneFinishRawSemanticsV1

-- 7. script_sources_stage_one_redeemer_semantic_v1.main -----------------------

{- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @field_preimage_certificate_policy_id@,
@field_grammar_certificate_policy_id@.
-}
vtSsStageOneRedeemerSemanticV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsStageOneRedeemerSemanticV1 env =
  grammarDoorScriptSourcesValidator env $ \aFs door grammarPolicy k ->
    pfieldsN 5 aFs $ \case
      [inIdxD, outIdxD, transition, carriage, certRefIdxD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxTransactionRedeemerItemBeginWitness [carriage])
          ( \pre ->
              pverifyScriptSourcesStageOneBeginRawSemantics
                door
                grammarPolicy
                (pasInt # certRefIdxD)
                carriage
                pre
                transition
          )
      _ -> \_ -> error "pfieldsN 5 binds five fields"
