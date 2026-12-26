{-# LANGUAGE OverloadedStrings #-}

{- | Validation-trace ScriptSources stage-one redeemer semantic executors
(Batch 1: 21 real blueprint validators, 42 handlers `.spend` + `.else`) under
@onchain/aiken/validators/fraud-proofs/validation-trace/@:

* Family 0 (@fold_map@): @script_sources_stage_one_redeemer_fold_map_executor_v1.main@
* Family 1 (@finalize_frame@): @script_sources_stage_one_redeemer_finalize_frame_executor_v1.main@
* Family 2 (@open_header@): @script_sources_stage_one_redeemer_open_header_executor.main@
* Family 3 (@open_tail@): @script_sources_stage_one_redeemer_open_tail_executor.main@
* Family 4 (@head@): @head_scalar@, @head_sequence@, @head_map@, @head_large_constructor@
* Family 5 (@attach_scalar@): @attach_integer@, @attach_bytes@
* Family 6 (@fold_list@): @fold_list@
* Family 7 (@advance@): @advance_integer@, @advance_bytes@, @advance_large_constructor@, @advance_large_fields@, @close@
* Family 8 (@finish_data@): @finish_data@
* Family 9 (@invalid@): @invalid_header@, @invalid_tail@, @invalid_data@, @invalid_scalar_data@

All 21 validators take @(deployment_id, computation_thread_policy_id)@ (@Env@-free),
enforce @ProverOnly@ + @ThreadFee maxDisputeMoveFeeLovelace@ and D2 same-name
sibling-thread uniqueness via 'pcontinueValidationTraceUnpacked' (and
'pthreadInput'), and unpack the 5-field execution state once for both
'pexecutionOutputIsExact' and the semantic predicate.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ never decodes spend
redeemers or @TraversalExecution@ / @OuterExecution@ datums for these 21
executors.
-}
module Midgard.FaultProof.ValidationTrace.ScriptSourcesStageOneExecutors (
  -- * Family 0–1: frame fold/finalize (v1)
  vtSsS1RedeemerFoldMapExecutorV1,
  vtSsS1RedeemerFinalizeFrameExecutorV1,

  -- * Family 2–3: outer header & tail
  vtSsS1RedeemerOpenHeaderExecutor,
  vtSsS1RedeemerOpenTailExecutor,

  -- * Family 4: head transitions
  vtSsS1RedeemerHeadScalarExecutor,
  vtSsS1RedeemerHeadSequenceExecutor,
  vtSsS1RedeemerHeadMapExecutor,
  vtSsS1RedeemerHeadLargeConstructorExecutor,

  -- * Family 5: scalar attach
  vtSsS1RedeemerAttachIntegerExecutor,
  vtSsS1RedeemerAttachBytesExecutor,

  -- * Family 6: list fold
  vtSsS1RedeemerFoldListExecutor,

  -- * Family 7: scalar & large-constructor advance / close
  vtSsS1RedeemerAdvanceIntegerExecutor,
  vtSsS1RedeemerAdvanceBytesExecutor,
  vtSsS1RedeemerAdvanceLargeConstructorExecutor,
  vtSsS1RedeemerAdvanceLargeFieldsExecutor,
  vtSsS1RedeemerCloseExecutor,

  -- * Family 8: finish data
  vtSsS1RedeemerFinishDataExecutor,

  -- * Family 9: invalid item transitions
  vtSsS1RedeemerInvalidHeaderExecutor,
  vtSsS1RedeemerInvalidTailExecutor,
  vtSsS1RedeemerInvalidDataExecutor,
  vtSsS1RedeemerInvalidScalarDataExecutor,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Thread (Mover (ProverOnly))
import Midgard.FaultProof.ValidationMachine.ScriptSources.ItemNormalization (pexecutionOutputIsExact)
import Midgard.FaultProof.ValidationMachine.ScriptSources.ItemSemantics (
  padvanceBytesFields,
  padvanceIntegerFields,
  padvanceLargeConstructorFields,
  padvanceLargeFieldsFields,
  pattachBytesFields,
  pattachIntegerFields,
  pcloseFields,
  pfinalizeFrameFields,
  pfinishDataFields,
  pfoldListFields,
  pfoldMapFields,
  pheadLargeConstructorFields,
  pheadMapFields,
  pheadScalarFields,
  pheadSequenceFields,
  pinvalidDataFields,
  pinvalidHeaderFields,
  pinvalidScalarDataFields,
  pinvalidTailFields,
  popenHeaderFields,
  popenTailFields,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerNorm (
  advanceFamily,
  attachScalarFamily,
  finalizeFrameFamily,
  finishDataFamily,
  foldListFamily,
  foldMapFamily,
  headFamily,
  invalidFamily,
  openHeaderFamily,
  openTailFamily,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (
  pcontinueValidationTraceUnpacked,
  pwithVtSpendUnpacked,
 )
import Midgard.Lib.Context (pscriptHashOf)
import Midgard.Lib.Data (
  pconstrFields,
  pfieldsN,
  (#&&),
 )
import Plutarch.Prelude hiding ((#&&), (#||))

-- Shared 2-parameter executor validator builder -------------------------------

{- | Shared 2-param @(deployment_id, computation_thread_policy_id)@ spend
validator for all 21 stage-one redeemer executors:
* @Continue(Execute { input_index, output_index })@ redeemer (D1: ignores unread
  trailing fields on single-constructor @Execute@);
* @ProverOnly@ + @ThreadFee maxDisputeMoveFeeLovelace@ continuation with D2
  same-name sibling-thread uniqueness via 'pcontinueValidationTraceUnpacked';
* L15: reads @input_script_hash@ directly from the spent thread's payment
  credential;
* unpacks the 5-field execution state once for both 'pexecutionOutputIsExact'
  and the executor's semantic predicate.
-}
executorValidator ::
  Env ->
  Integer ->
  (forall s. Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
executorValidator env family checkSemantics = plam $ \deploymentIdData threadPolicyData ctx ->
  plet (pasByteStr # threadPolicyData) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \tx ownRef proverD expiryHeaderD stateD action ->
      pfieldsN 2 (pconstrFields action) $ \case
        [inIdxD, outIdxD] -> \_ ->
          pcontinueValidationTraceUnpacked
            env
            ProverOnly
            threadPolicy
            proverD
            expiryHeaderD
            (pasInt # inIdxD)
            (pasInt # outIdxD)
            ownRef
            tx
            $ \inAddr _ _ outputScriptHash outputState ->
              pfieldsN 5 (pconstrFields stateD) $ \case
                [outputD, curD, nextD, actD, srcOptD] -> \_ ->
                  pexecutionOutputIsExact
                    outputD
                    (pasByteStr # deploymentIdData)
                    (pconstant family)
                    (pscriptHashOf inAddr)
                    outputScriptHash
                    outputState
                    #&& checkSemantics curD nextD actD srcOptD
                _ -> \_ -> perror
        _ -> \_ -> perror

-- All 21 blueprint validators -------------------------------------------------

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_map_executor_v1.main@.
vtSsS1RedeemerFoldMapExecutorV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerFoldMapExecutorV1 env = executorValidator env foldMapFamily pfoldMapFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finalize_frame_executor_v1.main@.
vtSsS1RedeemerFinalizeFrameExecutorV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerFinalizeFrameExecutorV1 env = executorValidator env finalizeFrameFamily pfinalizeFrameFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_header_executor.main@.
vtSsS1RedeemerOpenHeaderExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerOpenHeaderExecutor env = executorValidator env openHeaderFamily popenHeaderFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_tail_executor.main@.
vtSsS1RedeemerOpenTailExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerOpenTailExecutor env = executorValidator env openTailFamily popenTailFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_scalar_executor.main@.
vtSsS1RedeemerHeadScalarExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerHeadScalarExecutor env = executorValidator env headFamily pheadScalarFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_sequence_executor.main@.
vtSsS1RedeemerHeadSequenceExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerHeadSequenceExecutor env = executorValidator env headFamily pheadSequenceFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_map_executor.main@.
vtSsS1RedeemerHeadMapExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerHeadMapExecutor env = executorValidator env headFamily pheadMapFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_large_constructor_executor.main@.
vtSsS1RedeemerHeadLargeConstructorExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerHeadLargeConstructorExecutor env = executorValidator env headFamily pheadLargeConstructorFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_integer_executor.main@.
vtSsS1RedeemerAttachIntegerExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerAttachIntegerExecutor env = executorValidator env attachScalarFamily pattachIntegerFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_bytes_executor.main@.
vtSsS1RedeemerAttachBytesExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerAttachBytesExecutor env = executorValidator env attachScalarFamily pattachBytesFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_list_executor.main@.
vtSsS1RedeemerFoldListExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerFoldListExecutor env = executorValidator env foldListFamily pfoldListFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_integer_executor.main@.
vtSsS1RedeemerAdvanceIntegerExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerAdvanceIntegerExecutor env = executorValidator env advanceFamily padvanceIntegerFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_bytes_executor.main@.
vtSsS1RedeemerAdvanceBytesExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerAdvanceBytesExecutor env = executorValidator env advanceFamily padvanceBytesFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_constructor_executor.main@.
vtSsS1RedeemerAdvanceLargeConstructorExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerAdvanceLargeConstructorExecutor env = executorValidator env advanceFamily padvanceLargeConstructorFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_fields_executor.main@.
vtSsS1RedeemerAdvanceLargeFieldsExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerAdvanceLargeFieldsExecutor env = executorValidator env advanceFamily padvanceLargeFieldsFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_close_executor.main@.
vtSsS1RedeemerCloseExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerCloseExecutor env = executorValidator env advanceFamily pcloseFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finish_data_executor.main@.
vtSsS1RedeemerFinishDataExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerFinishDataExecutor env = executorValidator env finishDataFamily pfinishDataFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_header_executor.main@.
vtSsS1RedeemerInvalidHeaderExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerInvalidHeaderExecutor env = executorValidator env invalidFamily pinvalidHeaderFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_tail_executor.main@.
vtSsS1RedeemerInvalidTailExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerInvalidTailExecutor env = executorValidator env invalidFamily pinvalidTailFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_data_executor.main@.
vtSsS1RedeemerInvalidDataExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerInvalidDataExecutor env = executorValidator env invalidFamily pinvalidDataFields

-- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_scalar_data_executor.main@.
vtSsS1RedeemerInvalidScalarDataExecutor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerInvalidScalarDataExecutor env = executorValidator env invalidFamily pinvalidScalarDataFields
