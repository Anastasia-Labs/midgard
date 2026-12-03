use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/computation_thread as ct
use midgard/script_sources_raw_frame_v1 as raw
use midgard/validation_machine/machine_types.{ValidationOneStepWitnessV1}
use midgard/validation_script_sources_yield_v1 as source_yield
use midgard/validation_semantic_v1.{Datum, continue_winning}
use midgard/validation_semantic_yield_v1
use midgard/validation_trace_v1.{ScriptSources}

pub type ActionV1 {
  VerifyNonOutput {
    input_index: Int,
    output_index: Int,
    transition: ValidationOneStepWitnessV1,
    auxiliary: Data,
    yield_role_index: Int,
    yield_ref_input_index: Int,
  }
}

pub type SpendRedeemer =
  ct.StepRedeemer<ActionV1>

validator main(
  award_script_hash: ScriptHash,
  computation_thread_policy_id: PolicyId,
  reference_script_auth_policy_id: PolicyId,
) {
  spend(
    datum: Option<Datum>,
    redeemer: SpendRedeemer,
    own_out_ref: OutputReference,
    tx: Transaction,
  ) {
    expect
        ct.Continue(VerifyNonOutput {
          input_index,
          output_index,
          transition,
          auxiliary,
          yield_role_index,
          yield_ref_input_index,
        })
      = redeemer
    expect _ = validation_semantic_yield_v1.require_semantic_yield_v1(
      tx,
      reference_script_auth_policy_id,
      source_yield.middle_role(yield_role_index),
      yield_ref_input_index,
    )
    continue_winning(
      ScriptSources,
      award_script_hash,
      computation_thread_policy_id,
      datum,
      input_index,
      output_index,
      transition,
      auxiliary,
      fn(pre) {
        // open_frame_v1 refuses any item count but 28 (script-sources-raw-frame-v1.ak:60).
        expect _ = raw.open_frame_v1(
          pre,
          transition,
          28,
          source_yield.middle_stage(yield_role_index),
        )
        True
      },
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
