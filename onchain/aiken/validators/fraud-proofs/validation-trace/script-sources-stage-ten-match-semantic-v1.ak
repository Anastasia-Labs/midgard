use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/computation_thread as ct
use midgard/script_sources_descriptor as descriptor
use midgard/validation_machine/machine_types.{ValidationOneStepWitnessV1}
use midgard/validation_machine/script_sources_late_stages as semantics
use midgard/validation_semantic_v1.{Datum, continue_winning}
use midgard/validation_semantic_yield_v1 as yielding
use midgard/validation_trace_v1.{ScriptSources}

pub type ActionV1 {
  VerifyRedeemerItemStep {
    input_index: Int,
    output_index: Int,
    transition: ValidationOneStepWitnessV1,
    claim: descriptor.DescriptorStepClaim,
    yield_to_ref_input_index: Int,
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
        ct.Continue(VerifyRedeemerItemStep {
          input_index,
          output_index,
          transition,
          claim,
          yield_to_ref_input_index,
        })
      = redeemer
    expect _ = yielding.require_semantic_yield_v1(
      tx,
      reference_script_auth_policy_id,
      "V1VtSsRedeemerItemStepYield",
      yield_to_ref_input_index,
    )
    let auxiliary: Data = descriptor.auxiliary(claim)
    continue_winning(
      ScriptSources,
      award_script_hash,
      computation_thread_policy_id,
      datum,
      input_index,
      output_index,
      transition,
      auxiliary,
      fn(pre) { semantics.verify_descriptor_match(pre, transition, claim) },
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
