use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/computation_thread as ct
use midgard/validation_machine/machine_types.{
  NoAuxiliaryWitness, ValidationOneStepEvidenceV1, ValidationOneStepWitnessV1,
}
use midgard/validation_machine/one_step.{
  verify_static_ledger_rules_semantics_v1,
}
use midgard/validation_semantic_v1.{Datum, continue_winning}
use midgard/validation_trace_v1.{StaticLedgerRules}

pub type ActionV1 {
  Verify {
    input_index: Int,
    output_index: Int,
    transition: ValidationOneStepWitnessV1,
  }
}

pub type SpendRedeemer =
  ct.StepRedeemer<ActionV1>

validator main(
  award_script_hash: ScriptHash,
  computation_thread_policy_id: PolicyId,
) {
  spend(
    datum: Option<Datum>,
    redeemer: SpendRedeemer,
    own_out_ref: OutputReference,
    tx: Transaction,
  ) {
    expect ct.Continue(Verify { input_index, output_index, transition }) = redeemer
    let auxiliary = NoAuxiliaryWitness
    let auxiliary_data: Data = auxiliary
    let evidence = ValidationOneStepEvidenceV1 { transition, auxiliary }
    continue_winning(
      StaticLedgerRules,
      award_script_hash,
      computation_thread_policy_id,
      datum,
      input_index,
      output_index,
      transition,
      auxiliary_data,
      fn(pre) { verify_static_ledger_rules_semantics_v1(pre, evidence) },
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
