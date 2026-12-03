use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/computation_thread as ct
use midgard/validation_machine/machine_types.{
  ScriptPurposeScanWitness, ValidationOneStepWitnessV1,
}
use midgard/validation_machine/script_sources_late_stages.{
  verify_script_sources_stage_eight_purpose_semantics_v1,
}
use midgard/validation_semantic_v1.{Datum, continue_winning}
use midgard/validation_trace_v1.{ScriptSources}

pub type ActionV1 {
  VerifyPurpose {
    input_index: Int,
    output_index: Int,
    transition: ValidationOneStepWitnessV1,
    purpose_kind: Int,
    purpose_index: Int,
    script_hash: ByteArray,
    subject: ByteArray,
    siblings: List<ByteArray>,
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
    expect
        ct.Continue(VerifyPurpose {
          input_index,
          output_index,
          transition,
          purpose_kind,
          purpose_index,
          script_hash,
          subject,
          siblings,
        })
      = redeemer
    let auxiliary_data: Data = ScriptPurposeScanWitness {
      purpose_kind,
      purpose_index,
      script_hash,
      subject,
      siblings,
    }
    continue_winning(
      ScriptSources,
      award_script_hash,
      computation_thread_policy_id,
      datum,
      input_index,
      output_index,
      transition,
      auxiliary_data,
      fn(pre) {
        verify_script_sources_stage_eight_purpose_semantics_v1(
          pre,
          transition,
          purpose_kind,
          purpose_index,
          script_hash,
          subject,
          siblings,
        )
      },
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
