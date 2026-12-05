use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/computation_thread as ct
use midgard/validation_machine/machine_types.{
  LedgerOutputProofBeginWitness, ValidationOneStepWitnessV1,
}
use midgard/validation_machine/script_sources.{
  verify_script_sources_output_proof_begin_semantics_v1,
}
use midgard/validation_semantic_v1.{Datum, continue_winning}
use midgard/validation_trace_v1.{ScriptSources}

pub type ActionV1 {
  VerifyOutputProofBegin {
    input_index: Int,
    output_index: Int,
    transition: ValidationOneStepWitnessV1,
    ledger_output_index: Int,
    total_length: Int,
    item_commitment: ByteArray,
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
        ct.Continue(VerifyOutputProofBegin {
          input_index,
          output_index,
          transition,
          ledger_output_index,
          total_length,
          item_commitment,
          siblings,
        })
      = redeemer
    let auxiliary = LedgerOutputProofBeginWitness {
      output_index: ledger_output_index,
      total_length,
      item_commitment,
      siblings,
    }
    let auxiliary_data: Data = auxiliary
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
        verify_script_sources_output_proof_begin_semantics_v1(
          pre,
          transition,
          ledger_output_index,
          total_length,
          item_commitment,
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
