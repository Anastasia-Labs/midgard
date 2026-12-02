use aiken/crypto.{ScriptHash}
use aiken/merkle_patricia_forestry.{Proof}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/computation_thread as ct
use midgard/validation_machine/machine_types.{
  ScheduledLedgerMembershipWitness, SignerSetProofV1, ValidationOneStepWitnessV1,
}
use midgard/validation_machine/resolve_inputs.{
  verify_resolve_inputs_membership_begin_semantics_v1,
}
use midgard/validation_semantic_v1.{Datum, continue_winning}
use midgard/validation_trace_v1.{ResolveInputs}

pub type ActionV1 {
  VerifyMembershipBegin {
    input_index: Int,
    output_index: Int,
    transition: ValidationOneStepWitnessV1,
    source_kind: Int,
    item_index: Int,
    key: ByteArray,
    next_schedule_hash: ByteArray,
    descriptor_cbor: ByteArray,
    proof: Proof,
    signer_proof: SignerSetProofV1,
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
        ct.Continue(VerifyMembershipBegin {
          input_index,
          output_index,
          transition,
          source_kind,
          item_index,
          key,
          next_schedule_hash,
          descriptor_cbor,
          proof,
          signer_proof,
        })
      = redeemer
    let auxiliary = ScheduledLedgerMembershipWitness {
      source_kind,
      item_index,
      key,
      next_schedule_hash,
      value: descriptor_cbor,
      proof,
      signer_proof,
    }
    let auxiliary_data: Data = auxiliary
    continue_winning(
      ResolveInputs,
      award_script_hash,
      computation_thread_policy_id,
      datum,
      input_index,
      output_index,
      transition,
      auxiliary_data,
      fn(pre) {
        verify_resolve_inputs_membership_begin_semantics_v1(
          pre,
          transition,
          source_kind,
          item_index,
          key,
          next_schedule_hash,
          descriptor_cbor,
          proof,
          signer_proof,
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
