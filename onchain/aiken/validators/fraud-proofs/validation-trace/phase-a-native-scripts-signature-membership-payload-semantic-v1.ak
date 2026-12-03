use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/bounded_item_v1.{ChunkProofV1}
use midgard/computation_thread as ct
use midgard/validation_machine/machine_types.{
  NativeScriptTokenWitness, SignerSetProofV1, ValidationOneStepWitnessV1,
}
use midgard/validation_machine/phase_a_native_scripts.{
  verify_phase_a_native_signature_membership_payload_semantics_v1,
  verify_phase_a_native_signature_no_proof_payload_semantics_v1,
}
use midgard/validation_semantic_v1.{Datum, continue_winning}
use midgard/validation_trace_v1.{PhaseANativeScripts}

pub type ActionV1 {
  VerifyToken {
    input_index: Int,
    output_index: Int,
    transition: ValidationOneStepWitnessV1,
    chunk_proof: ChunkProofV1,
    next_chunk_proof: Option<ChunkProofV1>,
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
        ct.Continue(VerifyToken {
          input_index,
          output_index,
          transition,
          chunk_proof,
          next_chunk_proof,
          signer_proof,
        })
      = redeemer
    let auxiliary = NativeScriptTokenWitness {
      chunk_proof,
      next_chunk_proof,
      signer_proof,
    }
    let auxiliary_data: Data = auxiliary
    continue_winning(
      PhaseANativeScripts,
      award_script_hash,
      computation_thread_policy_id,
      datum,
      input_index,
      output_index,
      transition,
      auxiliary_data,
      fn(pre) {
        when signer_proof is {
          SignerSetProofV1.NoSignerSetProof ->
            verify_phase_a_native_signature_no_proof_payload_semantics_v1(
              pre,
              transition,
              chunk_proof,
              next_chunk_proof,
            )
          SignerSetProofV1.SignerMembershipProof {
            peaks,
            signer_index,
            siblings,
          } ->
            verify_phase_a_native_signature_membership_payload_semantics_v1(
              pre,
              transition,
              chunk_proof,
              next_chunk_proof,
              peaks,
              signer_index,
              siblings,
            )
          _ -> False
        }
      },
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
