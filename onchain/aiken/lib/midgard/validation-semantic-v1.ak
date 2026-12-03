use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/computation_thread as ct
use midgard/fraud_proofs/common.{Anyone, continue_validation_trace}
use midgard/validation_machine/machine_types.{ValidationOneStepWitnessV1}
use midgard/validation_resolution_v1
use midgard/validation_trace_v1

pub type Datum =
  ct.StepDatum<validation_resolution_v1.PreparedValidationResolutionStateV1>

/// The predicate receives the prepared resolution's pre-state.
pub fn continue_winning(
  expected_phase: validation_trace_v1.ValidationPhase,
  award_script_hash: ScriptHash,
  computation_thread_policy_id: PolicyId,
  datum: Option<Datum>,
  input_index: Int,
  output_index: Int,
  transition: ValidationOneStepWitnessV1,
  auxiliary: Data,
  semantic_transition_is_valid: fn(validation_trace_v1.ValidationMachineStateV1) ->
    Bool,
  own_out_ref: OutputReference,
  tx: Transaction,
) -> Bool {
  expect Some(step_datum) = datum
  let transition_data: Data = transition
  continue_validation_trace(
    computation_thread_policy_id,
    step_datum,
    input_index,
    output_index,
    own_out_ref,
    tx,
    Anyone,
    fn(
      _input_script_hash,
      _computation_thread_token_asset_name,
      _fraud_prover,
      input_state,
      output_script_hash,
      output_state,
    ) {
      expect Some(state) = input_state
      let expected_output_state: Data = validation_resolution_v1.winning_resolution()
      and {
        validation_resolution_v1.prepared_resolution_is_well_formed(state),
        state.resolution.pre_state.phase == expected_phase,
        validation_resolution_v1.hash_one_step_evidence(
          transition_data,
          auxiliary,
        ) == state.evidence_hash,
        semantic_transition_is_valid(state.resolution.pre_state),
        output_script_hash == award_script_hash,
        output_state == expected_output_state,
      }
    },
  )
}
