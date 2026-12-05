use aiken/collection/list
use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/computation_thread as ct
use midgard/fraud_proofs/common.{ProverOnly, continue_validation_trace}
use midgard/validation_machine/machine_types as vm_machine_types
use midgard/validation_resolution_v1
use midgard/validation_trace_v1

pub type Datum =
  ct.StepDatum<validation_resolution_v1.ValidationResolutionStateV1>

pub type PrepareSelectedActionV1 {
  PrepareSelected {
    input_index: Int,
    output_index: Int,
    semantic_resolver_index: Int,
    transition: vm_machine_types.ValidationOneStepWitnessV1,
    auxiliary: Data,
  }
}

pub type PrepareSelectedSpendRedeemer =
  ct.StepRedeemer<PrepareSelectedActionV1>

/// Routes one authenticated phase-level boundary to exactly one narrow
/// semantic proof family. The selector is intentionally not part of the
/// evidence hash: the selected validator reconstructs and authenticates the
/// complete transition/auxiliary evidence, so choosing the wrong family
/// cannot produce a winning resolution. The deployed resolver list is
/// trusted; its size is asserted off-chain at parameter application.
pub fn prepare_selected(
  expected_phase: validation_trace_v1.ValidationPhase,
  semantic_resolver_script_hashes: List<ScriptHash>,
  computation_thread_token_policy_id: PolicyId,
  datum: Option<Datum>,
  redeemer: PrepareSelectedSpendRedeemer,
  own_out_ref: OutputReference,
  tx: Transaction,
) -> Bool {
  expect
      ct.Continue(PrepareSelected {
        input_index,
        output_index,
        semantic_resolver_index,
        transition,
        auxiliary,
      })
    = redeemer
  expect Some(step_datum) = datum
  expect Some(semantic_resolver_script_hash) = list.at(
    semantic_resolver_script_hashes,
    semantic_resolver_index,
  )
  continue_validation_trace(
    computation_thread_token_policy_id,
    step_datum,
    input_index,
    output_index,
    own_out_ref,
    tx,
    ProverOnly,
    fn(
      _input_script_hash,
      _computation_thread_token_asset_name,
      _fraud_prover,
      input_state,
      output_script_hash,
      output_state,
    ) {
      expect Some(state) = input_state
      let expected_output_state: Data = validation_resolution_v1.prepare_semantic_resolution(
        state,
        transition,
        auxiliary,
      )
      and {
        state.pre_state.phase == expected_phase,
        output_script_hash == semantic_resolver_script_hash,
        output_state == expected_output_state,
      }
    },
  )
}
