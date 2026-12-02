use aiken/builtin
use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/cek_builtin_v1 as builtin_witness
use midgard/cek_semantic_chain as chain
use midgard/computation_thread as ct

validator main(
  settle_script_hash: ScriptHash,
  computation_thread_policy_id: PolicyId,
) {
  spend(
    datum: Option<chain.CoreDatum>,
    redeemer: chain.ArmRedeemer,
    own_out_ref: OutputReference,
    tx: Transaction,
  ) {
    expect ct.Continue(action) = redeemer
    expect Some(step) = datum
    expect Some(bound) = step.data
    expect bound.group == 10
    expect Pair(39, [tag_data,
          arguments_data]) = builtin.un_constr_data(action.witness)
    expect tag: Int = tag_data
    expect arguments: List<builtin_witness.RuntimeValueWitnessV1> = arguments_data
    expect !builtin_witness.builtin_arguments_are_well_typed_v1(tag, arguments)
    chain.continue_core(
      settle_script_hash,
      computation_thread_policy_id,
      step,
      action,
      1,
      bound.facts,
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
