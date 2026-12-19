use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/cek_builtin_v1 as builtin_witness
use midgard/cek_semantic_chain as chain
use midgard/computation_thread as ct

validator main(
  nodes_script_hash: ScriptHash,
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
    expect bound.group == 6
    let item = chain.map_item(bound, action.witness)
    let budget = builtin_witness.direct_builtin_budget_v1(
      item.tag,
      item.arguments,
    )
    let next_facts: Data = chain.MapProjection {
      arguments: item.arguments,
      result: item.result,
      budget,
    }
    chain.continue_core(
      nodes_script_hash,
      computation_thread_policy_id,
      step,
      action,
      1,
      next_facts,
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
