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
    expect bound.group == 5
    let item = chain.semantic_item(bound, action.witness)
    expect material: builtin_witness.SemanticBuiltinWitnessV1 = item.material
    expect
      builtin_witness.verify_semantic_list_construct(
        item.tag,
        item.arguments,
        item.result,
        material,
      )
    let next_facts = bound.facts
    chain.continue_core(
      settle_script_hash,
      computation_thread_policy_id,
      step,
      action,
      3,
      next_facts,
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
