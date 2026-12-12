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
    expect bound.group == 4
    let item = chain.decode_builtin_success(bound.arm, action.witness)
    expect
      builtin_witness.verify_direct_structured_semantics(
        item.tag,
        item.arguments,
        item.result,
      )
    let next_facts = bound.facts
    chain.continue_core(
      settle_script_hash,
      computation_thread_policy_id,
      step,
      action,
      2,
      next_facts,
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
