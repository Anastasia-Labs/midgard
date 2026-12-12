use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/cek_semantic_chain as chain
use midgard/cek_staged_product_v1.{advance_product_v1}
use midgard/computation_thread as ct

validator main(
  settle_script_hash: ScriptHash,
  computation_thread_policy_id: PolicyId,
) {
  spend(
    datum: Option<chain.CoreDatum>,
    redeemer: chain.LoopRedeemer,
    own_out_ref: OutputReference,
    tx: Transaction,
  ) {
    expect ct.Continue(action) = redeemer
    expect Some(step) = datum
    expect Some(bound) = step.data
    expect bound.group == 5
    chain.continue_loop(
      settle_script_hash,
      computation_thread_policy_id,
      step,
      action,
      3,
      own_out_ref,
      tx,
      fn(inner, from, end) {
        advance_product_v1(
          bound.arm,
          inner,
          action.witness,
          tx.reference_inputs,
          from,
          end,
        )
      },
    )
  }

  else(_) {
    fail
  }
}
