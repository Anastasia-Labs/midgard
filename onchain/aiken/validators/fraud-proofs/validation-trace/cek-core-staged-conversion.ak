use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/cek_semantic_chain as chain
use midgard/cek_staged_arm_v1 as staged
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
    expect
      staged.verify_staged_conversion_v1(
        bound,
        action.witness,
        tx.reference_inputs,
      )
    chain.continue_core(
      settle_script_hash,
      computation_thread_policy_id,
      step,
      action,
      3,
      bound.facts,
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
