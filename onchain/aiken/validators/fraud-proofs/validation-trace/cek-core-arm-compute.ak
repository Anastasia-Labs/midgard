use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/cek_core_witness
use midgard/cek_machine_v1 as machine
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
    expect bound.group == 0
    let witness = cek_core_witness.decode_compute(action.witness)
    expect
      bound.pre.mode == machine.mode_compute && machine.verify_compute_step(
        bound.pre,
        bound.post,
        witness,
      )
    chain.continue_core(
      settle_script_hash,
      computation_thread_policy_id,
      step,
      action,
      0,
      bound.facts,
      own_out_ref,
      tx,
    )
  }

  else(_) {
    fail
  }
}
