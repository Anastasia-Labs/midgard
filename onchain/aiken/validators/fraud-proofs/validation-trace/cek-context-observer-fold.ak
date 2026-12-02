use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/cek_context_chain as chain
use midgard/cek_context_observer as observer
use midgard/computation_thread as ct
use midgard/fraud_proofs/common.{ProverOnly, continue_validation_trace}

validator main(
  settle_script_hash: ScriptHash,
  computation_thread_policy_id: PolicyId,
) {
  spend(
    datum: Option<ct.StepDatum<observer.ObserverPending>>,
    redeemer: chain.ContextRedeemer,
    own_out_ref: OutputReference,
    tx: Transaction,
  ) {
    expect ct.Continue(action) = redeemer
    expect Some(step) = datum
    expect Some(pending) = step.data
    expect staged: chain.ContextStaged = pending.staged
    expect staged.context.stage == 5
    expect chain.auxiliary_is_bound(staged.bound, action.auxiliary)
    let next: Data = chain.ContextVerified {
      staged: pending.staged,
      successor: observer.next_observer(staged, pending.opening),
    }
    continue_validation_trace(
      computation_thread_policy_id,
      step,
      action.input_index,
      action.output_index,
      own_out_ref,
      tx,
      ProverOnly,
      fn(_, _, _, _, hash, state) {
        hash == settle_script_hash && state == next
      },
    )
  }

  else(_) {
    fail
  }
}
