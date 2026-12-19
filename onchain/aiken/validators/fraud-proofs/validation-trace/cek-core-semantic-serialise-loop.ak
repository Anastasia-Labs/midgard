use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/cek_semantic_chain as chain
use midgard/cek_serialise_loop_v1.{SerialiseHop, advance_serialise_v1}
use midgard/computation_thread as ct

validator main(
  settle_script_hash: ScriptHash,
  computation_thread_policy_id: PolicyId,
) {
  spend(
    datum: Option<chain.CoreDatum>,
    redeemer: cek_serialise_loop_v1.SerialiseRedeemer,
    own_out_ref: OutputReference,
    tx: Transaction,
  ) {
    expect
        ct.Continue(SerialiseHop {
          input_index,
          output_index,
          witness,
          end,
          hop,
        })
      = redeemer
    expect Some(step) = datum
    expect Some(bound) = step.data
    expect bound.group == 5
    chain.continue_loop(
      settle_script_hash,
      computation_thread_policy_id,
      step,
      chain.LoopArm { input_index, output_index, witness, end },
      3,
      own_out_ref,
      tx,
      fn(inner, from, end) {
        advance_serialise_v1(inner, hop, tx.reference_inputs, from, end)
      },
    )
  }

  else(_) {
    fail
  }
}
