use aiken/crypto.{ScriptHash}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction}
use midgard/computation_thread as ct
use midgard/fraud_proofs/common.{cancel, continue}
use midgard/fraud_proofs/proof_thread_substrate_v1 as substrate
use midgard/fraud_proofs/spend_input_signer_missing/rule.{bind_spend_input_v1}
use midgard/fraud_proofs/spend_input_signer_missing/step_01_pre_state.{
  Args, Datum, SpendRedeemer,
}

/// Binds the ledger the selected input resolves against: the UTxO root before
/// the subject's own event, not the block-start root, so an output an earlier
/// event of the same block created is a member.
validator main(step_02_hash: ScriptHash, thread_policy: PolicyId) {
  spend(
    datum: Option<Datum>,
    redeemer: SpendRedeemer,
    own_ref: OutputReference,
    tx: Transaction,
  ) {
    when redeemer is {
      ct.Cancel { input_index, computation_thread_mint_redeemer_index } ->
        cancel(
          thread_policy,
          datum,
          input_index,
          own_ref,
          computation_thread_mint_redeemer_index,
          tx,
        )
      ct.Continue(Args {
        input_index,
        output_index,
        header,
        event_membership,
        step_membership,
      }) -> {
        let Transaction { inputs, outputs, .. } = tx
        expect Some(step_datum) = datum
        let _, thread_name, _, state, next_hash, next_state <- continue(
          thread_policy,
          step_datum,
          input_index,
          output_index,
          own_ref,
          inputs,
          outputs,
          tx.extra_signatories,
        )
        expect Some(pending) = state
        let bound = bind_spend_input_v1(
          pending,
          substrate.subject_event_pre_root_v1(
            thread_name,
            pending.subject,
            header,
            event_membership,
            step_membership,
          ),
        )
        let expected: Data = bound
        and {
          next_hash == step_02_hash,
          next_state == expected,
        }
      }
    }
  }

  else(_) {
    fail
  }
}
