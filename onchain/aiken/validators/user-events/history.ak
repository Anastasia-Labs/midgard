use aiken/builtin
use aiken/crypto.{ScriptHash}
use cardano/address.{Address, Credential, Script}
use cardano/assets.{PolicyId}
use cardano/certificate.{Certificate, RegisterCredential}
use cardano/transaction.{Input, OutputReference, Transaction}
use midgard/common/value_data
use midgard/event_history/actions.{Apply, Observe}
use midgard/event_history/admission
use midgard/event_history/node_role
use midgard/event_history/order_facts.{Deposit, Kind, Withdrawal}
use midgard/event_history/ordering
use midgard/event_history/output_claims
use midgard/event_history/retirement

/// One multi-purpose script per kind. Spending and minting invoke exactly its
/// own zero-withdrawal observer. Each observer operation validates the complete
/// consumed list-input set and exact policy mint, so no per-event staking
/// registration or reusable per-input approval is needed.
validator history(
  hub_oracle: ScriptHash,
  kind: Kind,
  retention_address: Address,
  retirement_observer: ScriptHash,
  one_shot: OutputReference,
  protection_duration: Int,
  inline_limit: Int,
  max_payload_bytes: Int,
  max_payload_nodes: Int,
) {
  spend(
    _datum: Option<Data>,
    input_index: Int,
    own_ref: OutputReference,
    tx: Transaction,
  ) {
    let Input { output_reference, output } = value_data.at_8x(
      tx.inputs,
      input_index,
    )
    let out_ref_data: Data = output_reference
    let own_ref_data: Data = own_ref
    expect builtin.equals_data(out_ref_data, own_ref_data)
    let pay_cred_data: Data = output.address.payment_credential
    // Every `history.withdraw` operation accounts for all spent inputs matching
    // `payment_credential == Script(own_policy)` and enforces enterprise address,
    // so delegating directly via raw-`Data` zero withdrawal cuts spend ExUnits
    // ~4x on large batches while keeping staked-address bypasses impossible.
    value_data.has_zero_withdrawal(tx.withdrawals, pay_cred_data)
  }

  mint(_redeemer: Data, own_policy: PolicyId, tx: Transaction) {
    value_data.has_zero_withdrawal(
      tx.withdrawals,
      value_data.script_credential_data(builtin.b_data(own_policy)),
    )
  }

  withdraw(
    redeemer_data: Data<Observe>,
    own_credential: Credential,
    tx: Transaction,
  ) {
    expect Script(own_policy) = own_credential
    let own_policy_b_data = builtin.b_data(own_policy)
    let own_addr_data = value_data.enterprise_script_address_data(
      own_policy_b_data,
    )
    let red_pair = builtin.un_constr_data(redeemer_data)
    if builtin.fst_pair(red_pair) == 0 {
      // `Initialize { nonce_input_index, root_output_index }`
      let rf = builtin.snd_pair(red_pair)
      admission.initialize(
        tx,
        admission.Parameters {
          policy: own_policy,
          address: address.from_script(own_policy),
          retention_address,
          kind,
          protection_duration,
          inline_limit,
          max_payload_bytes,
          max_payload_nodes,
        },
        one_shot,
        builtin.un_i_data(builtin.head_list(rf)),
        builtin.un_i_data(builtin.head_list(builtin.tail_list(rf))),
      )
    } else {
      // `Apply { hub_reference_index, operation }`
      expect builtin.fst_pair(red_pair) == 1
      let af = builtin.snd_pair(red_pair)
      let hub_ref_data = builtin.head_list(af)
      let hub_reference_index = builtin.un_i_data(hub_ref_data)
      let op_data = builtin.head_list(builtin.tail_list(af))

      let hf = value_data.hub_oracle_fields(
        tx.reference_inputs,
        hub_oracle,
        hub_reference_index,
      )
      // HubOracle.Datum indices: 7: deposit, 8: withdrawal, 18: deposit_addr, 19: withdrawal_addr
      let hf7 = value_data.drop_4x(hf, 7)
      let dep_policy_b_data = builtin.head_list(hf7)
      let hf8 = builtin.tail_list(hf7)
      let wd_policy_b_data = builtin.head_list(hf8)
      let hf18 = value_data.drop_8x(hf8, 10)
      let dep_addr_data = builtin.head_list(hf18)
      let wd_addr_data = builtin.head_list(builtin.tail_list(hf18))
      let (policy_b_data, list_addr_data, other_policy_b_data) = when kind is {
        Deposit -> (dep_policy_b_data, dep_addr_data, wd_policy_b_data)
        Withdrawal -> (wd_policy_b_data, wd_addr_data, dep_policy_b_data)
      }
      expect builtin.equals_data(policy_b_data, own_policy_b_data)
      expect builtin.equals_data(list_addr_data, own_addr_data)

      let op_pair = builtin.un_constr_data(op_data)
      if builtin.fst_pair(op_pair) == 4 {
        // Hot path: `RetireOrders { predecessor_output_indices, funds_output_indices, structural_refund_output_indices }`
        let of = builtin.snd_pair(op_pair)
        let pred_outs_data = builtin.un_list_data(builtin.head_list(of))
        let of1 = builtin.tail_list(of)
        let funds_outs_data = builtin.un_list_data(builtin.head_list(of1))
        let struct_outs_data = builtin.un_list_data(
          builtin.head_list(builtin.tail_list(of1)),
        )
        let retire_cred_data = value_data.script_credential_data(
          builtin.b_data(retirement_observer),
        )
        expect value_data.has_zero_withdrawal(tx.withdrawals, retire_cred_data)
        let delegated_data = value_data.lookup_withdraw_redeemer_data(
          tx.redeemers,
          retire_cred_data,
        )
        when
          output_claims.resolve_other_claims_for_retire(
            tx,
            own_policy_b_data,
            other_policy_b_data,
          )
        is {
          None -> False
          Some((output_count, other_indices, other_count)) ->
            when
              retirement.claimed_outputs_match_and_collect_raw(
                delegated_data,
                hub_ref_data,
                pred_outs_data,
                funds_outs_data,
                struct_outs_data,
                output_count,
                other_indices,
                other_count,
              )
            is {
              None -> False
              Some((all_indices, total_count)) ->
                output_claims.distinct_bounded_outputs(
                  all_indices,
                  total_count,
                  output_count,
                )
            }
        }
      } else {
        expect redeemer: Observe = redeemer_data
        expect Apply { operation, .. } = redeemer
        let other_policy = builtin.un_b_data(other_policy_b_data)
        expect output_claims.exclusive(tx, own_policy, other_policy, redeemer)
        let params = admission.Parameters {
          policy: own_policy,
          address: address.from_script(own_policy),
          retention_address,
          kind,
          protection_duration,
          inline_limit,
          max_payload_bytes,
          max_payload_nodes,
        }
        when operation is {
          actions.InsertFiller {
            predecessor_input_index,
            predecessor_output_index,
            filler_output_index,
          } ->
            admission.insert_filler(
              tx,
              params,
              predecessor_input_index,
              predecessor_output_index,
              filler_output_index,
            )
          actions.InsertOrder {
            predecessor_input_index,
            predecessor_output_index,
            order_output_index,
            nonce_input_index,
            external_reference_index,
          } ->
            admission.insert_order(
              tx,
              params,
              predecessor_input_index,
              predecessor_output_index,
              order_output_index,
              nonce_input_index,
              external_reference_index,
            )
          actions.PromoteFiller {
            filler_input_index,
            order_output_index,
            refund_output_index,
            nonce_input_index,
            external_reference_index,
          } ->
            admission.promote_filler(
              tx,
              params,
              filler_input_index,
              order_output_index,
              refund_output_index,
              nonce_input_index,
              external_reference_index,
            )
          actions.ReclaimFiller {
            predecessor_input_index,
            filler_input_index,
            predecessor_output_index,
            refund_output_index,
          } ->
            admission.reclaim_filler(
              tx,
              params,
              predecessor_input_index,
              filler_input_index,
              predecessor_output_index,
              refund_output_index,
            )
          actions.RetireOrders { .. } -> fail
        }
      }
    }
  }

  publish(_redeemer: Data, certificate: Certificate, _tx: Transaction) {
    // Registration enables this script's observer purpose. Deregistration is
    // deliberately unavailable while the deployment's history remains live.
    expect RegisterCredential { .. } = certificate
    True
  }

  else(_) {
    fail
  }
}

// Every list token, and so every Order node, exists only through a run of this
// kind's observer: minting and spending both require its zero withdrawal, and
// each observer operation that writes Order content calls `order_facts.admit`.

const test_policy = #"11111111111111111111111111111111111111111111111111111111"

fn test_mint(tx: Transaction) -> Bool {
  let redeemer: Data = Void
  history.mint(
    #"22222222222222222222222222222222222222222222222222222222",
    Deposit,
    address.from_script(
      #"33333333333333333333333333333333333333333333333333333333",
    ),
    #"44444444444444444444444444444444444444444444444444444444",
    OutputReference {
      transaction_id: #"5555555555555555555555555555555555555555555555555555555555555555",
      output_index: 0,
    },
    200,
    1000,
    15000,
    1024,
    redeemer,
    test_policy,
    tx,
  )
}

fn minting(withdrawals: Pairs<Credential, Int>) -> Transaction {
  Transaction {
    ..transaction.placeholder,
    mint: assets.from_asset(test_policy, #"abcd", 1),
    withdrawals,
  }
}

test minting_a_list_token_defers_to_the_own_observer() {
  test_mint(minting([Pair(Script(test_policy), 0)]))
}

test minting_a_list_token_without_the_own_observer_is_refused() fail {
  test_mint(minting([]))
}

test minting_a_list_token_under_another_observer_is_refused() fail {
  test_mint(
    minting(
      [
        Pair(
          Script(#"66666666666666666666666666666666666666666666666666666666"),
          0,
        ),
      ],
    ),
  )
}

fn test_spend(withdrawals: Pairs<Credential, Int>) -> Bool {
  let content: Data = node_role.RootContent
  let link: Data = ordering.Link {
    position: ordering.Root,
    next: None,
    protected_until: 0,
    payload: content,
  }
  let own_ref = OutputReference {
    transaction_id: #"7777777777777777777777777777777777777777777777777777777777777777",
    output_index: 0,
  }
  let input = transaction.Input {
    output_reference: own_ref,
    output: transaction.Output {
      address: address.from_script(test_policy),
      value: assets.from_lovelace(3_000_000)
        |> assets.add(test_policy, #"", 1),
      datum: transaction.InlineDatum(link),
      reference_script: None,
    },
  }
  history.spend(
    #"22222222222222222222222222222222222222222222222222222222",
    Deposit,
    address.from_script(
      #"33333333333333333333333333333333333333333333333333333333",
    ),
    #"44444444444444444444444444444444444444444444444444444444",
    OutputReference {
      transaction_id: #"5555555555555555555555555555555555555555555555555555555555555555",
      output_index: 0,
    },
    200,
    1000,
    15000,
    1024,
    None,
    0,
    own_ref,
    Transaction { ..transaction.placeholder, inputs: [input], withdrawals },
  )
}

test spending_a_list_node_defers_to_the_own_observer() {
  test_spend([Pair(Script(test_policy), 0)])
}

test spending_a_list_node_without_the_own_observer_is_refused() fail {
  test_spend([])
}
