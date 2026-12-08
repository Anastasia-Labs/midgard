use aiken/builtin
use aiken/crypto.{ScriptHash}
use cardano/address.{Address, Credential}
use cardano/transaction.{Transaction}
use midgard/common/value_data
use midgard/event_history/order_facts.{Deposit, Kind, Withdrawal}
use midgard/event_history/retirement.{Args}

/// Isolated to keep both reference scripts publishable. Uses `Data<Args>` and
/// positional raw-`Data` hub oracle extraction so large batched retirements
/// never decode MPF proofs or unused `HubOracle.Datum` addresses upfront.
validator retirement_observer(
  hub_oracle: ScriptHash,
  kind: Kind,
  retention_address: Address,
  protection_duration: Int,
  _inline_limit: Int,
  _max_payload_bytes: Int,
  _max_payload_nodes: Int,
) {
  withdraw(args_data: Data<Args>, _own_credential: Credential, tx: Transaction) {
    let args_pair = builtin.un_constr_data(args_data)
    expect builtin.fst_pair(args_pair) == 0
    let args_fields = builtin.snd_pair(args_pair)
    let hub_reference_index = builtin.un_i_data(builtin.head_list(args_fields))
    let action_data = builtin.head_list(builtin.tail_list(args_fields))

    let hf = value_data.hub_oracle_fields(
      tx.reference_inputs,
      hub_oracle,
      hub_reference_index,
    )
    // HubOracle.Datum indices:
    //  4: state_queue, 7: deposit, 8: withdrawal, 10: settlement,
    // 18: deposit_addr, 19: withdrawal_addr, 22: reserve_addr, 23: reserve_observer
    let hf4 = value_data.drop_4x(hf, 4)
    let state_queue_b_data = builtin.head_list(hf4)
    let hf7 = builtin.tail_list(builtin.tail_list(builtin.tail_list(hf4)))
    let deposit_b_data = builtin.head_list(hf7)
    let hf8 = builtin.tail_list(hf7)
    let withdrawal_b_data = builtin.head_list(hf8)
    let settlement_b_data = builtin.head_list(
      builtin.tail_list(builtin.tail_list(hf8)),
    )
    let hf18 = value_data.drop_8x(hf8, 10)
    let deposit_addr_data = builtin.head_list(hf18)
    let hf19 = builtin.tail_list(hf18)
    let withdrawal_addr_data = builtin.head_list(hf19)
    let hf22 = builtin.tail_list(builtin.tail_list(builtin.tail_list(hf19)))
    let reserve_addr_data = builtin.head_list(hf22)
    let reserve_observer_b_data = builtin.head_list(builtin.tail_list(hf22))

    let (policy_b_data, list_addr_data) = when kind is {
      Deposit -> (deposit_b_data, deposit_addr_data)
      Withdrawal -> (withdrawal_b_data, withdrawal_addr_data)
    }
    expect
      value_data.has_zero_withdrawal(
        tx.withdrawals,
        value_data.script_credential_data(policy_b_data),
      )
    let retention_addr_data: Data = retention_address
    retirement.retire_data(
      tx,
      kind,
      policy_b_data,
      list_addr_data,
      retention_addr_data,
      protection_duration,
      state_queue_b_data,
      settlement_b_data,
      reserve_addr_data,
      reserve_observer_b_data,
      hub_reference_index,
      action_data,
    )
  }

  else(_) {
    fail
  }
}
