//// Output obligations are derived from each executed operation. An observer
//// validates its own operation and authenticates the other kind's observer by
//// the deployed policy and exact zero withdrawal, never by a supplied subset.

use aiken/builtin
use aiken/collection/list
use cardano/assets.{PolicyId}
use cardano/transaction.{Input, Output, Transaction}
use midgard/common/utils
use midgard/common/value_data
use midgard/event_history/actions

fn operation_outputs(operation: actions.Operation) -> List<Int> {
  when operation is {
    actions.InsertFiller { predecessor_output_index, filler_output_index, .. } ->
      [predecessor_output_index, filler_output_index]
    actions.InsertOrder { predecessor_output_index, order_output_index, .. } ->
      [predecessor_output_index, order_output_index]
    actions.PromoteFiller { order_output_index, refund_output_index, .. } ->
      [order_output_index, refund_output_index]
    actions.ReclaimFiller { predecessor_output_index, refund_output_index, .. } ->
      [predecessor_output_index, refund_output_index]
    actions.RetireOrders {
      predecessor_output_indices,
      funds_output_indices,
      structural_refund_output_indices,
    } ->
      list.concat(
        predecessor_output_indices,
        list.concat(funds_output_indices, structural_refund_output_indices),
      )
  }
}

fn observer_outputs(observer: actions.Observe) -> List<Int> {
  when observer is {
    actions.Initialize { root_output_index, .. } -> [root_output_index]
    actions.Apply { operation, .. } -> operation_outputs(operation)
  }
}

fn no_other_policy_in_inputs_data(
  inputs: List<Input>,
  other_cred_data: Data,
  other_policy_b_data: Data,
) -> Bool {
  when inputs is {
    [] -> True
    [inp, ..rest] -> {
      let Output { address, value, .. } = inp.output
      let pay_cred: Data = address.payment_credential
      if builtin.equals_data(pay_cred, other_cred_data) {
        False
      } else {
        let val_data: Data = value
        let has_other = when builtin.un_map_data(val_data) is {
          [] -> False
          [p0, ..r0] ->
            if builtin.equals_data(builtin.fst_pair(p0), other_policy_b_data) {
              True
            } else {
              when r0 is {
                [] -> False
                [p1, ..r1] ->
                  if builtin.equals_data(
                    builtin.fst_pair(p1),
                    other_policy_b_data,
                  ) {
                    True
                  } else {
                    when r1 is {
                      [] -> False
                      _ ->
                        value_data.has_policy_in_pairs(r1, other_policy_b_data)
                    }
                  }
              }
            }
        }
        if has_other {
          False
        } else {
          no_other_policy_in_inputs_data(
            rest,
            other_cred_data,
            other_policy_b_data,
          )
        }
      }
    }
  }
}

fn lookup_withdrawal_amount_data(
  withdrawals: Pairs<Data, Data>,
  cred_data: Data,
) -> Option<Int> {
  when withdrawals is {
    [] -> None
    [p, ..rest] ->
      if builtin.equals_data(builtin.fst_pair(p), cred_data) {
        Some(builtin.un_i_data(builtin.snd_pair(p)))
      } else {
        lookup_withdrawal_amount_data(rest, cred_data)
      }
  }
}

fn count_outputs(outputs: List<Output>, acc: Int) -> Int {
  when outputs is {
    [] -> acc
    [_, ..rest] -> count_outputs(rest, acc + 1)
  }
}

fn collect_bounded_ints(
  xs: List<Int>,
  output_count: Int,
  acc: List<Int>,
  count: Int,
) -> Option<(List<Int>, Int)> {
  when xs is {
    [] -> Some((acc, count))
    [idx, ..rest] ->
      if idx >= 0 && idx < output_count {
        collect_bounded_ints(rest, output_count, [idx, ..acc], count + 1)
      } else {
        None
      }
  }
}

fn distinct_valid_outputs(indices: List<Int>, output_count: Int) -> Bool {
  when collect_bounded_ints(indices, output_count, [], 0) is {
    None -> False
    Some((checked, count)) ->
      distinct_bounded_outputs(checked, count, output_count)
  }
}

fn resolve_other_outputs_data(
  tx: Transaction,
  own_policy_b_data: Data,
  other_policy_b_data: Data,
) -> List<Int> {
  expect !builtin.equals_data(own_policy_b_data, other_policy_b_data)
  let other_cred_data = value_data.script_credential_data(other_policy_b_data)
  let w_data: Data = tx.withdrawals
  when
    lookup_withdrawal_amount_data(builtin.un_map_data(w_data), other_cred_data)
  is {
    None -> {
      let mint_data: Data = tx.mint
      expect !value_data.has_any_policy_token(mint_data, other_policy_b_data)
      expect
        no_other_policy_in_inputs_data(
          tx.inputs,
          other_cred_data,
          other_policy_b_data,
        )
      []
    }
    Some(amount) -> {
      expect amount == 0
      expect other: actions.Observe = value_data.lookup_withdraw_redeemer_data(
        tx.redeemers,
        other_cred_data,
      )
      observer_outputs(other)
    }
  }
}

/// Both policy invocations run their complete semantic checks. Reading the
/// other's public output claims is safe only because that same invocation must
/// execute and validate the claims, including its delegated retirement witness.
pub fn exclusive(
  tx: Transaction,
  own_policy: PolicyId,
  other_policy: PolicyId,
  own_observer: actions.Observe,
) -> Bool {
  let others = resolve_other_outputs_data(
    tx,
    builtin.b_data(own_policy),
    builtin.b_data(other_policy),
  )
  distinct_valid_outputs(
    list.concat(observer_outputs(own_observer), others),
    count_outputs(tx.outputs, 0),
  )
}

/// Resolves any output indices claimed by `other_policy` (or asserts absence
/// of `other_policy` from `tx.mint` and `tx.inputs`), and returns
/// `(output_count, checked_other_indices, other_count)`.
pub fn resolve_other_claims_for_retire(
  tx: Transaction,
  own_policy_b_data: Data,
  other_policy_b_data: Data,
) -> Option<(Int, List<Int>, Int)> {
  let others = resolve_other_outputs_data(
    tx,
    own_policy_b_data,
    other_policy_b_data,
  )
  let output_count = count_outputs(tx.outputs, 0)
  when collect_bounded_ints(others, output_count, [], 0) is {
    None -> None
    Some((acc, count)) -> Some((output_count, acc, count))
  }
}

/// Checks bitmask uniqueness for pre-bounded output indices.
pub fn distinct_bounded_outputs(
  indices: List<Int>,
  total_count: Int,
  output_count: Int,
) -> Bool {
  let base = if output_count <= 320 {
    utils.zero_mask_40
  } else {
    builtin.replicate_byte(( output_count + 7 ) / 8, 0)
  }
  builtin.count_set_bits(builtin.write_bits(base, indices, True)) == total_count
}
