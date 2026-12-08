//// Batched event-history retirement. Authority parameters come from the
//// deployment's authenticated hub oracle. Supports:
//// - `AbsorbDeposits`: retires 1..N confirmed deposits and sums their
////   `original_assets` into one consolidated reserve output.
//// - `SettleWithdrawals`: retires 1..N finalized withdrawals (mixed valid
////   `DirectPayout` and invalid `RefundInvalid`), paying valid withdrawals
////   directly to `(l1_address, l1_datum, l2_value)` and binding the exact total
////   reserve deficit to `reserve_observer` (`DirectWithdrawal`).
////
//// Hot-path ExUnit design:
//// - `retire_data` operates directly on raw `Data` (`Data<Args>`), keeping
////   narrow-tuple loops while inlining all common-case fast paths (`Inline`
////   payloads, zero `structural_lovelace`, same-block settlement root cache
////   hits, pure-ADA token merges, and consecutive `+1` output cursors) so hot
////   iterations avoid cross-function CEK call overhead.
//// - Relies on immutable admission invariants (`order_facts.admit`):
////   `out_ref_to_nonce(event_id) == key`, payload size bounds, and
////   `payload_id == event_id` were enforced once when the Order NFT was minted.
//// - Verifies proofs via flattened `mpf_fast.has_data_checked_root`.

use aiken/builtin
use aiken/crypto.{ScriptHash}
use aiken/merkle_patricia_forestry as mpf
use cardano/address.{Address}
use cardano/assets.{AssetName, PolicyId}
use cardano/transaction.{InlineDatum, Input, Output, Transaction}
use env
use midgard/common/mpf_fast
use midgard/common/value_data
use midgard/event_history/admission.{Parameters}
use midgard/event_history/mutation.{RemovalSegment, RemovedNodeData}
use midgard/event_history/order_facts.{Deposit, Kind, Withdrawal}
use midgard/ledger_state

pub type Authority {
  state_queue_policy: PolicyId,
  settlement_policy: PolicyId,
  reserve_address: Address,
  reserve_observer: ScriptHash,
}

/// Root/domain and leaf bytes are derived from authenticated inputs. Only the
/// root count opening and trie path travel in the redeemer.
pub type Membership {
  phas_root: ByteArray,
  count: Int,
  proof: mpf.Proof,
}

pub type DepositRetirementItem {
  settlement_reference_index: Int,
  external_reference_index: Option<Int>,
  structural_refund_output_index: Option<Int>,
  membership: Membership,
}

pub type WithdrawalPurpose {
  DirectPayout
  RefundInvalid { validity: ledger_state.WithdrawalValidity }
}

pub type WithdrawalRetirementItem {
  funds_output_index: Int,
  settlement_reference_index: Int,
  external_reference_index: Option<Int>,
  membership: Membership,
  purpose: WithdrawalPurpose,
}

pub type BatchAction {
  AbsorbDeposits {
    confirmed_reference_index: Int,
    segments: List<RemovalSegment>,
    items: List<DepositRetirementItem>,
    consolidated_reserve_output_index: Int,
  }
  SettleWithdrawals {
    confirmed_reference_index: Int,
    segments: List<RemovalSegment>,
    items: List<WithdrawalRetirementItem>,
  }
}

pub type Args {
  hub_reference_index: Int,
  action: BatchAction,
}

const counted_root_tag: ByteArray = #"4d696467617264526f6f74436f756e745631"

/// `counted_root_tag <> cbor.serialise(WithdrawalsRootDomain)` (constructor 0).
const withdrawals_domain_prefix: ByteArray =
  builtin.append_bytearray(
    counted_root_tag,
    builtin.serialise_data(builtin.constr_data(0, [])),
  )

/// `counted_root_tag <> cbor.serialise(DepositsRootDomain)` (constructor 3).
const deposits_domain_prefix: ByteArray =
  builtin.append_bytearray(
    counted_root_tag,
    builtin.serialise_data(builtin.constr_data(3, [])),
  )

/// Initial uncached settlement ref-index sentinel paired with `cached_phas_root = #""`.
/// Even if an untrusted item passes `settlement_reference_index = -1`, `mpf_fast`
/// always returns a 32-byte `blake2b_256` digest, which can never equal 0-byte `#""`.
const uncached_idx_data: Data = builtin.i_data(-1)

fn match_and_collect_preds_raw(
  segments: List<Data>,
  expected: List<Data>,
  output_count: Int,
  acc: List<Int>,
  count: Int,
) -> Option<(List<Int>, Int)> {
  when segments is {
    [] ->
      if expected == [] {
        Some((acc, count))
      } else {
        None
      }
    [seg, ..rest_seg] ->
      when expected is {
        [] -> None
        [exp_pred, ..rest_exp] -> {
          let seg_pair = builtin.un_constr_data(seg)
          expect builtin.fst_pair(seg_pair) == 0
          let fields = builtin.snd_pair(seg_pair)
          // `RemovalSegment` field 1 is `predecessor_output_index`.
          if builtin.equals_data(
            builtin.head_list(builtin.tail_list(fields)),
            exp_pred,
          ) {
            let idx = builtin.un_i_data(exp_pred)
            if idx >= 0 && idx < output_count {
              match_and_collect_preds_raw(
                rest_seg,
                rest_exp,
                output_count,
                [idx, ..acc],
                count + 1,
              )
            } else {
              None
            }
          } else {
            None
          }
        }
      }
  }
}

fn match_and_collect_dep_refunds_raw(
  items: List<Data>,
  expected: List<Data>,
  output_count: Int,
  acc: List<Int>,
  count: Int,
) -> Option<(List<Int>, Int)> {
  when items is {
    [] ->
      if expected == [] {
        Some((acc, count))
      } else {
        None
      }
    [item, ..rest_items] -> {
      let fields = builtin.snd_pair(builtin.un_constr_data(item))
      // `DepositRetirementItem` field 2 is `structural_refund_output_index: Option<Int>`.
      let opt_data = builtin.head_list(
        builtin.tail_list(builtin.tail_list(fields)),
      )
      if builtin.equals_data(opt_data, value_data.none_ref_data) {
        match_and_collect_dep_refunds_raw(
          rest_items,
          expected,
          output_count,
          acc,
          count,
        )
      } else {
        let opt_pair = builtin.un_constr_data(opt_data)
        expect builtin.fst_pair(opt_pair) == 0
        when expected is {
          [] -> None
          [exp_ref, ..rest_exp] ->
            if builtin.equals_data(
              builtin.head_list(builtin.snd_pair(opt_pair)),
              exp_ref,
            ) {
              let idx = builtin.un_i_data(exp_ref)
              if idx >= 0 && idx < output_count {
                match_and_collect_dep_refunds_raw(
                  rest_items,
                  rest_exp,
                  output_count,
                  [idx, ..acc],
                  count + 1,
                )
              } else {
                None
              }
            } else {
              None
            }
        }
      }
    }
  }
}

fn match_and_collect_wd_funds_raw(
  items: List<Data>,
  expected: List<Data>,
  output_count: Int,
  acc: List<Int>,
  count: Int,
) -> Option<(List<Int>, Int)> {
  when items is {
    [] ->
      if expected == [] {
        Some((acc, count))
      } else {
        None
      }
    [item, ..rest_items] ->
      when expected is {
        [] -> None
        [exp_funds, ..rest_exp] ->
          // `WithdrawalRetirementItem` field 0 is `funds_output_index`.
          if builtin.equals_data(
            builtin.head_list(builtin.snd_pair(builtin.un_constr_data(item))),
            exp_funds,
          ) {
            let idx = builtin.un_i_data(exp_funds)
            if idx >= 0 && idx < output_count {
              match_and_collect_wd_funds_raw(
                rest_items,
                rest_exp,
                output_count,
                [idx, ..acc],
                count + 1,
              )
            } else {
              None
            }
          } else {
            None
          }
      }
  }
}

/// Single-pass verification & collection for `history.withdraw` `RetireOrders`:
/// simultaneously checks `hub_reference_index`, verifies that every claimed
/// output index matches `delegated_data` (`retirement.Args`), bounds-checks all
/// indices against `[0, output_count)`, and prepends them onto `(acc, count)`.
pub fn claimed_outputs_match_and_collect_raw(
  delegated_data: Data,
  expected_hub_ref_data: Data,
  pred_outs_data: List<Data>,
  funds_outs_data: List<Data>,
  struct_outs_data: List<Data>,
  output_count: Int,
  acc: List<Int>,
  count: Int,
) -> Option<(List<Int>, Int)> {
  let args_pair = builtin.un_constr_data(delegated_data)
  expect builtin.fst_pair(args_pair) == 0
  let args_fields = builtin.snd_pair(args_pair)
  expect
    builtin.equals_data(builtin.head_list(args_fields), expected_hub_ref_data)
  let action_pair = builtin.un_constr_data(
    builtin.head_list(builtin.tail_list(args_fields)),
  )
  let action_tag = builtin.fst_pair(action_pair)
  let action_fields = builtin.snd_pair(action_pair)
  let after_confirmed = builtin.tail_list(action_fields)
  let segments = builtin.un_list_data(builtin.head_list(after_confirmed))
  let after_segments = builtin.tail_list(after_confirmed)
  let items = builtin.un_list_data(builtin.head_list(after_segments))
  when
    match_and_collect_preds_raw(
      segments,
      pred_outs_data,
      output_count,
      acc,
      count,
    )
  is {
    None -> None
    Some((acc1, c1)) ->
      if action_tag == 0 {
        let reserve_out_data = builtin.head_list(
          builtin.tail_list(after_segments),
        )
        when funds_outs_data is {
          [only] ->
            if builtin.equals_data(only, reserve_out_data) {
              let r_idx = builtin.un_i_data(only)
              if r_idx >= 0 && r_idx < output_count {
                match_and_collect_dep_refunds_raw(
                  items,
                  struct_outs_data,
                  output_count,
                  [r_idx, ..acc1],
                  c1 + 1,
                )
              } else {
                None
              }
            } else {
              None
            }
          _ -> None
        }
      } else {
        expect action_tag == 1
        if struct_outs_data == [] {
          match_and_collect_wd_funds_raw(
            items,
            funds_outs_data,
            output_count,
            acc1,
            c1,
          )
        } else {
          None
        }
      }
  }
}

/// Compatibility helper used by unit tests to check delegation matching
/// independent of output count.
pub fn claimed_outputs_match_data(
  delegated_data: Data,
  expected_hub_reference_index: Int,
  predecessor_output_indices: List<Int>,
  funds_output_indices: List<Int>,
  structural_refund_output_indices: List<Int>,
) -> Bool {
  let pred_d: Data = predecessor_output_indices
  let funds_d: Data = funds_output_indices
  let struct_d: Data = structural_refund_output_indices
  when
    claimed_outputs_match_and_collect_raw(
      delegated_data,
      builtin.i_data(expected_hub_reference_index),
      builtin.un_list_data(pred_d),
      builtin.un_list_data(funds_d),
      builtin.un_list_data(struct_d),
      1_000_000,
      [],
      0,
    )
  is {
    Some(_) -> True
    None -> False
  }
}

fn any_input_outref_equals(inputs: List<Input>, target_outref: Data) -> Bool {
  when inputs is {
    [] -> False
    [inp, ..rest] -> {
      let ref_data: Data = inp.output_reference
      if builtin.equals_data(ref_data, target_outref) {
        True
      } else {
        any_input_outref_equals(rest, target_outref)
      }
    }
  }
}

/// Cold path for `External { storage_datum_hash }` payloads; inline payloads
/// are handled directly in the retirement fold without a function call.
fn open_external_payload_data(
  expected_hash: ByteArray,
  ext_opt_data: Data,
  tx: Transaction,
  retention_addr_data: Data,
  node_key_b_data: Data,
) -> Data {
  let ext_pair = builtin.un_constr_data(ext_opt_data)
  expect builtin.fst_pair(ext_pair) == 0
  let ref_idx = builtin.un_i_data(builtin.head_list(builtin.snd_pair(ext_pair)))
  let Input { output_reference, output } = value_data.at_8x(
    tx.reference_inputs,
    ref_idx,
  )
  let ref_outref_data: Data = output_reference
  expect !any_input_outref_equals(tx.inputs, ref_outref_data)
  let Output { address, datum, reference_script, .. } = output
  let ref_addr_data: Data = address
  expect builtin.equals_data(ref_addr_data, retention_addr_data)
  let ref_script_data: Data = reference_script
  expect builtin.equals_data(ref_script_data, value_data.none_ref_data)
  expect InlineDatum(raw_event_data) = datum
  let ev_pair = builtin.un_constr_data(raw_event_data)
  expect builtin.fst_pair(ev_pair) == 0
  let ev_fields = builtin.snd_pair(ev_pair)
  expect builtin.equals_data(builtin.head_list(ev_fields), node_key_b_data)
  expect
    builtin.equals_bytearray(
      builtin.blake2b_256(builtin.serialise_data(raw_event_data)),
      expected_hash,
    )
  builtin.head_list(builtin.tail_list(ev_fields))
}

/// Cold path called only on settlement root cache miss (once per distinct L2
/// block in a batch) to authenticate the settlement UTxO and verify
/// `counted_root_is_consistent`.
fn verify_counted_root_miss(
  reference_inputs: List<Input>,
  settlement_policy_b_data: Data,
  root_field_index: Int,
  domain_prefix: ByteArray,
  settlement_ref_idx_data: Data,
  phas_root_data: Data,
  count_data: Data,
) -> ByteArray {
  let root = value_data.settlement_root_at(
    reference_inputs,
    settlement_policy_b_data,
    builtin.un_i_data(settlement_ref_idx_data),
    root_field_index,
  )
  let phas_root = builtin.un_b_data(phas_root_data)
  expect builtin.length_of_bytearray(phas_root) == 32
  expect builtin.un_i_data(count_data) > 0
  expect !builtin.equals_bytearray(phas_root, env.empty_merkle_tree_root)
  expect !builtin.equals_bytearray(root, env.empty_merkle_tree_root)
  let expected_root = builtin.blake2b_256(
    builtin.append_bytearray(
      domain_prefix,
      builtin.append_bytearray(phas_root, builtin.serialise_data(count_data)),
    ),
  )
  expect builtin.equals_bytearray(root, expected_root)
  phas_root
}

/// Cold path called only when `structural_lovelace > 0`.
fn check_structural_refund_nonzero_data(
  outputs: List<Output>,
  structural_lovelace: Int,
  structural_refund_key_b_data: Data,
  opt_idx_data: Data,
) -> Bool {
  let opt_pair = builtin.un_constr_data(opt_idx_data)
  expect builtin.fst_pair(opt_pair) == 0
  let idx = builtin.un_i_data(builtin.head_list(builtin.snd_pair(opt_pair)))
  let Output { address, value, datum, reference_script } = value_data.at_8x(
    outputs,
    idx,
  )
  let expected_addr = builtin.constr_data(
    0,
    [
      builtin.constr_data(0, [structural_refund_key_b_data]),
      value_data.none_ref_data,
    ],
  )
  let out_addr_data: Data = address
  expect builtin.equals_data(out_addr_data, expected_addr)
  let out_val_data: Data = value
  let (ada, toks) = value_data.split_ada_and_tokens(out_val_data)
  let out_datum_data: Data = datum
  let out_ref_data: Data = reference_script
  and {
    toks == [],
    ada >= structural_lovelace,
    builtin.equals_data(out_datum_data, value_data.no_datum_data),
    builtin.equals_data(out_ref_data, value_data.none_ref_data),
  }
}

/// Cold path for multi-asset deposits (non-ADA tokens present alongside the
/// order NFT); ADA-only deposits stay inline inside `fold_deposit_items_data`.
fn strip_multi_asset_deposit_data(
  outputs: List<Output>,
  val_data: Data,
  policy_b_data: Data,
  key_b_data: Data,
  structural_lovelace: Int,
  structural_refund_key_b_data: Data,
  refund_opt_data: Data,
  acc_tokens: Pairs<Data, Data>,
) -> (Int, Pairs<Data, Data>) {
  let (net_ada, net_toks) = value_data.strip_order_nft_and_ada(
    val_data,
    policy_b_data,
    key_b_data,
    structural_lovelace,
  )
  expect
    if structural_lovelace == 0 {
      builtin.equals_data(refund_opt_data, value_data.none_ref_data)
    } else {
      check_structural_refund_nonzero_data(
        outputs,
        structural_lovelace,
        structural_refund_key_b_data,
        refund_opt_data,
      )
    }
  (net_ada, value_data.merge_token_maps_opt(acc_tokens, net_toks))
}

fn fold_deposit_items_data(
  tx: Transaction,
  policy_b_data: Data,
  retention_addr_data: Data,
  settlement_policy_b_data: Data,
  confirmed_end_time: Int,
  removed_nodes: List<RemovedNodeData>,
  items_data: List<Data>,
  cached_idx_data: Data,
  cached_phas_root: ByteArray,
  acc_ada: Int,
  acc_tokens: Pairs<Data, Data>,
) -> (Int, Pairs<Data, Data>) {
  when removed_nodes is {
    [] -> {
      expect items_data == []
      (acc_ada, acc_tokens)
    }
    [removed, ..rest_nodes] -> {
      expect [item_data, ..rest_items] = items_data
      // `node_role.Order { facts }` = `Constr(2, [facts_data])`.
      let role_pair = builtin.un_constr_data(removed.payload_data)
      expect builtin.fst_pair(role_pair) == 2
      // `Facts`: single-constructor record minted exclusively by `order_facts.admit`.
      let ff1 = builtin.tail_list(
        builtin.snd_pair(
          builtin.un_constr_data(builtin.head_list(builtin.snd_pair(role_pair))),
        ),
      )
      let inclusion_time = builtin.un_i_data(builtin.head_list(ff1))
      expect inclusion_time > 0 && inclusion_time <= confirmed_end_time
      let ff2 = builtin.tail_list(ff1)
      let location_data = builtin.head_list(ff2)
      let ff3 = builtin.tail_list(ff2)
      let structural_lovelace = builtin.un_i_data(builtin.head_list(ff3))

      // `DepositRetirementItem`: `[settlement_ref_idx, external_ref_idx, structural_refund_out_idx, membership]`
      let item_pair = builtin.un_constr_data(item_data)
      expect builtin.fst_pair(item_pair) == 0
      let itf = builtin.snd_pair(item_pair)
      let settlement_ref_idx_data = builtin.head_list(itf)
      let itf1 = builtin.tail_list(itf)
      let ext_opt_data = builtin.head_list(itf1)
      let itf2 = builtin.tail_list(itf1)
      let refund_opt_data = builtin.head_list(itf2)
      let membership_data = builtin.head_list(builtin.tail_list(itf2))

      // Inlined `Inline` fast path (avoids 5-arg call per deposit).
      let loc_pair = builtin.un_constr_data(location_data)
      let payload_data = if builtin.fst_pair(loc_pair) == 0 {
        expect builtin.equals_data(ext_opt_data, value_data.none_ref_data)
        builtin.head_list(builtin.snd_pair(loc_pair))
      } else {
        expect builtin.fst_pair(loc_pair) == 1
        open_external_payload_data(
          builtin.un_b_data(builtin.head_list(builtin.snd_pair(loc_pair))),
          ext_opt_data,
          tx,
          retention_addr_data,
          removed.key_b_data,
        )
      }
      // `DepositPayload { event }` = `Constr(0, [DepositEvent { id, info }])`.
      let pay_pair = builtin.un_constr_data(payload_data)
      expect builtin.fst_pair(pay_pair) == 0
      let evf = builtin.snd_pair(
        builtin.un_constr_data(builtin.head_list(builtin.snd_pair(pay_pair))),
      )
      let id_data = builtin.head_list(evf)
      let info_data = builtin.head_list(builtin.tail_list(evf))

      // Inlined cache-hit fast path: after the first authenticated block lookup,
      // `cached_phas_root` is the unique `blake2b_256` opening of
      // `reference_inputs[cached_idx]` (and initial `#""` can never match a 32B hash).
      let m_pair = builtin.un_constr_data(membership_data)
      expect builtin.fst_pair(m_pair) == 0
      let mf = builtin.snd_pair(m_pair)
      let mf1 = builtin.tail_list(mf)
      let proof_steps = builtin.un_list_data(
        builtin.head_list(builtin.tail_list(mf1)),
      )
      let phas_root = if builtin.equals_data(
        settlement_ref_idx_data,
        cached_idx_data,
      ) {
        cached_phas_root
      } else {
        verify_counted_root_miss(
          tx.reference_inputs,
          settlement_policy_b_data,
          0,
          deposits_domain_prefix,
          settlement_ref_idx_data,
          builtin.head_list(mf),
          builtin.head_list(mf1),
        )
      }
      expect
        mpf_fast.has_data_checked_root(
          phas_root,
          builtin.serialise_data(id_data),
          builtin.serialise_data(info_data),
          proof_steps,
        )

      // Inlined ADA-only deposit fast path; multi-asset deposits delegate to
      // `strip_multi_asset_deposit_data`.
      when builtin.un_map_data(removed.val_data) is {
        [p_ada, p_nft] ->
          if builtin.equals_data(
            builtin.fst_pair(p_ada),
            value_data.ada_policy_data,
          ) && builtin.equals_data(builtin.fst_pair(p_nft), policy_b_data) {
            expect
              builtin.equals_data(
                builtin.snd_pair(p_nft),
                builtin.map_data(
                  [Pair(removed.key_b_data, value_data.one_int_data)],
                ),
              )
            let ada = builtin.un_i_data(
              builtin.snd_pair(
                builtin.head_list(builtin.un_map_data(builtin.snd_pair(p_ada))),
              ),
            )
            let net_ada = if structural_lovelace == 0 {
              expect
                builtin.equals_data(refund_opt_data, value_data.none_ref_data)
              ada
            } else {
              expect structural_lovelace > 0 && structural_lovelace <= ada
              expect
                check_structural_refund_nonzero_data(
                  tx.outputs,
                  structural_lovelace,
                  builtin.head_list(builtin.tail_list(ff3)),
                  refund_opt_data,
                )
              ada - structural_lovelace
            }
            fold_deposit_items_data(
              tx,
              policy_b_data,
              retention_addr_data,
              settlement_policy_b_data,
              confirmed_end_time,
              rest_nodes,
              rest_items,
              settlement_ref_idx_data,
              phas_root,
              acc_ada + net_ada,
              acc_tokens,
            )
          } else {
            let (net_ada, next_tokens) = strip_multi_asset_deposit_data(
              tx.outputs,
              removed.val_data,
              policy_b_data,
              removed.key_b_data,
              structural_lovelace,
              builtin.head_list(builtin.tail_list(ff3)),
              refund_opt_data,
              acc_tokens,
            )
            fold_deposit_items_data(
              tx,
              policy_b_data,
              retention_addr_data,
              settlement_policy_b_data,
              confirmed_end_time,
              rest_nodes,
              rest_items,
              settlement_ref_idx_data,
              phas_root,
              acc_ada + net_ada,
              next_tokens,
            )
          }
        _ -> {
          let (net_ada, next_tokens) = strip_multi_asset_deposit_data(
            tx.outputs,
            removed.val_data,
            policy_b_data,
            removed.key_b_data,
            structural_lovelace,
            builtin.head_list(builtin.tail_list(ff3)),
            refund_opt_data,
            acc_tokens,
          )
          fold_deposit_items_data(
            tx,
            policy_b_data,
            retention_addr_data,
            settlement_policy_b_data,
            confirmed_end_time,
            rest_nodes,
            rest_items,
            settlement_ref_idx_data,
            phas_root,
            acc_ada + net_ada,
            next_tokens,
          )
        }
      }
    }
  }
}

fn fold_withdrawal_items_data(
  tx: Transaction,
  policy_b_data: Data,
  retention_addr_data: Data,
  settlement_policy_b_data: Data,
  confirmed_end_time: Int,
  out_cur_idx: Int,
  out_cur_tail: List<Output>,
  removed_nodes: List<RemovedNodeData>,
  items_data: List<Data>,
  cached_idx_data: Data,
  cached_phas_root: ByteArray,
  acc_ada: Int,
  acc_tokens: Pairs<Data, Data>,
) -> (Int, Pairs<Data, Data>) {
  when removed_nodes is {
    [] -> {
      expect items_data == []
      (acc_ada, acc_tokens)
    }
    [removed, ..rest_nodes] -> {
      expect [item_data, ..rest_items] = items_data
      // `node_role.Order { facts }` = `Constr(2, [facts_data])`.
      let role_pair = builtin.un_constr_data(removed.payload_data)
      expect builtin.fst_pair(role_pair) == 2
      // `Facts`: single-constructor record minted exclusively by `order_facts.admit`.
      let ff1 = builtin.tail_list(
        builtin.snd_pair(
          builtin.un_constr_data(builtin.head_list(builtin.snd_pair(role_pair))),
        ),
      )
      let inclusion_time = builtin.un_i_data(builtin.head_list(ff1))
      expect inclusion_time > 0 && inclusion_time <= confirmed_end_time
      let location_data = builtin.head_list(builtin.tail_list(ff1))

      // `WithdrawalRetirementItem`: `[funds_out_idx, settlement_ref_idx, external_ref_idx, membership, purpose]`
      let item_pair = builtin.un_constr_data(item_data)
      expect builtin.fst_pair(item_pair) == 0
      let itf = builtin.snd_pair(item_pair)
      let funds_out_idx = builtin.un_i_data(builtin.head_list(itf))
      let itf1 = builtin.tail_list(itf)
      let settlement_ref_idx_data = builtin.head_list(itf1)
      let itf2 = builtin.tail_list(itf1)
      let ext_opt_data = builtin.head_list(itf2)
      let itf3 = builtin.tail_list(itf2)
      let membership_data = builtin.head_list(itf3)
      let purpose_data = builtin.head_list(builtin.tail_list(itf3))

      let loc_pair = builtin.un_constr_data(location_data)
      let payload_data = if builtin.fst_pair(loc_pair) == 0 {
        expect builtin.equals_data(ext_opt_data, value_data.none_ref_data)
        builtin.head_list(builtin.snd_pair(loc_pair))
      } else {
        expect builtin.fst_pair(loc_pair) == 1
        open_external_payload_data(
          builtin.un_b_data(builtin.head_list(builtin.snd_pair(loc_pair))),
          ext_opt_data,
          tx,
          retention_addr_data,
          removed.key_b_data,
        )
      }
      // `WithdrawalPayload { event, refund_address, refund_datum }` = `Constr(1, [...])`
      let pay_pair = builtin.un_constr_data(payload_data)
      expect builtin.fst_pair(pay_pair) == 1
      let pf = builtin.snd_pair(pay_pair)
      let evf = builtin.snd_pair(builtin.un_constr_data(builtin.head_list(pf)))
      let id_data = builtin.head_list(evf)
      let info_data = builtin.head_list(builtin.tail_list(evf))

      // Inlined ADA-only order NFT fast path for withdrawal node value.
      let locked_ada = when builtin.un_map_data(removed.val_data) is {
        [p_ada, p_nft] ->
          if builtin.equals_data(
            builtin.fst_pair(p_ada),
            value_data.ada_policy_data,
          ) && builtin.equals_data(builtin.fst_pair(p_nft), policy_b_data) {
            expect
              builtin.equals_data(
                builtin.snd_pair(p_nft),
                builtin.map_data(
                  [Pair(removed.key_b_data, value_data.one_int_data)],
                ),
              )
            builtin.un_i_data(
              builtin.snd_pair(
                builtin.head_list(builtin.un_map_data(builtin.snd_pair(p_ada))),
              ),
            )
          } else {
            value_data.ada_and_verify_policy_singleton(
              removed.val_data,
              policy_b_data,
              removed.key_b_data,
            )
          }
        _ ->
          value_data.ada_and_verify_policy_singleton(
            removed.val_data,
            policy_b_data,
            removed.key_b_data,
          )
      }
      // Inlined `+1` fast path avoids 4-arg `seek_8x` call on consecutive outputs.
      let next_out_tail = if funds_out_idx == out_cur_idx + 1 {
        builtin.tail_list(out_cur_tail)
      } else {
        value_data.seek_8x(tx.outputs, out_cur_idx, out_cur_tail, funds_out_idx)
      }
      let
          Output {
            address: out_addr,
            value: out_val,
            datum: out_datum,
            reference_script: out_ref,
          }
        = builtin.head_list(next_out_tail)
      let out_addr_data: Data = out_addr
      let out_val_data: Data = out_val
      let out_datum_data: Data = out_datum
      let out_ref_data: Data = out_ref
      expect builtin.equals_data(out_ref_data, value_data.none_ref_data)

      let m_pair = builtin.un_constr_data(membership_data)
      expect builtin.fst_pair(m_pair) == 0
      let mf = builtin.snd_pair(m_pair)
      let mf1 = builtin.tail_list(mf)
      let proof_steps = builtin.un_list_data(
        builtin.head_list(builtin.tail_list(mf1)),
      )
      let phas_root = if builtin.equals_data(
        settlement_ref_idx_data,
        cached_idx_data,
      ) {
        cached_phas_root
      } else {
        verify_counted_root_miss(
          tx.reference_inputs,
          settlement_policy_b_data,
          1,
          withdrawals_domain_prefix,
          settlement_ref_idx_data,
          builtin.head_list(mf),
          builtin.head_list(mf1),
        )
      }

      // `DirectPayout` = `Constr(0, [])` == `no_datum_data`; avoids `un_constr_data` on hot path.
      if builtin.equals_data(purpose_data, value_data.no_datum_data) {
        // `DirectPayout`: `WithdrawalInfo` = `Constr(0, [body, sig, validity])`;
        // `WithdrawalBody` = `Constr(0, [l2_outref, l2_owner, l2_value, l1_address, l1_datum])`.
        let info_fields = builtin.snd_pair(builtin.un_constr_data(info_data))
        let body_fields = builtin.snd_pair(
          builtin.un_constr_data(builtin.head_list(info_fields)),
        )
        let bf2 = builtin.tail_list(builtin.tail_list(body_fields))
        let l2_value_data = builtin.head_list(bf2)
        let bf3 = builtin.tail_list(bf2)
        let l1_addr_data = builtin.head_list(bf3)
        let l1_datum_data = builtin.head_list(builtin.tail_list(bf3))
        expect builtin.equals_data(out_addr_data, l1_addr_data)
        expect builtin.equals_data(out_datum_data, l1_datum_data)
        if !builtin.equals_data(out_val_data, l2_value_data) {
          expect pairs: Pairs<PolicyId, Pairs<AssetName, Int>> = l2_value_data
          let canonical_target: Data = assets.from_asset_list(pairs)
          expect builtin.equals_data(out_val_data, canonical_target)
        } else {
          Void
        }
        expect
          mpf_fast.has_data_checked_root(
            phas_root,
            builtin.serialise_data(id_data),
            builtin.serialise_data(info_data),
            proof_steps,
          )
        // Inlined ADA-only payout fast path avoids `split_ada_and_tokens` tuple.
        when builtin.un_map_data(out_val_data) is {
          [only] ->
            if builtin.equals_data(
              builtin.fst_pair(only),
              value_data.ada_policy_data,
            ) {
              let target_ada = builtin.un_i_data(
                builtin.snd_pair(
                  builtin.head_list(builtin.un_map_data(builtin.snd_pair(only))),
                ),
              )
              expect locked_ada <= target_ada
              fold_withdrawal_items_data(
                tx,
                policy_b_data,
                retention_addr_data,
                settlement_policy_b_data,
                confirmed_end_time,
                funds_out_idx,
                next_out_tail,
                rest_nodes,
                rest_items,
                settlement_ref_idx_data,
                phas_root,
                acc_ada + ( target_ada - locked_ada ),
                acc_tokens,
              )
            } else {
              let (target_ada, target_toks) = value_data.split_ada_and_tokens(
                out_val_data,
              )
              expect locked_ada <= target_ada
              fold_withdrawal_items_data(
                tx,
                policy_b_data,
                retention_addr_data,
                settlement_policy_b_data,
                confirmed_end_time,
                funds_out_idx,
                next_out_tail,
                rest_nodes,
                rest_items,
                settlement_ref_idx_data,
                phas_root,
                acc_ada + ( target_ada - locked_ada ),
                value_data.merge_token_maps_opt(acc_tokens, target_toks),
              )
            }
          _ -> {
            let (target_ada, target_toks) = value_data.split_ada_and_tokens(
              out_val_data,
            )
            expect locked_ada <= target_ada
            fold_withdrawal_items_data(
              tx,
              policy_b_data,
              retention_addr_data,
              settlement_policy_b_data,
              confirmed_end_time,
              funds_out_idx,
              next_out_tail,
              rest_nodes,
              rest_items,
              settlement_ref_idx_data,
              phas_root,
              acc_ada + ( target_ada - locked_ada ),
              value_data.merge_token_maps_opt(acc_tokens, target_toks),
            )
          }
        }
      } else {
        // `RefundInvalid { validity }`: tag 1; `validity` tag must be != 0 (`WithdrawalIsValid`).
        let purpose_pair = builtin.un_constr_data(purpose_data)
        expect builtin.fst_pair(purpose_pair) == 1
        let validity_data = builtin.head_list(builtin.snd_pair(purpose_pair))
        expect builtin.fst_pair(builtin.un_constr_data(validity_data)) != 0
        let pf1 = builtin.tail_list(pf)
        let refund_addr_data = builtin.head_list(pf1)
        let refund_datum_data = builtin.head_list(builtin.tail_list(pf1))
        expect builtin.equals_data(out_addr_data, refund_addr_data)
        expect builtin.equals_data(out_datum_data, refund_datum_data)
        expect
          builtin.equals_data(
            out_val_data,
            value_data.ada_only_value_data(locked_ada),
          )
        let info_fields = builtin.snd_pair(builtin.un_constr_data(info_data))
        let body_data = builtin.head_list(info_fields)
        let sig_data = builtin.head_list(builtin.tail_list(info_fields))
        let invalid_info_data = builtin.constr_data(
          0,
          [body_data, sig_data, validity_data],
        )
        expect
          mpf_fast.has_data_checked_root(
            phas_root,
            builtin.serialise_data(id_data),
            builtin.serialise_data(invalid_info_data),
            proof_steps,
          )
        fold_withdrawal_items_data(
          tx,
          policy_b_data,
          retention_addr_data,
          settlement_policy_b_data,
          confirmed_end_time,
          funds_out_idx,
          next_out_tail,
          rest_nodes,
          rest_items,
          settlement_ref_idx_data,
          phas_root,
          acc_ada,
          acc_tokens,
        )
      }
    }
  }
}

/// Raw-`Data` retirement entrypoint called directly by `history-retirement.ak`
/// so `args: Data<Args>` never decodes batch items or MPF proofs upfront.
pub fn retire_data(
  tx: Transaction,
  kind: Kind,
  policy_b_data: Data,
  list_addr_data: Data,
  retention_addr_data: Data,
  protection_duration: Int,
  state_queue_policy_b_data: Data,
  settlement_policy_b_data: Data,
  reserve_addr_data: Data,
  reserve_observer_b_data: Data,
  hub_reference_index: Int,
  action_data: Data,
) -> Bool {
  let action_pair = builtin.un_constr_data(action_data)
  let action_tag = builtin.fst_pair(action_pair)
  let af = builtin.snd_pair(action_pair)
  let confirmed_ref_idx = builtin.un_i_data(builtin.head_list(af))
  let af1 = builtin.tail_list(af)
  let segments_data = builtin.un_list_data(builtin.head_list(af1))
  let af2 = builtin.tail_list(af1)
  let items_data = builtin.un_list_data(builtin.head_list(af2))
  let pay_cred_data = value_data.script_credential_data(policy_b_data)

  let removed_nodes = mutation.remove_batch_data(
    tx,
    policy_b_data,
    list_addr_data,
    pay_cred_data,
    protection_duration,
    segments_data,
  )
  let confirmed_end_time = value_data.confirmed_state_end_time(
    tx.reference_inputs,
    state_queue_policy_b_data,
    confirmed_ref_idx,
  )

  if action_tag == 0 {
    // `AbsorbDeposits`
    expect kind == Deposit
    let reserve_out_idx = builtin.un_i_data(
      builtin.head_list(builtin.tail_list(af2)),
    )
    let (total_ada, total_toks) = fold_deposit_items_data(
      tx,
      policy_b_data,
      retention_addr_data,
      settlement_policy_b_data,
      confirmed_end_time,
      removed_nodes,
      items_data,
      uncached_idx_data,
      #"",
      0,
      [],
    )
    let Output { address, value, datum, reference_script } = value_data.at_8x(
      tx.outputs,
      reserve_out_idx,
    )
    let res_addr_data: Data = address
    let res_val_data: Data = value
    let res_datum_data: Data = datum
    let res_ref_data: Data = reference_script
    and {
      builtin.equals_data(res_addr_data, reserve_addr_data),
      builtin.equals_data(
        res_val_data,
        value_data.build_value_data(total_ada, total_toks),
      ),
      builtin.equals_data(res_datum_data, value_data.no_datum_data),
      builtin.equals_data(res_ref_data, value_data.none_ref_data),
    }
  } else {
    // `SettleWithdrawals`
    expect action_tag == 1
    expect kind == Withdrawal
    let (total_ada, total_toks) = fold_withdrawal_items_data(
      tx,
      policy_b_data,
      retention_addr_data,
      settlement_policy_b_data,
      confirmed_end_time,
      0,
      tx.outputs,
      removed_nodes,
      items_data,
      uncached_idx_data,
      #"",
      0,
      [],
    )
    let reserve_cred_data = value_data.script_credential_data(
      reserve_observer_b_data,
    )
    if total_ada == 0 && total_toks == [] {
      // `reserve.spend` requires `Pair(Script(reserve_observer), 0)` in
      // `tx.withdrawals`, so forbidding the observer withdrawal guarantees
      // zero reserve inputs can be spent.
      !value_data.has_zero_withdrawal(tx.withdrawals, reserve_cred_data)
    } else {
      expect value_data.has_zero_withdrawal(tx.withdrawals, reserve_cred_data)
      let reserve_red_pair = builtin.un_constr_data(
        value_data.lookup_withdraw_redeemer_data(
          tx.redeemers,
          reserve_cred_data,
        ),
      )
      // `DirectWithdrawal { hub_ref_input_index, authorized_deficit, reserve_output_indices }` = tag 0.
      expect builtin.fst_pair(reserve_red_pair) == 0
      let rrf = builtin.snd_pair(reserve_red_pair)
      and {
        builtin.un_i_data(builtin.head_list(rrf)) == hub_reference_index,
        builtin.equals_data(
          builtin.head_list(builtin.tail_list(rrf)),
          value_data.build_value_data(total_ada, total_toks),
        ),
      }
    }
  }
}

/// Typed wrapper preserving direct call compatibility for unit tests while
/// exercising the exact production `retire_data` hot path.
pub fn retire(
  tx: Transaction,
  params: Parameters,
  authority: Authority,
  hub_reference_index: Int,
  action: BatchAction,
) -> Bool {
  let list_addr_data: Data = params.address
  let retention_addr_data: Data = params.retention_address
  let reserve_addr_data: Data = authority.reserve_address
  let action_data: Data = action
  retire_data(
    tx,
    params.kind,
    builtin.b_data(params.policy),
    list_addr_data,
    retention_addr_data,
    params.protection_duration,
    builtin.b_data(authority.state_queue_policy),
    builtin.b_data(authority.settlement_policy),
    reserve_addr_data,
    builtin.b_data(authority.reserve_observer),
    hub_reference_index,
    action_data,
  )
}
