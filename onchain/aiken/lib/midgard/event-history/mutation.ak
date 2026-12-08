//// Structural mutations for one authenticated history list. Each operation
//// covers all inputs at the list payment credential, with exact policy
//// minting/burning. The event-specific observer must additionally validate
//// node roles, admission, original assets, inline/external carriage, filler
//// refunds and retirement.

use aiken/builtin
use aiken/collection/dict
use aiken/collection/list
use cardano/address.{Address}
use cardano/assets.{PolicyId}
use cardano/transaction.{
  InlineDatum, Input, Output, OutputReference, Transaction,
}
use midgard/common/utils
use midgard/common/value_data
use midgard/event_history/horizon
use midgard/event_history/ordering.{Key, Link, Root}

pub type RemovalSegment {
  predecessor_input_index: Int,
  predecessor_output_index: Int,
  removed_input_indices: List<Int>,
}

pub type RemovedNodeData {
  val_data: Data,
  key_b_data: Data,
  payload_data: Data,
}

const neg_one_data: Data = builtin.i_data(-1)

fn input_at(tx: Transaction, index: Int) -> Input {
  value_data.at_8x(tx.inputs, index)
}

fn output_at(tx: Transaction, index: Int) -> Output {
  value_data.at_8x(tx.outputs, index)
}

/// No single observer invocation can be reused to spend another list input.
/// Matching by payment credential covers every UTxO governed by this history
/// validator regardless of stake credential.
fn exact_inputs(
  tx: Transaction,
  address: Address,
  refs: List<OutputReference>,
) -> Bool {
  let actual = tx.inputs
    |> list.filter(
        fn(input) {
          input.output.address.payment_credential == address.payment_credential
        },
      )
    |> list.map(fn(input) { input.output_reference })
  and {
    list.length(actual) == list.length(refs),
    list.length(list.unique(refs)) == list.length(refs),
    list.all(refs, fn(reference) { list.has(actual, reference) }),
  }
}

fn protection(tx: Transaction, duration: Int) -> (Int, Int) {
  let (lower, upper) = utils.get_inclusive_bounds_of_a_short_validity_range(
    tx.validity_range,
  )
  // Deployment application fixes and validates the positive duration.
  (lower, upper + duration)
}

/// One-shot initialization creates exactly the empty root. The one-shot is a
/// deployment parameter shared with initialization, not a redeemer-selected
/// nonce. Subsequent calls cannot consume it again. Root payload and funding
/// are checked by the event-specific observer.
pub fn initialize(
  tx: Transaction,
  policy: PolicyId,
  address: Address,
  duration: Int,
  one_shot: OutputReference,
  nonce_input_index: Int,
  root_output_index: Int,
) -> Link<Data> {
  expect input_at(tx, nonce_input_index).output_reference == one_shot
  expect exact_inputs(tx, address, [])
  let root = ordering.authenticate(
    output_at(tx, root_output_index),
    policy,
    address,
  )
  let (_, protected_until) = protection(tx, duration)
  expect root.position == Root
  expect root.next == None
  expect root.protected_until == protected_until
  let mint = tx.mint |> assets.tokens(policy) |> dict.to_pairs
  expect mint == [Pair(#"", 1)]
  root
}

/// Returns the authenticated inserted node for event/filler admission checks.
pub fn insert(
  tx: Transaction,
  policy: PolicyId,
  address: Address,
  duration: Int,
  predecessor_input_index: Int,
  predecessor_output_index: Int,
  new_output_index: Int,
) -> Link<Data> {
  let input = input_at(tx, predecessor_input_index)
  let continued = output_at(tx, predecessor_output_index)
  let added = output_at(tx, new_output_index)
  let predecessor = ordering.authenticate(input.output, policy, address)
  let node = ordering.authenticate(added, policy, address)
  expect Key(key) = node.position
  let (lower, protected_until) = protection(tx, duration)
  expect horizon.mutation_permitted(predecessor.protected_until, lower)
  expect exact_inputs(tx, address, [input.output_reference])
  expect predecessor_output_index != new_output_index
  let mint = tx.mint |> assets.tokens(policy) |> dict.to_pairs
  expect mint == [Pair(key, 1)]
  expect ordering.contains_gap(predecessor, key)
  expect node.next == predecessor.next
  expect node.protected_until == protected_until
  expect
    ordering.preserves_predecessor(
      input.output,
      continued,
      policy,
      address,
      Some(key),
      protected_until,
    )
  node
}

/// Equal-key replacement preserves adjacency without spending a predecessor.
/// Caller MUST prove the input is Filler and the output is a genuine Order,
/// and pay the exact bounded filler refund without owner authorization.
pub fn replace(
  tx: Transaction,
  policy: PolicyId,
  address: Address,
  duration: Int,
  input_index: Int,
  output_index: Int,
) -> (Link<Data>, Link<Data>) {
  let input = input_at(tx, input_index)
  let output = output_at(tx, output_index)
  let before = ordering.authenticate(input.output, policy, address)
  let after = ordering.authenticate(output, policy, address)
  expect Key(_) = before.position
  let (lower, protected_until) = protection(tx, duration)
  expect horizon.mutation_permitted(before.protected_until, lower)
  expect exact_inputs(tx, address, [input.output_reference])
  expect dict.is_empty(assets.tokens(tx.mint, policy))
  expect after.position == before.position
  expect after.next == before.next
  expect after.protected_until == protected_until
  (before, after)
}

fn count_tx_inputs_data(
  inputs: List<Input>,
  pay_cred_data: Data,
  total: Int,
  matching: Int,
) -> (Int, Int) {
  when inputs is {
    [] -> (total, matching)
    [input, ..rest] -> {
      let cred_data: Data = input.output.address.payment_credential
      if builtin.equals_data(cred_data, pay_cred_data) {
        count_tx_inputs_data(rest, pay_cred_data, total + 1, matching + 1)
      } else {
        count_tx_inputs_data(rest, pay_cred_data, total + 1, matching)
      }
    }
  }
}

fn lookup_policy_mint_pairs(
  mint_pairs: Pairs<Data, Data>,
  policy_b_data: Data,
) -> Pairs<Data, Data> {
  when mint_pairs is {
    [] -> fail
    [p, ..rest] ->
      if builtin.equals_data(builtin.fst_pair(p), policy_b_data) {
        builtin.un_map_data(builtin.snd_pair(p))
      } else {
        lookup_policy_mint_pairs(rest, policy_b_data)
      }
  }
}

/// Cold fallback when segments are supplied out of ascending key order:
/// locates and removes the exact `Pair(key_b_data, -1)` entry from `burns`.
fn remove_burn_exact(
  burns: Pairs<Data, Data>,
  key_b_data: Data,
) -> Pairs<Data, Data> {
  when burns is {
    [] -> fail
    [p, ..rest] ->
      if builtin.equals_data(builtin.fst_pair(p), key_b_data) {
        expect builtin.equals_data(builtin.snd_pair(p), neg_one_data)
        rest
      } else {
        [p, ..remove_burn_exact(rest, key_b_data)]
      }
  }
}

fn append_removed_nodes(
  xs: List<RemovedNodeData>,
  ys: List<RemovedNodeData>,
) -> List<RemovedNodeData> {
  when ys is {
    [] -> xs
    _ ->
      when xs is {
        [] -> ys
        [h, ..t] -> [h, ..append_removed_nodes(t, ys)]
      }
  }
}

fn walk_removed_chain_data(
  inputs: List<Input>,
  in_cur_idx: Int,
  in_cur_tail: List<Input>,
  addr_data: Data,
  lower: Int,
  removed_indices_data: List<Data>,
  expected_next_data: Data,
  spent_indices: List<Int>,
  spent_count: Int,
  rem_burns: Pairs<Data, Data>,
) -> (List<RemovedNodeData>, Data, List<Int>, Int, Pairs<Data, Data>) {
  when removed_indices_data is {
    [] -> ([], expected_next_data, spent_indices, spent_count, rem_burns)
    [idx_data, ..rest] -> {
      let idx = builtin.un_i_data(idx_data)
      let next_in_tail = if idx == in_cur_idx + 1 {
        builtin.tail_list(in_cur_tail)
      } else {
        value_data.seek_8x(inputs, in_cur_idx, in_cur_tail, idx)
      }
      let Output { address, value, datum, reference_script } = builtin.head_list(
        next_in_tail,
      ).output
      let rem_addr_data: Data = address
      expect builtin.equals_data(rem_addr_data, addr_data)
      let rem_ref_data: Data = reference_script
      expect builtin.equals_data(rem_ref_data, value_data.none_ref_data)
      expect InlineDatum(link_data) = datum
      let link_pair = builtin.un_constr_data(link_data)
      expect builtin.fst_pair(link_pair) == 0
      let lf = builtin.snd_pair(link_pair)
      // `Key(key)` is constructor tag 1 of `Position`.
      let pos_pair = builtin.un_constr_data(builtin.head_list(lf))
      expect builtin.fst_pair(pos_pair) == 1
      let key_b_data = builtin.head_list(builtin.snd_pair(pos_pair))
      // `expected_next` must be `Some(key)` (`Constr(0, [key_b_data])`).
      expect
        builtin.equals_data(
          expected_next_data,
          builtin.constr_data(0, [key_b_data]),
        )
      // Consume `Pair(key, -1)` from `tx.mint` in O(1) on ascending order,
      // falling back to linear removal for out-of-order segments.
      let next_burns = when rem_burns is {
        [bp, ..rest_b] ->
          if builtin.equals_data(builtin.fst_pair(bp), key_b_data) {
            expect builtin.equals_data(builtin.snd_pair(bp), neg_one_data)
            rest_b
          } else {
            [bp, ..remove_burn_exact(rest_b, key_b_data)]
          }
        [] -> fail
      }
      let lf1 = builtin.tail_list(lf)
      let rem_next_data = builtin.head_list(lf1)
      let lf2 = builtin.tail_list(lf1)
      expect builtin.un_i_data(builtin.head_list(lf2)) <= lower
      let rem_payload_data = builtin.head_list(builtin.tail_list(lf2))
      let rem_val_data: Data = value
      let (nodes, final_next, next_spent, next_count, final_burns) = walk_removed_chain_data(
        inputs,
        idx,
        next_in_tail,
        addr_data,
        lower,
        rest,
        rem_next_data,
        [idx, ..spent_indices],
        spent_count + 1,
        next_burns,
      )
      (
        [
          RemovedNodeData {
            val_data: rem_val_data,
            key_b_data,
            payload_data: rem_payload_data,
          },
          ..nodes
        ],
        final_next,
        next_spent,
        next_count,
        final_burns,
      )
    }
  }
}

fn walk_segments_data(
  inputs: List<Input>,
  outputs: List<Output>,
  in_cur_idx: Int,
  in_cur_tail: List<Input>,
  out_cur_idx: Int,
  out_cur_tail: List<Output>,
  policy_b_data: Data,
  addr_data: Data,
  lower: Int,
  prot_data: Data,
  segments_data: List<Data>,
  spent_indices: List<Int>,
  spent_count: Int,
  rem_burns: Pairs<Data, Data>,
) -> (List<RemovedNodeData>, List<Int>, Int, Pairs<Data, Data>) {
  when segments_data is {
    [] -> ([], spent_indices, spent_count, rem_burns)
    [seg_data, ..rest] -> {
      let seg_pair = builtin.un_constr_data(seg_data)
      expect builtin.fst_pair(seg_pair) == 0
      let seg_fields = builtin.snd_pair(seg_pair)
      let pred_in_idx = builtin.un_i_data(builtin.head_list(seg_fields))
      let sf1 = builtin.tail_list(seg_fields)
      let pred_out_idx = builtin.un_i_data(builtin.head_list(sf1))
      let rem_indices_data = builtin.un_list_data(
        builtin.head_list(builtin.tail_list(sf1)),
      )
      expect rem_indices_data != []

      let pred_in_tail = if pred_in_idx == in_cur_idx + 1 {
        builtin.tail_list(in_cur_tail)
      } else {
        value_data.seek_8x(inputs, in_cur_idx, in_cur_tail, pred_in_idx)
      }
      let
          Output {
            address: pred_addr,
            value: pred_val,
            datum: pred_datum,
            reference_script: pred_ref,
          }
        = builtin.head_list(pred_in_tail).output
      let pred_addr_data: Data = pred_addr
      expect builtin.equals_data(pred_addr_data, addr_data)
      let pred_ref_data: Data = pred_ref
      expect builtin.equals_data(pred_ref_data, value_data.none_ref_data)
      expect InlineDatum(plink_data) = pred_datum
      let plink_pair = builtin.un_constr_data(plink_data)
      expect builtin.fst_pair(plink_pair) == 0
      let plf = builtin.snd_pair(plink_pair)
      let pred_pos_data = builtin.head_list(plf)
      let pos_pair = builtin.un_constr_data(pred_pos_data)
      let pred_token_b_data = if builtin.fst_pair(pos_pair) == 0 {
        value_data.ada_policy_data
      } else {
        expect builtin.fst_pair(pos_pair) == 1
        builtin.head_list(builtin.snd_pair(pos_pair))
      }
      let pred_val_data: Data = pred_val
      expect
        value_data.has_policy_singleton(
          pred_val_data,
          policy_b_data,
          pred_token_b_data,
        )
      let plf1 = builtin.tail_list(plf)
      let pred_next_data = builtin.head_list(plf1)
      let plf2 = builtin.tail_list(plf1)
      expect builtin.un_i_data(builtin.head_list(plf2)) <= lower
      let pred_payload_data = builtin.head_list(builtin.tail_list(plf2))

      let (seg_nodes, final_next_data, after_spent, after_count, after_burns) = walk_removed_chain_data(
        inputs,
        pred_in_idx,
        pred_in_tail,
        addr_data,
        lower,
        rem_indices_data,
        pred_next_data,
        [pred_in_idx, ..spent_indices],
        spent_count + 1,
        rem_burns,
      )

      let cont_out_tail = if pred_out_idx == out_cur_idx + 1 {
        builtin.tail_list(out_cur_tail)
      } else {
        value_data.seek_8x(outputs, out_cur_idx, out_cur_tail, pred_out_idx)
      }
      // Continued predecessor output: exact address, Value (carrying the same
      // policy NFT), NoRefScript, and InlineDatum(Link { ..pred, final_next, prot }).
      let
          Output {
            address: cont_addr,
            value: cont_val,
            datum: cont_datum,
            reference_script: cont_ref,
          }
        = builtin.head_list(cont_out_tail)
      let cont_addr_data: Data = cont_addr
      expect builtin.equals_data(cont_addr_data, addr_data)
      let cont_val_data: Data = cont_val
      expect builtin.equals_data(cont_val_data, pred_val_data)
      let cont_ref_data: Data = cont_ref
      expect builtin.equals_data(cont_ref_data, value_data.none_ref_data)
      let cont_datum_data: Data = cont_datum
      let expected_datum_data = builtin.constr_data(
        2,
        [
          builtin.constr_data(
            0,
            [pred_pos_data, final_next_data, prot_data, pred_payload_data],
          ),
        ],
      )
      expect builtin.equals_data(cont_datum_data, expected_datum_data)

      when rest is {
        [] -> (seg_nodes, after_spent, after_count, after_burns)
        _ -> {
          let (tail_nodes, final_spent, final_count, final_burns) = walk_segments_data(
            inputs,
            outputs,
            pred_in_idx,
            pred_in_tail,
            pred_out_idx,
            cont_out_tail,
            policy_b_data,
            addr_data,
            lower,
            prot_data,
            rest,
            after_spent,
            after_count,
            after_burns,
          )
          let all_nodes = when seg_nodes is {
            [only] -> [only, ..tail_nodes]
            _ -> append_removed_nodes(seg_nodes, tail_nodes)
          }
          (all_nodes, final_spent, final_count, final_burns)
        }
      }
    }
  }
}

/// Raw-`Data` multi-segment batch removal used by `retirement.retire_data`.
/// Keeps narrow return tuples (minimal UPLC Scott overhead), consumes `tx.mint`
/// burns on-the-fly in O(1) on ascending batches, and delegates removed-order
/// NFT checks to the retirement item fold's single-pass Value scan.
pub fn remove_batch_data(
  tx: Transaction,
  policy_b_data: Data,
  addr_data: Data,
  pay_cred_data: Data,
  duration: Int,
  segments_data: List<Data>,
) -> List<RemovedNodeData> {
  expect segments_data != []
  let (lower, protected_until) = protection(tx, duration)
  expect protected_until <= ordering.max_protection_time
  let mint_data: Data = tx.mint
  let initial_burns = lookup_policy_mint_pairs(
    builtin.un_map_data(mint_data),
    policy_b_data,
  )
  let (removed_nodes, spent_indices, spent_count, remaining_burns) = walk_segments_data(
    tx.inputs,
    tx.outputs,
    0,
    tx.inputs,
    0,
    tx.outputs,
    policy_b_data,
    addr_data,
    lower,
    builtin.i_data(protected_until),
    segments_data,
    [],
    0,
    initial_burns,
  )
  expect remaining_burns == []
  let (input_count, matching_inputs) = count_tx_inputs_data(
    tx.inputs,
    pay_cred_data,
    0,
    0,
  )
  let base_mask = if input_count <= 320 {
    utils.zero_mask_40
  } else {
    builtin.replicate_byte(( input_count + 7 ) / 8, 0)
  }
  expect
    builtin.count_set_bits(builtin.write_bits(base_mask, spent_indices, True)) == spent_count
  expect matching_inputs == spent_count
  removed_nodes
}

/// Returns the removed authenticated node (`reclaim_filler` single-node path).
/// Caller MUST authorize its semantic retirement/refund. No root burn, detached
/// removal or unrelated input at the list payment credential is admitted here.
pub fn remove(
  tx: Transaction,
  policy: PolicyId,
  address: Address,
  duration: Int,
  predecessor_input_index: Int,
  removed_input_index: Int,
  predecessor_output_index: Int,
) -> Link<Data> {
  let predecessor_input = input_at(tx, predecessor_input_index)
  let removed_input = input_at(tx, removed_input_index)
  let continued = output_at(tx, predecessor_output_index)
  let predecessor = ordering.authenticate(
    predecessor_input.output,
    policy,
    address,
  )
  let removed = ordering.authenticate(removed_input.output, policy, address)
  expect Key(key) = removed.position
  let (lower, protected_until) = protection(tx, duration)
  expect horizon.mutation_permitted(predecessor.protected_until, lower)
  expect horizon.mutation_permitted(removed.protected_until, lower)
  expect
    exact_inputs(
      tx,
      address,
      [predecessor_input.output_reference, removed_input.output_reference],
    )
  expect predecessor.next == Some(key)
  let mint = tx.mint |> assets.tokens(policy) |> dict.to_pairs
  expect mint == [Pair(key, -1)]
  expect
    ordering.preserves_predecessor(
      predecessor_input.output,
      continued,
      policy,
      address,
      removed.next,
      protected_until,
    )
  removed
}
