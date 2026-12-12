//// Real trie roots exercise batched deposit absorption and direct withdrawal
//// settlement (including mixed valid/invalid batches and reserve_observer
//// deficit binding) over authenticated event bytes.

use aiken/builtin
use aiken/cbor
use aiken/interval
use aiken/merkle_patricia_forestry as mpf
use aiken_design_patterns/linked_list
use cardano/address.{Script}
use cardano/assets
use cardano/transaction.{
  InlineDatum, Input, NoDatum, Output, OutputReference, Transaction, Withdraw,
  placeholder,
}
use env
use midgard/common/mmr.{EventBlockProof}
use midgard/common/value_data
use midgard/event_history/admission as semantics
use midgard/event_history/mutation.{RemovalSegment}
use midgard/event_history/node_role.{Order, RootContent}
use midgard/event_history/order_facts.{
  Deposit, DepositPayload, Facts, Inline, Payload, Withdrawal, WithdrawalPayload,
}
use midgard/event_history/ordering.{Key, Link, Root}
use midgard/event_history/retirement.{
  AbsorbDeposits, BatchAction, DirectPayout, RefundInvalid, SettleWithdrawals,
  WithdrawalBlockWitness, WithdrawalPurpose, WithdrawalRetirementItem,
}
use midgard/hub_oracle as hub
use midgard/ledger_state.{
  DepositEvent, DepositInfo, WithdrawalBody, WithdrawalEvent, WithdrawalInfo,
  WithdrawalIsValid,
}
use midgard/reserve
use midgard/state_queue
use midgard/transition_trace
use midgard/user_events

const policy = #"11111111111111111111111111111111111111111111111111111111"

const retention = #"22222222222222222222222222222222222222222222222222222222"

const owner = #"33333333333333333333333333333333333333333333333333333333"

const reserve_spend_hash =
  #"34343434343434343434343434343434343434343434343434343434"

const reserve_observer_hash =
  #"35353535353535353535353535353535353535353535353535353535"

const tx_id =
  #"4444444444444444444444444444444444444444444444444444444444444444"

const nonce = OutputReference { transaction_id: tx_id, output_index: 0 }

const nonce_b = OutputReference { transaction_id: tx_id, output_index: 1 }

fn deposit_payload_for(id: OutputReference) -> Payload {
  DepositPayload {
    event: DepositEvent {
      id,
      info: DepositInfo {
        l2_address: address.from_verification_key(owner),
        l2_network_id: 0,
        l2_datum: None,
      },
    },
  }
}

fn deposit_facts_for(id: OutputReference) -> Facts {
  Facts {
    event_id: id,
    inclusion_time: 400 + env.event_wait_duration,
    location: Inline { payload: deposit_payload_for(id) },
    structural_lovelace: 3_000_000,
    structural_refund_key: owner,
  }
}

fn withdrawal_payload_for(id: OutputReference, target_ada: Int) -> Payload {
  WithdrawalPayload {
    event: WithdrawalEvent {
      id,
      info: WithdrawalInfo {
        body: WithdrawalBody {
          l2_outref: id,
          l2_owner: owner,
          l2_value: [Pair(#"", [Pair(#"", target_ada)])],
          l1_address: address.from_verification_key(owner),
          l1_datum: NoDatum,
        },
        signature: Pair(
          #"5555555555555555555555555555555555555555555555555555555555555555",
          #"66666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666",
        ),
        validity: WithdrawalIsValid,
      },
    },
    refund_address: address.from_verification_key(owner),
    refund_datum: NoDatum,
  }
}

fn withdrawal_facts_for(id: OutputReference, target_ada: Int) -> Facts {
  Facts {
    ..deposit_facts_for(id),
    location: Inline { payload: withdrawal_payload_for(id, target_ada) },
    structural_lovelace: 0,
  }
}

fn order_output(
  facts: Facts,
  next: Option<ByteArray>,
  protected_until: Int,
  lovelace: Int,
) -> Output {
  let key = user_events.out_ref_to_nonce(facts.event_id)
  let raw_facts: Data = facts
  let content: Data = Order { facts: raw_facts }
  let raw: Data = Link {
    position: Key(key),
    next,
    protected_until,
    payload: content,
  }
  Output {
    address: address.from_script(policy),
    value: assets.from_lovelace(lovelace) |> assets.add(policy, key, 1),
    datum: InlineDatum(raw),
    reference_script: None,
  }
}

fn params(kind: order_facts.Kind) -> semantics.Parameters {
  semantics.Parameters {
    policy,
    address: address.from_script(policy),
    retention_address: address.from_script(retention),
    kind,
    protection_duration: 200,
    inline_limit: 1000,
    max_payload_bytes: 15000,
    max_payload_nodes: 1024,
  }
}

fn root(next: Option<ByteArray>, protection: Int) -> Output {
  let role: node_role.Content<Data> = RootContent
  let raw: Data = Link {
    position: Root,
    next,
    protected_until: protection,
    payload: role,
  }
  Output {
    address: address.from_script(policy),
    datum: InlineDatum(raw),
    value: assets.from_lovelace(3_000_000) |> assets.add(policy, #"", 1),
    reference_script: None,
  }
}

fn history_input(output: Output, idx: Int) -> Input {
  Input {
    output_reference: OutputReference {
      transaction_id: tx_id,
      output_index: idx,
    },
    output,
  }
}

fn refund_output(lovelace: Int) -> Output {
  Output {
    address: address.from_verification_key(owner),
    value: assets.from_lovelace(lovelace),
    datum: NoDatum,
    reference_script: None,
  }
}

fn authority() -> retirement.Authority {
  retirement.Authority {
    state_queue_policy: retention,
    reserve_address: address.from_script(reserve_spend_hash),
    reserve_observer: reserve_observer_hash,
  }
}

fn reference(
  policy_id: ByteArray,
  name: ByteArray,
  raw: Data,
  index: Int,
) -> Input {
  Input {
    output_reference: OutputReference {
      transaction_id: tx_id,
      output_index: index,
    },
    output: Output {
      address: address.from_script(policy_id),
      value: assets.from_lovelace(3_000_000) |> assets.add(policy_id, name, 1),
      datum: InlineDatum(raw),
      reference_script: None,
    },
  }
}

fn frontier(
  end_time: Int,
  event_blocks_count: Int,
  mmr_root: ByteArray,
) -> Input {
  let confirmed: Data = ledger_state.ConfirmedState {
    header_hash: #"01",
    prev_header_hash: #"02",
    utxo_root: #"03",
    start_time: 0,
    end_time,
    protocol_version: ledger_state.protocol_version_v1,
    event_blocks_count,
    mmr_root,
  }
  let root_el: linked_list.Element<Data, Data> = linked_list.Element {
    data: linked_list.Root { data: confirmed },
    link: None,
  }
  reference(retention, state_queue.confirmed_state_asset_name, root_el, 10)
}

fn singleton_withdrawal_proof(
  id: OutputReference,
  target_ada: Int,
  purpose: WithdrawalPurpose,
) -> (ByteArray, ByteArray, Int, mpf.Proof) {
  expect WithdrawalPayload { event, .. } = withdrawal_payload_for(
    id,
    target_ada,
  )
  let info = when purpose is {
    RefundInvalid { validity } -> WithdrawalInfo { ..event.info, validity }
    DirectPayout -> event.info
  }
  let info_bytes = cbor.serialise(info)
  let phas_root = mpf.insert(mpf.empty, cbor.serialise(id), info_bytes, [])
    |> mpf.root
  let root_hash = transition_trace.commit_counted_root(
    transition_trace.WithdrawalsRootDomain,
    phas_root,
    1,
  )
  (root_hash, phas_root, 1, [])
}

fn single_block_mmr(wd_root: ByteArray) -> (ByteArray, EventBlockProof) {
  let root = mmr.mmr_append(
    0,
    mmr.mmr_empty_root,
    wd_root,
    env.empty_merkle_tree_root,
    mmr.MmrAppendWitness { carry_peaks: [], tail_bag: mmr.mmr_empty_root },
  )
  (
    root,
    EventBlockProof {
      withdrawals_root: wd_root,
      forced_transactions_root: env.empty_merkle_tree_root,
      path_bits: 0,
      siblings: [],
      prefix_peaks: [],
      tail_bag: mmr.mmr_empty_root,
    },
  )
}

fn two_block_mmr(
  wd_root_a: ByteArray,
  wd_root_b: ByteArray,
) -> (ByteArray, EventBlockProof, EventBlockProof) {
  let leaf_a = mmr.leaf_hash(wd_root_a, env.empty_merkle_tree_root)
  let leaf_b = mmr.leaf_hash(wd_root_b, env.empty_merkle_tree_root)
  let r1 = mmr.mmr_append(
    0,
    mmr.mmr_empty_root,
    wd_root_a,
    env.empty_merkle_tree_root,
    mmr.MmrAppendWitness { carry_peaks: [], tail_bag: mmr.mmr_empty_root },
  )
  let r2 = mmr.mmr_append(
    1,
    r1,
    wd_root_b,
    env.empty_merkle_tree_root,
    mmr.MmrAppendWitness { carry_peaks: [leaf_a], tail_bag: mmr.mmr_empty_root },
  )
  let proof_a = EventBlockProof {
    withdrawals_root: wd_root_a,
    forced_transactions_root: env.empty_merkle_tree_root,
    path_bits: 0,
    siblings: [leaf_b],
    prefix_peaks: [],
    tail_bag: mmr.mmr_empty_root,
  }
  let proof_b = EventBlockProof {
    withdrawals_root: wd_root_b,
    forced_transactions_root: env.empty_merkle_tree_root,
    path_bits: 1,
    siblings: [leaf_a],
    prefix_peaks: [],
    tail_bag: mmr.mmr_empty_root,
  }
  (r2, proof_a, proof_b)
}

fn single_deposit_tx_and_action() -> (Transaction, BatchAction) {
  let key = user_events.out_ref_to_nonce(nonce)
  let tx = Transaction {
    ..placeholder,
    inputs: [
      history_input(root(Some(key), 200), 2),
      history_input(
        order_output(deposit_facts_for(nonce), None, 200, 10_000_000),
        3,
      ),
    ],
    reference_inputs: [
      frontier(deposit_facts_for(nonce).inclusion_time, 0, mmr.mmr_empty_root),
    ],
    outputs: [
      root(None, 100_200),
      Output {
        address: authority().reserve_address,
        value: assets.from_lovelace(7_000_000),
        datum: NoDatum,
        reference_script: None,
      },
      refund_output(3_000_000),
    ],
    mint: assets.from_asset(policy, key, -1),
    validity_range: interval.between(99_900, 100_000),
  }
  let action = AbsorbDeposits {
    confirmed_reference_index: 0,
    segments: [
      RemovalSegment {
        predecessor_input_index: 0,
        predecessor_output_index: 0,
        removed_input_indices: [1],
      },
    ],
    structural_refund_output_indices: [2],
    consolidated_reserve_output_index: 1,
  }
  (tx, action)
}

fn single_withdrawal_tx_and_action(
  purpose: WithdrawalPurpose,
  locked_ada: Int,
  target_ada: Int,
) -> (Transaction, BatchAction) {
  let (wd_root, phas_root, count, proof) = singleton_withdrawal_proof(
    nonce,
    target_ada,
    purpose,
  )
  let (mmr_root, block_proof) = single_block_mmr(wd_root)
  let key = user_events.out_ref_to_nonce(nonce)
  let deficit_ada = when purpose is {
    DirectPayout -> target_ada - locked_ada
    RefundInvalid { .. } -> 0
  }
  let funds_value = when purpose is {
    DirectPayout -> assets.from_lovelace(target_ada)
    RefundInvalid { .. } -> assets.from_lovelace(locked_ada)
  }
  let reserve_obs_redeemer: Data = reserve.DirectWithdrawal {
    hub_ref_input_index: 0,
    authorized_deficit: [Pair(#"", [Pair(#"", deficit_ada)])],
    reserve_output_indices: [],
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      history_input(root(Some(key), 200), 2),
      history_input(
        order_output(
          withdrawal_facts_for(nonce, target_ada),
          None,
          200,
          locked_ada,
        ),
        3,
      ),
    ],
    reference_inputs: [
      frontier(
        withdrawal_facts_for(nonce, target_ada).inclusion_time,
        1,
        mmr_root,
      ),
    ],
    outputs: [
      root(None, 100_200),
      refund_output(assets.lovelace_of(funds_value)),
    ],
    mint: assets.from_asset(policy, key, -1),
    withdrawals: if deficit_ada > 0 {
      [Pair(Script(reserve_observer_hash), 0)]
    } else {
      []
    },
    redeemers: if deficit_ada > 0 {
      [Pair(Withdraw(Script(reserve_observer_hash)), reserve_obs_redeemer)]
    } else {
      []
    },
    validity_range: interval.between(99_900, 100_000),
  }
  let action = SettleWithdrawals {
    confirmed_reference_index: 0,
    segments: [
      RemovalSegment {
        predecessor_input_index: 0,
        predecessor_output_index: 0,
        removed_input_indices: [1],
      },
    ],
    items: [
      WithdrawalRetirementItem {
        funds_output_index: 1,
        block_index: 0,
        external_reference_index: None,
        proof,
        purpose,
      },
    ],
    block_proofs: [WithdrawalBlockWitness { block_proof, phas_root, count }],
  }
  (tx, action)
}

test deposit_unlinks_only_after_confirmed_horizon() {
  let (tx, action) = single_deposit_tx_and_action()
  retirement.retire(tx, params(Deposit), authority(), 0, action)
}

test absorb_deposits_consolidates_multi_deposit_batch_into_one_reserve_output() {
  let key_a = user_events.out_ref_to_nonce(nonce)
  let key_b = user_events.out_ref_to_nonce(nonce_b)
  let (first_id, first_key, second_id, second_key) = if builtin.less_than_bytearray(
    key_a,
    key_b,
  ) {
    (nonce, key_a, nonce_b, key_b)
  } else {
    (nonce_b, key_b, nonce, key_a)
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      history_input(root(Some(first_key), 200), 2),
      history_input(
        order_output(
          deposit_facts_for(first_id),
          Some(second_key),
          200,
          10_000_000,
        ),
        3,
      ),
      history_input(
        order_output(deposit_facts_for(second_id), None, 200, 12_000_000),
        4,
      ),
    ],
    reference_inputs: [
      frontier(deposit_facts_for(nonce).inclusion_time, 0, mmr.mmr_empty_root),
    ],
    outputs: [
      root(None, 100_200),
      // Consolidated reserve output: (10 - 3) + (12 - 3) = 16 ADA
      Output {
        address: authority().reserve_address,
        value: assets.from_lovelace(16_000_000),
        datum: NoDatum,
        reference_script: None,
      },
      refund_output(3_000_000),
      refund_output(3_000_000),
    ],
    mint: assets.from_asset(policy, first_key, -1)
      |> assets.add(policy, second_key, -1),
    validity_range: interval.between(99_900, 100_000),
  }
  let action = AbsorbDeposits {
    confirmed_reference_index: 0,
    segments: [
      RemovalSegment {
        predecessor_input_index: 0,
        predecessor_output_index: 0,
        removed_input_indices: [1, 2],
      },
    ],
    structural_refund_output_indices: [2, 3],
    consolidated_reserve_output_index: 1,
  }
  let args_data: Data = retirement.Args { hub_reference_index: 0, action }
  and {
    retirement.retire(tx, params(Deposit), authority(), 0, action),
    retirement.claimed_outputs_match_data(args_data, 0, [0], [1], [2, 3]),
  }
}

test deposit_rejects_unconfirmed_inclusion_time() fail {
  let (tx, action) = single_deposit_tx_and_action()
  retirement.retire(
    Transaction {
      ..tx,
      reference_inputs: [
        frontier(
          deposit_facts_for(nonce).inclusion_time - 1,
          0,
          mmr.mmr_empty_root,
        ),
      ],
    },
    params(Deposit),
    authority(),
    0,
    action,
  )
}

test deposit_cannot_route_structural_ada_to_reserve() fail {
  let (tx, action) = single_deposit_tx_and_action()
  expect [continued, funds, refund] = tx.outputs
  retirement.retire(
    Transaction {
      ..tx,
      outputs: [
        continued,
        Output { ..funds, value: assets.from_lovelace(10_000_000) },
        refund,
      ],
    },
    params(Deposit),
    authority(),
    0,
    action,
  )
}

test deposit_requires_structural_refund() fail {
  let (tx, action) = single_deposit_tx_and_action()
  expect
      AbsorbDeposits {
        confirmed_reference_index,
        segments,
        consolidated_reserve_output_index,
        ..
      }
    = action
  retirement.retire(
    tx,
    params(Deposit),
    authority(),
    0,
    AbsorbDeposits {
      confirmed_reference_index,
      segments,
      structural_refund_output_indices: [-1],
      consolidated_reserve_output_index,
    },
  )
}

test structural_refund_can_be_topped_up() {
  let (tx, action) = single_deposit_tx_and_action()
  expect [continued, funds, refund] = tx.outputs
  retirement.retire(
    Transaction {
      ..tx,
      outputs: [
        continued,
        funds,
        Output { ..refund, value: assets.from_lovelace(4_000_000) },
      ],
    },
    params(Deposit),
    authority(),
    0,
    action,
  )
}

test withdrawal_retirement_rejects_a_forged_membership_root() fail {
  let (tx, action) = single_withdrawal_tx_and_action(
    DirectPayout,
    20_000_000,
    20_000_000,
  )
  expect
      SettleWithdrawals {
        confirmed_reference_index,
        segments,
        items,
        block_proofs: [witness],
      }
    = action
  retirement.retire(
    tx,
    params(Withdrawal),
    authority(),
    0,
    SettleWithdrawals {
      confirmed_reference_index,
      segments,
      items,
      block_proofs: [
        WithdrawalBlockWitness {
          ..witness,
          phas_root: #"abababababababababababababababababababababababababababababababab",
        },
      ],
    },
  )
}

test withdrawal_retirement_rejects_forged_mmr_block_proof() fail {
  let (tx, action) = single_withdrawal_tx_and_action(
    DirectPayout,
    20_000_000,
    20_000_000,
  )
  retirement.retire(
    Transaction {
      ..tx,
      reference_inputs: [
        frontier(
          withdrawal_facts_for(nonce, 20_000_000).inclusion_time,
          1,
          #"ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff",
        ),
      ],
    },
    params(Withdrawal),
    authority(),
    0,
    action,
  )
}

test finalized_invalid_withdrawal_refunds_original_locked_value() {
  let (tx, action) = single_withdrawal_tx_and_action(
    RefundInvalid { validity: ledger_state.IncorrectWithdrawalSignature },
    10_000_000,
    20_000_000,
  )
  retirement.retire(tx, params(Withdrawal), authority(), 0, action)
}

test valid_withdrawal_cannot_use_invalid_refund_path() fail {
  let (tx, action) = single_withdrawal_tx_and_action(
    RefundInvalid { validity: WithdrawalIsValid },
    10_000_000,
    20_000_000,
  )
  retirement.retire(tx, params(Withdrawal), authority(), 0, action)
}

test finalized_valid_withdrawal_settles_directly_with_exact_reserve_deficit() {
  let (tx, action) = single_withdrawal_tx_and_action(
    DirectPayout,
    10_000_000,
    20_000_000,
  )
  let args_data: Data = retirement.Args { hub_reference_index: 0, action }
  and {
    retirement.retire(tx, params(Withdrawal), authority(), 0, action),
    retirement.claimed_outputs_match_data(args_data, 0, [0], [1], []),
  }
}

test direct_payout_rejects_mismatched_authorized_deficit() fail {
  let (tx, action) = single_withdrawal_tx_and_action(
    DirectPayout,
    10_000_000,
    20_000_000,
  )
  let inflated: Data = reserve.DirectWithdrawal {
    hub_ref_input_index: 0,
    authorized_deficit: [Pair(#"", [Pair(#"", 10_000_001)])],
    reserve_output_indices: [],
  }
  retirement.retire(
    Transaction {
      ..tx,
      redeemers: [Pair(Withdraw(Script(reserve_observer_hash)), inflated)],
    },
    params(Withdrawal),
    authority(),
    0,
    action,
  )
}

test zero_deficit_direct_payout_forbids_reserve_observer_or_reserve_input() {
  let (tx, action) = single_withdrawal_tx_and_action(
    DirectPayout,
    20_000_000,
    20_000_000,
  )
  retirement.retire(tx, params(Withdrawal), authority(), 0, action)
}

test zero_deficit_withdrawal_rejects_reserve_observer_withdrawal() fail {
  let (tx, action) = single_withdrawal_tx_and_action(
    DirectPayout,
    20_000_000,
    20_000_000,
  )
  retirement.retire(
    Transaction {
      ..tx,
      withdrawals: [Pair(Script(authority().reserve_observer), 0)],
    },
    params(Withdrawal),
    authority(),
    0,
    action,
  )
}

test settle_withdrawals_mixes_valid_direct_payout_and_invalid_refund_in_one_batch() {
  let (root_a, phas_a, count_a, proof_steps_a) = singleton_withdrawal_proof(
    nonce,
    20_000_000,
    DirectPayout,
  )
  let invalid_purpose = RefundInvalid {
    validity: ledger_state.IncorrectWithdrawalSignature,
  }
  let (root_b, phas_b, count_b, proof_steps_b) = singleton_withdrawal_proof(
    nonce_b,
    25_000_000,
    invalid_purpose,
  )
  let (mmr_root, proof_a, proof_b) = two_block_mmr(root_a, root_b)
  let key_a = user_events.out_ref_to_nonce(nonce)
  let key_b = user_events.out_ref_to_nonce(nonce_b)
  let a_first = builtin.less_than_bytearray(key_a, key_b)
  let (first_key, in1, in2, item1, item2, out1, out2) = if a_first {
    (
      key_a,
      order_output(
        withdrawal_facts_for(nonce, 20_000_000),
        Some(key_b),
        200,
        10_000_000,
      ),
      order_output(
        withdrawal_facts_for(nonce_b, 25_000_000),
        None,
        200,
        8_000_000,
      ),
      WithdrawalRetirementItem {
        funds_output_index: 1,
        block_index: 0,
        external_reference_index: None,
        proof: proof_steps_a,
        purpose: DirectPayout,
      },
      WithdrawalRetirementItem {
        funds_output_index: 2,
        block_index: 1,
        external_reference_index: None,
        proof: proof_steps_b,
        purpose: invalid_purpose,
      },
      refund_output(20_000_000),
      refund_output(8_000_000),
    )
  } else {
    (
      key_b,
      order_output(
        withdrawal_facts_for(nonce_b, 25_000_000),
        Some(key_a),
        200,
        8_000_000,
      ),
      order_output(
        withdrawal_facts_for(nonce, 20_000_000),
        None,
        200,
        10_000_000,
      ),
      WithdrawalRetirementItem {
        funds_output_index: 1,
        block_index: 1,
        external_reference_index: None,
        proof: proof_steps_b,
        purpose: invalid_purpose,
      },
      WithdrawalRetirementItem {
        funds_output_index: 2,
        block_index: 0,
        external_reference_index: None,
        proof: proof_steps_a,
        purpose: DirectPayout,
      },
      refund_output(8_000_000),
      refund_output(20_000_000),
    )
  }
  let reserve_obs_redeemer: Data = reserve.DirectWithdrawal {
    hub_ref_input_index: 0,
    authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
    reserve_output_indices: [],
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      history_input(root(Some(first_key), 200), 2),
      history_input(in1, 3),
      history_input(in2, 4),
    ],
    reference_inputs: [
      frontier(
        withdrawal_facts_for(nonce, 20_000_000).inclusion_time,
        2,
        mmr_root,
      ),
    ],
    outputs: [root(None, 100_200), out1, out2],
    mint: assets.from_asset(policy, key_a, -1) |> assets.add(policy, key_b, -1),
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
    redeemers: [
      Pair(Withdraw(Script(reserve_observer_hash)), reserve_obs_redeemer),
    ],
    validity_range: interval.between(99_900, 100_000),
  }
  let action = SettleWithdrawals {
    confirmed_reference_index: 0,
    segments: [
      RemovalSegment {
        predecessor_input_index: 0,
        predecessor_output_index: 0,
        removed_input_indices: [1, 2],
      },
    ],
    items: [item1, item2],
    block_proofs: [
      WithdrawalBlockWitness {
        block_proof: proof_a,
        phas_root: phas_a,
        count: count_a,
      },
      WithdrawalBlockWitness {
        block_proof: proof_b,
        phas_root: phas_b,
        count: count_b,
      },
    ],
  }
  retirement.retire(tx, params(Withdrawal), authority(), 0, action)
}

test settle_withdrawals_shares_same_block_witness_across_items() {
  expect WithdrawalPayload { event: ev_a, .. } = withdrawal_payload_for(
    nonce,
    10_000_000,
  )
  expect WithdrawalPayload { event: ev_b, .. } = withdrawal_payload_for(
    nonce_b,
    12_000_000,
  )
  let ka = cbor.serialise(nonce)
  let va = cbor.serialise(ev_a.info)
  let kb = cbor.serialise(nonce_b)
  let vb = cbor.serialise(ev_b.info)
  let leaf_a = mpf.Leaf {
    skip: 0,
    key: builtin.blake2b_256(ka),
    value: builtin.blake2b_256(va),
  }
  let leaf_b = mpf.Leaf {
    skip: 0,
    key: builtin.blake2b_256(kb),
    value: builtin.blake2b_256(vb),
  }
  let phas_root = mpf.insert(mpf.empty, ka, va, [])
    |> mpf.insert(kb, vb, [leaf_a])
    |> mpf.root
  let wd_root = transition_trace.commit_counted_root(
    transition_trace.WithdrawalsRootDomain,
    phas_root,
    2,
  )
  let (mmr_root, block_proof) = single_block_mmr(wd_root)
  let proof_a = [leaf_b]
  let proof_b = [leaf_a]
  let key_a = user_events.out_ref_to_nonce(nonce)
  let key_b = user_events.out_ref_to_nonce(nonce_b)
  let (first_key, in1, in2, first_proof, second_proof, out1, out2) = if builtin.less_than_bytearray(
    key_a,
    key_b,
  ) {
    (
      key_a,
      order_output(
        withdrawal_facts_for(nonce, 10_000_000),
        Some(key_b),
        200,
        10_000_000,
      ),
      order_output(
        withdrawal_facts_for(nonce_b, 12_000_000),
        None,
        200,
        12_000_000,
      ),
      proof_a,
      proof_b,
      refund_output(10_000_000),
      refund_output(12_000_000),
    )
  } else {
    (
      key_b,
      order_output(
        withdrawal_facts_for(nonce_b, 12_000_000),
        Some(key_a),
        200,
        12_000_000,
      ),
      order_output(
        withdrawal_facts_for(nonce, 10_000_000),
        None,
        200,
        10_000_000,
      ),
      proof_b,
      proof_a,
      refund_output(12_000_000),
      refund_output(10_000_000),
    )
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      history_input(root(Some(first_key), 200), 2),
      history_input(in1, 3),
      history_input(in2, 4),
    ],
    reference_inputs: [
      frontier(
        withdrawal_facts_for(nonce, 10_000_000).inclusion_time,
        1,
        mmr_root,
      ),
    ],
    outputs: [root(None, 100_200), out1, out2],
    mint: assets.from_asset(policy, key_a, -1) |> assets.add(policy, key_b, -1),
    validity_range: interval.between(99_900, 100_000),
  }
  let action = SettleWithdrawals {
    confirmed_reference_index: 0,
    segments: [
      RemovalSegment {
        predecessor_input_index: 0,
        predecessor_output_index: 0,
        removed_input_indices: [1, 2],
      },
    ],
    items: [
      WithdrawalRetirementItem {
        funds_output_index: 1,
        block_index: 0,
        external_reference_index: None,
        proof: first_proof,
        purpose: DirectPayout,
      },
      WithdrawalRetirementItem {
        funds_output_index: 2,
        block_index: 0,
        external_reference_index: None,
        proof: second_proof,
        purpose: DirectPayout,
      },
    ],
    block_proofs: [WithdrawalBlockWitness { block_proof, phas_root, count: 2 }],
  }
  retirement.retire(tx, params(Withdrawal), authority(), 0, action)
}

test claimed_outputs_match_rejects_mismatched_indices() {
  let (_, action) = single_deposit_tx_and_action()
  let args_data: Data = retirement.Args { hub_reference_index: 0, action }
  and {
    !retirement.claimed_outputs_match_data(args_data, 0, [0], [9], [2]),
    !retirement.claimed_outputs_match_data(args_data, 0, [0], [1], []),
    !retirement.claimed_outputs_match_data(args_data, 0, [1], [1], [2]),
  }
}

test absorb_deposits_handles_zero_structural_and_multi_asset() {
  let tok_policy = #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
  let tok_name = #"746f6b"
  let key_a = user_events.out_ref_to_nonce(nonce)
  let key_b = user_events.out_ref_to_nonce(nonce_b)
  let facts_a = Facts { ..deposit_facts_for(nonce), structural_lovelace: 0 }
  let facts_b = Facts { ..deposit_facts_for(nonce_b), structural_lovelace: 0 }
  let (first_key, in1, in2) = if builtin.less_than_bytearray(key_a, key_b) {
    let out1 = order_output(facts_a, Some(key_b), 200, 10_000_000)
    let out2_base = order_output(facts_b, None, 200, 12_000_000)
    let out2 = Output {
      ..out2_base,
      value: out2_base.value |> assets.add(tok_policy, tok_name, 42),
    }
    (key_a, out1, out2)
  } else {
    let out1_base = order_output(facts_b, Some(key_a), 200, 12_000_000)
    let out1 = Output {
      ..out1_base,
      value: out1_base.value |> assets.add(tok_policy, tok_name, 42),
    }
    let out2 = order_output(facts_a, None, 200, 10_000_000)
    (key_b, out1, out2)
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      history_input(root(Some(first_key), 200), 2),
      history_input(in1, 3),
      history_input(in2, 4),
    ],
    reference_inputs: [frontier(facts_a.inclusion_time, 0, mmr.mmr_empty_root)],
    outputs: [
      root(None, 100_200),
      Output {
        address: authority().reserve_address,
        value: assets.from_lovelace(22_000_000)
          |> assets.add(tok_policy, tok_name, 42),
        datum: NoDatum,
        reference_script: None,
      },
    ],
    mint: assets.from_asset(policy, key_a, -1) |> assets.add(policy, key_b, -1),
    validity_range: interval.between(99_900, 100_000),
  }
  let action = AbsorbDeposits {
    confirmed_reference_index: 0,
    segments: [
      RemovalSegment {
        predecessor_input_index: 0,
        predecessor_output_index: 0,
        removed_input_indices: [1, 2],
      },
    ],
    structural_refund_output_indices: [-1, -1],
    consolidated_reserve_output_index: 1,
  }
  let args_data: Data = retirement.Args { hub_reference_index: 0, action }
  and {
    retirement.retire(tx, params(Deposit), authority(), 0, action),
    retirement.claimed_outputs_match_data(args_data, 0, [0], [1], []),
  }
}

test withdrawal_retirement_rejects_negative_one_block_index() fail {
  let (tx, action) = single_withdrawal_tx_and_action(
    DirectPayout,
    20_000_000,
    20_000_000,
  )
  expect
      SettleWithdrawals {
        confirmed_reference_index,
        segments,
        items: [item],
        block_proofs,
      }
    = action
  let bad = SettleWithdrawals {
    confirmed_reference_index,
    segments,
    items: [WithdrawalRetirementItem { ..item, block_index: -1 }],
    block_proofs,
  }
  retirement.retire(tx, params(Withdrawal), authority(), 0, bad)
}

test withdrawal_retirement_rejects_out_of_bounds_block_index() fail {
  let (tx, action) = single_withdrawal_tx_and_action(
    DirectPayout,
    20_000_000,
    20_000_000,
  )
  expect
      SettleWithdrawals {
        confirmed_reference_index,
        segments,
        items: [item],
        block_proofs,
      }
    = action
  let bad = SettleWithdrawals {
    confirmed_reference_index,
    segments,
    items: [WithdrawalRetirementItem { ..item, block_index: 1 }],
    block_proofs,
  }
  retirement.retire(tx, params(Withdrawal), authority(), 0, bad)
}

test withdrawal_retirement_rejects_unconfirmed_inclusion_time() fail {
  let (tx, action) = single_withdrawal_tx_and_action(
    DirectPayout,
    20_000_000,
    20_000_000,
  )
  expect [confirmed_in] = tx.reference_inputs
  let (_, phas_root, _, _) = singleton_withdrawal_proof(
    nonce,
    20_000_000,
    DirectPayout,
  )
  let wd_root = transition_trace.commit_counted_root(
    transition_trace.WithdrawalsRootDomain,
    phas_root,
    1,
  )
  let (mmr_root, _) = single_block_mmr(wd_root)
  expect
    confirmed_in.output_reference == OutputReference {
      transaction_id: tx_id,
      output_index: 10,
    }
  retirement.retire(
    Transaction {
      ..tx,
      reference_inputs: [
        frontier(
          withdrawal_facts_for(nonce, 20_000_000).inclusion_time - 1,
          1,
          mmr_root,
        ),
      ],
    },
    params(Withdrawal),
    authority(),
    0,
    action,
  )
}

test deposit_rejects_non_sentinel_refund_index_when_structural_zero() fail {
  let key = user_events.out_ref_to_nonce(nonce)
  let facts = Facts { ..deposit_facts_for(nonce), structural_lovelace: 0 }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      history_input(root(Some(key), 200), 2),
      history_input(order_output(facts, None, 200, 10_000_000), 3),
    ],
    reference_inputs: [frontier(facts.inclusion_time, 0, mmr.mmr_empty_root)],
    outputs: [
      root(None, 100_200),
      Output {
        address: authority().reserve_address,
        value: assets.from_lovelace(10_000_000),
        datum: NoDatum,
        reference_script: None,
      },
      refund_output(2_000_000),
    ],
    mint: assets.from_asset(policy, key, -1),
    validity_range: interval.between(99_900, 100_000),
  }
  let bad = AbsorbDeposits {
    confirmed_reference_index: 0,
    segments: [
      RemovalSegment {
        predecessor_input_index: 0,
        predecessor_output_index: 0,
        removed_input_indices: [1],
      },
    ],
    structural_refund_output_indices: [2],
    consolidated_reserve_output_index: 1,
  }
  retirement.retire(tx, params(Deposit), authority(), 0, bad)
}

test settle_withdrawals_supports_multi_asset_direct_payout() {
  let tok_policy = #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
  let tok_name = #"746f6b"
  let target_val = [
    Pair(#"", [Pair(#"", 15_000_000)]), Pair(tok_policy, [Pair(tok_name, 7)]),
  ]
  let payload = WithdrawalPayload {
    event: WithdrawalEvent {
      id: nonce,
      info: WithdrawalInfo {
        body: WithdrawalBody {
          l2_outref: nonce,
          l2_owner: owner,
          l2_value: target_val,
          l1_address: address.from_verification_key(owner),
          l1_datum: NoDatum,
        },
        signature: Pair(
          #"5555555555555555555555555555555555555555555555555555555555555555",
          #"66666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666666",
        ),
        validity: WithdrawalIsValid,
      },
    },
    refund_address: address.from_verification_key(owner),
    refund_datum: NoDatum,
  }
  expect WithdrawalPayload { event, .. } = payload
  let phas_root = mpf.insert(
    mpf.empty,
    cbor.serialise(nonce),
    cbor.serialise(event.info),
    [],
  )
    |> mpf.root
  let wd_root = transition_trace.commit_counted_root(
    transition_trace.WithdrawalsRootDomain,
    phas_root,
    1,
  )
  let (mmr_root, block_proof) = single_block_mmr(wd_root)
  let facts = Facts {
    ..deposit_facts_for(nonce),
    location: Inline { payload },
    structural_lovelace: 0,
  }
  let key = user_events.out_ref_to_nonce(nonce)
  let reserve_obs_redeemer: Data = reserve.DirectWithdrawal {
    hub_ref_input_index: 0,
    authorized_deficit: [
      Pair(#"", [Pair(#"", 5_000_000)]), Pair(tok_policy, [Pair(tok_name, 7)]),
    ],
    reserve_output_indices: [],
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      history_input(root(Some(key), 200), 2),
      history_input(order_output(facts, None, 200, 10_000_000), 3),
    ],
    reference_inputs: [frontier(facts.inclusion_time, 1, mmr_root)],
    outputs: [
      root(None, 100_200),
      Output {
        address: address.from_verification_key(owner),
        value: assets.from_lovelace(15_000_000)
          |> assets.add(tok_policy, tok_name, 7),
        datum: NoDatum,
        reference_script: None,
      },
    ],
    mint: assets.from_asset(policy, key, -1),
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
    redeemers: [
      Pair(Withdraw(Script(reserve_observer_hash)), reserve_obs_redeemer),
    ],
    validity_range: interval.between(99_900, 100_000),
  }
  let action = SettleWithdrawals {
    confirmed_reference_index: 0,
    segments: [
      RemovalSegment {
        predecessor_input_index: 0,
        predecessor_output_index: 0,
        removed_input_indices: [1],
      },
    ],
    items: [
      WithdrawalRetirementItem {
        funds_output_index: 1,
        block_index: 0,
        external_reference_index: None,
        proof: [],
        purpose: DirectPayout,
      },
    ],
    block_proofs: [WithdrawalBlockWitness { block_proof, phas_root, count: 1 }],
  }
  retirement.retire(tx, params(Withdrawal), authority(), 0, action)
}

test value_data_positional_readers_match_typed_hub_and_confirmed_state() {
  let s = address.from_script
  let hub_policy = #"c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0"
  let typed_hub = hub.Datum {
    registered_operators: #"a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0",
    active_operators: #"a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1",
    retired_operators: #"a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2",
    scheduler: #"a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3",
    state_queue: retention,
    fraud_proof_catalogue: #"a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5",
    fraud_proof: #"a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6a6",
    deposit: policy,
    withdrawal: #"a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8",
    tx_order: #"a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9a9",
    registered_operators_addr: s(
      #"b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0",
    ),
    active_operators_addr: s(
      #"b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1",
    ),
    retired_operators_addr: s(
      #"b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2",
    ),
    scheduler_addr: s(
      #"b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3",
    ),
    state_queue_addr: s(retention),
    fraud_proof_catalogue_addr: s(
      #"b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5b5",
    ),
    fraud_proof_addr: s(
      #"b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6b6",
    ),
    deposit_addr: s(policy),
    withdrawal_addr: s(
      #"b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8",
    ),
    tx_order_addr: s(
      #"b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9b9",
    ),
    reserve_addr: s(reserve_spend_hash),
    reserve_observer: reserve_observer_hash,
    fee_accounts: #"54545454545454545454545454545454545454545454545454545454",
    fee_accounts_addr: s(reserve_spend_hash),
  }
  let hub_data: Data = typed_hub
  let hub_ref = reference(hub_policy, hub.asset_name, hub_data, 11)
  let mmr_root = #"9999999999999999999999999999999999999999999999999999999999999999"
  let cs_ref = frontier(123_456, 7, mmr_root)
  let hf = value_data.hub_oracle_fields([hub_ref, cs_ref], hub_policy, 0)
  let hf4 = value_data.drop_4x(hf, 4)
  let hf7 = value_data.drop_4x(hf, 7)
  let hf8 = builtin.tail_list(hf7)
  let hf17 = value_data.drop_8x(hf8, 9)
  let hf18 = builtin.tail_list(hf17)
  let hf20 = builtin.tail_list(builtin.tail_list(hf18))
  let hf21 = builtin.tail_list(hf20)
  let hf22 = builtin.tail_list(hf21)
  let hf23 = builtin.tail_list(hf22)
  let dep_addr_d: Data = typed_hub.deposit_addr
  let wd_addr_d: Data = typed_hub.withdrawal_addr
  let res_addr_d: Data = typed_hub.reserve_addr
  let fee_addr_d: Data = typed_hub.fee_accounts_addr
  let (end_time_pair, mmr_root_pair) = value_data.confirmed_state_end_time_and_mmr_root(
    [hub_ref, cs_ref],
    builtin.b_data(retention),
    1,
  )
  and {
    builtin.un_b_data(builtin.head_list(hf4)) == typed_hub.state_queue,
    builtin.un_b_data(builtin.head_list(hf7)) == typed_hub.deposit,
    builtin.un_b_data(builtin.head_list(hf8)) == typed_hub.withdrawal,
    builtin.equals_data(builtin.head_list(hf17), dep_addr_d),
    builtin.equals_data(builtin.head_list(hf18), wd_addr_d),
    builtin.equals_data(builtin.head_list(hf20), res_addr_d),
    builtin.un_b_data(builtin.head_list(hf21)) == typed_hub.reserve_observer,
    builtin.un_b_data(builtin.head_list(hf22)) == typed_hub.fee_accounts,
    builtin.equals_data(builtin.head_list(hf23), fee_addr_d),
    value_data.confirmed_state_end_time(
      [hub_ref, cs_ref],
      builtin.b_data(retention),
      1,
    ) == 123_456,
    end_time_pair == 123_456,
    mmr_root_pair == mmr_root,
  }
}
