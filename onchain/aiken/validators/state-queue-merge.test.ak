use aiken/builtin
use aiken/crypto
use aiken/interval.{between}
use aiken/primitive/bytearray
use aiken_design_patterns/linked_list
use cardano/address.{from_verification_key, with_delegation_key}
use cardano/assets
use cardano/transaction.{
  InlineDatum, Input, NoDatum, Output, OutputReference, Transaction,
}
use env
use midgard/availability_challenge as availability
use midgard/common/mmr.{MmrAppendWitness}
use midgard/correction_lock
use midgard/ledger_state
use midgard/state_queue
use state_queue as state_queue_validator

const canonical_root =
  #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const second_root =
  #"eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee"

const canonical_header_key =
  #"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

const other_vkey = #"dddddddddddddddddddddddddddddddddddddddddddddddddddddddd"

const foreign_policy =
  #"22222222222222222222222222222222222222222222222222222222"

fn canonical_header() -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    prev_utxos_root: canonical_root,
    utxos_root: canonical_root,
    withdrawals_root: canonical_root,
    forced_transactions_root: canonical_root,
    transactions_root: canonical_root,
    deposits_root: canonical_root,
    transition_trace_root: canonical_root,
    event_to_step_root: canonical_root,
    validation_traces_root: canonical_root,
    withdrawal_count: 1,
    forced_transaction_count: 1,
    l2_transaction_count: 1,
    deposit_count: 1,
    total_event_count: 4,
    transition_step_count: 4,
    validation_trace_count: 2,
    start_time: 1_000,
    end_time: 2_000,
    block_slot: 0,
    expected_network_id: 0,
    min_fee_a: 0,
    min_fee_b: 0,
    prev_header_hash: canonical_header_key,
    operator_vkey: canonical_header_key,
    protocol_version: ledger_state.protocol_version_v1,
  }
}

fn empty_material_header() -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    ..canonical_header(),
    withdrawals_root: env.empty_merkle_tree_root,
    forced_transactions_root: env.empty_merkle_tree_root,
    transactions_root: env.empty_merkle_tree_root,
    deposits_root: env.empty_merkle_tree_root,
    transition_trace_root: env.empty_merkle_tree_root,
    event_to_step_root: env.empty_merkle_tree_root,
    validation_traces_root: env.empty_merkle_tree_root,
    withdrawal_count: 0,
    forced_transaction_count: 0,
    l2_transaction_count: 0,
    deposit_count: 0,
    total_event_count: 0,
    transition_step_count: 0,
    validation_trace_count: 0,
  }
}

fn single_withdrawal_header() -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    ..empty_material_header(),
    withdrawals_root: canonical_root,
    transition_trace_root: canonical_root,
    event_to_step_root: canonical_root,
    withdrawal_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }
}

fn single_forced_transaction_header() -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    ..empty_material_header(),
    forced_transactions_root: canonical_root,
    transition_trace_root: canonical_root,
    event_to_step_root: canonical_root,
    validation_traces_root: canonical_root,
    forced_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
    validation_trace_count: 1,
  }
}

fn single_l2_transaction_header() -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    ..empty_material_header(),
    transactions_root: canonical_root,
    transition_trace_root: canonical_root,
    event_to_step_root: canonical_root,
    validation_traces_root: canonical_root,
    l2_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
    validation_trace_count: 1,
  }
}

fn single_deposit_header() -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    ..empty_material_header(),
    deposits_root: canonical_root,
    transition_trace_root: canonical_root,
    event_to_step_root: canonical_root,
    deposit_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }
}

test header_needs_mmr_entry_filters_to_withdrawals_and_forced_txs() {
  and {
    state_queue_validator.header_needs_mmr_entry(canonical_header()),
    state_queue_validator.header_needs_mmr_entry(single_withdrawal_header()),
    state_queue_validator.header_needs_mmr_entry(
      single_forced_transaction_header(),
    ),
    !state_queue_validator.header_needs_mmr_entry(empty_material_header()),
    !state_queue_validator.header_needs_mmr_entry(
      single_l2_transaction_header(),
    ),
    !state_queue_validator.header_needs_mmr_entry(single_deposit_header()),
  }
}

fn reimbursement_output_for(
  header_outref: OutputReference,
  lovelace: Int,
) -> Output {
  let tag: Data = header_outref
  Output {
    address: from_verification_key(canonical_header_key),
    value: assets.from_lovelace(lovelace),
    datum: InlineDatum(tag),
    reference_script: None,
  }
}

fn reimbursement_output(lovelace: Int) -> Output {
  reimbursement_output_for(merge_out_ref(1), lovelace)
}

test producer_reimbursement_accepts_producer_signed_and_permissionless_exact_floor() {
  let exact_floor = state_queue.state_queue_node_min_lovelace_v1 - state_queue.merge_bounty_cap_lovelace_v1
  let header_ref = merge_out_ref(1)
  let wrong_tag: Data = merge_out_ref(99)
  and {
    // Producer signed: no reimbursement output needed (`None`).
    state_queue_validator.producer_reimbursement_is_valid(
      [],
      [canonical_header_key],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      None,
    ),
    // Producer signed: refuses `Some(_)` so redeemer stays canonical.
    !state_queue_validator.producer_reimbursement_is_valid(
      [reimbursement_output(exact_floor)],
      [canonical_header_key],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
    // Permissionless merger paying exact floor (4 ADA from 5 ADA) with outref tag.
    state_queue_validator.producer_reimbursement_is_valid(
      [reimbursement_output(exact_floor)],
      [other_vkey],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
    // Permissionless merger paying more than floor (e.g. full 5 ADA).
    state_queue_validator.producer_reimbursement_is_valid(
      [reimbursement_output(state_queue.state_queue_node_min_lovelace_v1)],
      [],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
    // Permissionless merger omitting reimbursement output.
    !state_queue_validator.producer_reimbursement_is_valid(
      [reimbursement_output(exact_floor)],
      [],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      None,
    ),
    // Permissionless merger paying 1 lovelace short of the 4 ADA floor.
    !state_queue_validator.producer_reimbursement_is_valid(
      [reimbursement_output(exact_floor - 1)],
      [],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
    // Wrong payment key.
    !state_queue_validator.producer_reimbursement_is_valid(
      [
        Output {
          ..reimbursement_output(exact_floor),
          address: from_verification_key(other_vkey),
        },
      ],
      [],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
    // Staked address instead of pure payment-key address.
    !state_queue_validator.producer_reimbursement_is_valid(
      [
        Output {
          ..reimbursement_output(exact_floor),
          address: from_verification_key(canonical_header_key)
            |> with_delegation_key(other_vkey),
        },
      ],
      [],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
    // Missing tag (`NoDatum`) is refused to prevent cross-validator double-satisfaction.
    !state_queue_validator.producer_reimbursement_is_valid(
      [Output { ..reimbursement_output(exact_floor), datum: NoDatum }],
      [],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
    // Wrong OutputReference tag is refused.
    !state_queue_validator.producer_reimbursement_is_valid(
      [
        Output {
          ..reimbursement_output(exact_floor),
          datum: InlineDatum(wrong_tag),
        },
      ],
      [],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
    // Carries reference script.
    !state_queue_validator.producer_reimbursement_is_valid(
      [
        Output {
          ..reimbursement_output(exact_floor),
          reference_script: Some(foreign_policy),
        },
      ],
      [],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
    // Carries native token.
    !state_queue_validator.producer_reimbursement_is_valid(
      [
        Output {
          ..reimbursement_output(exact_floor),
          value: assets.from_lovelace(exact_floor)
            |> assets.add(foreign_policy, #"aa", 1),
        },
      ],
      [],
      canonical_header_key,
      header_ref,
      state_queue.state_queue_node_min_lovelace_v1,
      Some(0),
    ),
  }
}

// ---------------------------------------------------------------------------
// Merge DA gate, MMR append, and producer reimbursement end-to-end checks.
// ---------------------------------------------------------------------------

const merge_state_queue_policy =
  #"33333333333333333333333333333333333333333333333333333333"

const merge_hub_oracle_policy =
  #"44444444444444444444444444444444444444444444444444444444"

const merge_correction_lock_script =
  #"55555555555555555555555555555555555555555555555555555555"

const merge_confirmed_header_hash =
  #"77777777777777777777777777777777777777777777777777777777"

const merge_commitment_hash =
  #"c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0"

const merge_challenge_asset_name =
  #"44414348eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee"

const merge_terminal_commitment =
  #"d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0"

fn merge_out_ref(output_index: Int) -> OutputReference {
  OutputReference {
    transaction_id: #"cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc",
    output_index,
  }
}

fn merge_confirmed_state() -> ledger_state.ConfirmedState {
  ledger_state.ConfirmedState {
    header_hash: merge_confirmed_header_hash,
    prev_header_hash: canonical_header_key,
    utxo_root: canonical_root,
    start_time: 0,
    end_time: 1_000,
    protocol_version: ledger_state.protocol_version_v1,
    event_blocks_count: 0,
    mmr_root: mmr.mmr_empty_root,
  }
}

fn merge_root_output(
  confirmed_state: ledger_state.ConfirmedState,
  link: Option<ByteArray>,
) -> Output {
  let datum: state_queue.Datum = linked_list.Element {
    data: linked_list.Root(confirmed_state),
    link,
  }
  Output {
    address: address.from_script(merge_state_queue_policy),
    value: assets.from_lovelace(2_000_000)
      |> assets.add(
          merge_state_queue_policy,
          state_queue.confirmed_state_asset_name,
          1,
        ),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

fn header_key(header: ledger_state.HeaderV1) -> ByteArray {
  crypto.blake2b_224(builtin.serialise_data(header))
}

/// The head was committed in catch-up mode, an hour after its covered
/// interval ends, so merge maturity read from `block_time` and from
/// `end_time` disagree.
fn merge_head_block_time() -> Int {
  empty_material_header().end_time + 3_600_000
}

/// The earliest merge: `block_time + block_maturity_duration_v1`.
fn merge_maturity() -> Int {
  merge_head_block_time() + ledger_state.block_maturity_duration_v1
}

fn merge_head_input_for(
  header: ledger_state.HeaderV1,
  availability_challenge: Option<availability.ChallengeStatus>,
) -> Input {
  let datum: state_queue.Datum = linked_list.Element {
    data: linked_list.Node(
      state_queue.StateQueueNode {
        header,
        block_time: merge_head_block_time(),
        da_commitment: merge_commitment_hash,
        availability_challenge,
        proven_fraud: None,
      },
    ),
    link: None,
  }
  Input {
    output_reference: merge_out_ref(1),
    output: Output {
      address: address.from_script(merge_state_queue_policy),
      value: assets.from_lovelace(state_queue.state_queue_node_min_lovelace_v1)
        |> assets.add(
            merge_state_queue_policy,
            bytearray.concat(
              state_queue.block_asset_name_prefix,
              header_key(header),
            ),
            1,
          ),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn merge_idle_correction_lock() -> Input {
  Input {
    output_reference: merge_out_ref(2),
    output: Output {
      address: address.from_script(merge_correction_lock_script),
      value: assets.from_lovelace(2_000_000)
        |> assets.add(merge_hub_oracle_policy, correction_lock.asset_name, 1),
      datum: InlineDatum(correction_lock.Idle),
      reference_script: None,
    },
  }
}

/// Merge the head block (no L2 material, so no MMR append) into the confirmed
/// state once its maturity has elapsed, signed by the block producer.
fn run_merge_with_head_status(
  availability_challenge: Option<availability.ChallengeStatus>,
) -> Bool {
  run_merge_with_root_continuation(
    availability_challenge,
    fn(output) { output },
  )
}

fn run_merge_with_root_continuation(
  availability_challenge: Option<availability.ChallengeStatus>,
  rewrite_root: fn(Output) -> Output,
) -> Bool {
  run_merge_from(availability_challenge, rewrite_root, merge_maturity())
}

fn run_merge_from(
  availability_challenge: Option<availability.ChallengeStatus>,
  rewrite_root: fn(Output) -> Output,
  lower_bound: Int,
) -> Bool {
  let header = empty_material_header()
  let head_key = header_key(header)
  let confirmed_state = merge_confirmed_state()
  let tx = Transaction {
    ..transaction.placeholder,
    inputs: [
      Input {
        output_reference: merge_out_ref(0),
        output: merge_root_output(confirmed_state, Some(head_key)),
      },
      merge_head_input_for(header, availability_challenge),
    ],
    outputs: [
      rewrite_root(
        merge_root_output(
          ledger_state.ConfirmedState {
            header_hash: head_key,
            prev_header_hash: confirmed_state.header_hash,
            utxo_root: header.utxos_root,
            start_time: confirmed_state.start_time,
            end_time: header.end_time,
            protocol_version: header.protocol_version,
            event_blocks_count: 0,
            mmr_root: mmr.mmr_empty_root,
          },
          None,
        ),
      ),
    ],
    reference_inputs: [merge_idle_correction_lock()],
    mint: assets.from_asset(
      merge_state_queue_policy,
      bytearray.concat(state_queue.block_asset_name_prefix, head_key),
      -1,
    ),
    extra_signatories: [header.operator_vkey],
    validity_range: between(lower_bound, lower_bound + 1_000),
  }
  state_queue_validator.validate_merge_v1(
    merge_hub_oracle_policy,
    merge_correction_lock_script,
    merge_state_queue_policy,
    tx,
    head_key,
    merge_out_ref(0),
    0,
    None,
    None,
  )
}

test merge_da_gate_accepts_unchallenged_head() {
  run_merge_with_head_status(None)
}

test merge_da_gate_accepts_published_head() {
  run_merge_with_head_status(
    Some(
      availability.Published { terminal_commitment: merge_terminal_commitment },
    ),
  )
}

/// Refused by the merge DA gate: a live challenge blocks the merge.
test merge_da_gate_rejects_challenged_head() fail {
  run_merge_with_head_status(
    Some(
      availability.Challenged {
        challenge_asset_name: merge_challenge_asset_name,
      },
    ),
  )
}

const merge_probe_reference_script =
  #"f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3"

test merge_rejects_continued_root_reference_script() fail {
  run_merge_with_root_continuation(
    None,
    fn(output) {
      Output { ..output, reference_script: Some(merge_probe_reference_script) }
    },
  )
}

test merge_rejects_one_millisecond_before_block_time_maturity() fail {
  run_merge_from(None, fn(output) { output }, merge_maturity() - 1)
}

test merge_rejects_maturity_measured_from_end_time() fail {
  run_merge_from(
    None,
    fn(output) { output },
    empty_material_header().end_time + ledger_state.block_maturity_duration_v1,
  )
}

// ---------------------------------------------------------------------------
// MMR append and permissionless producer reimbursement on live merges.
// ---------------------------------------------------------------------------

fn run_live_merge(
  confirmed_state: ledger_state.ConfirmedState,
  header: ledger_state.HeaderV1,
  next_event_blocks_count: Int,
  next_mmr_root: ByteArray,
  extra_outputs: List<Output>,
  extra_signatories: List<ByteArray>,
  mmr_append_witness: Option<MmrAppendWitness>,
  producer_reimbursement_output_index: Option<Int>,
) -> Bool {
  let head_key = header_key(header)
  let root_out = merge_root_output(
    ledger_state.ConfirmedState {
      header_hash: head_key,
      prev_header_hash: confirmed_state.header_hash,
      utxo_root: header.utxos_root,
      start_time: confirmed_state.start_time,
      end_time: header.end_time,
      protocol_version: header.protocol_version,
      event_blocks_count: next_event_blocks_count,
      mmr_root: next_mmr_root,
    },
    None,
  )
  let tx = Transaction {
    ..transaction.placeholder,
    inputs: [
      Input {
        output_reference: merge_out_ref(0),
        output: merge_root_output(confirmed_state, Some(head_key)),
      },
      merge_head_input_for(header, None),
    ],
    outputs: [root_out, ..extra_outputs],
    reference_inputs: [merge_idle_correction_lock()],
    mint: assets.from_asset(
      merge_state_queue_policy,
      bytearray.concat(state_queue.block_asset_name_prefix, head_key),
      -1,
    ),
    extra_signatories,
    validity_range: between(merge_maturity(), merge_maturity() + 1_000),
  }
  state_queue_validator.validate_merge_v1(
    merge_hub_oracle_policy,
    merge_correction_lock_script,
    merge_state_queue_policy,
    tx,
    head_key,
    merge_out_ref(0),
    0,
    mmr_append_witness,
    producer_reimbursement_output_index,
  )
}

test merge_permissionless_appends_withdrawal_block_to_mmr_and_reimburses_producer() {
  let header = single_withdrawal_header()
  let witness = MmrAppendWitness {
    carry_peaks: [],
    tail_bag: mmr.mmr_empty_root,
  }
  let expected_root = mmr.mmr_append(
    0,
    mmr.mmr_empty_root,
    header.withdrawals_root,
    header.forced_transactions_root,
    witness,
  )
  let floor = state_queue.state_queue_node_min_lovelace_v1 - state_queue.merge_bounty_cap_lovelace_v1
  run_live_merge(
    merge_confirmed_state(),
    header,
    1,
    expected_root,
    [reimbursement_output(floor)],
    [other_vkey],
    Some(witness),
    Some(1),
  )
}

test merge_permissionless_rejects_untagged_reimbursement_output() fail {
  let header = single_deposit_header()
  let floor = state_queue.state_queue_node_min_lovelace_v1 - state_queue.merge_bounty_cap_lovelace_v1
  run_live_merge(
    merge_confirmed_state(),
    header,
    0,
    mmr.mmr_empty_root,
    [Output { ..reimbursement_output(floor), datum: NoDatum }],
    [other_vkey],
    None,
    Some(1),
  )
}

test merge_appends_second_event_block_with_carry_peak() {
  let first_leaf = mmr.leaf_hash(canonical_root, env.empty_merkle_tree_root)
  let first_root = mmr.mmr_append(
    0,
    mmr.mmr_empty_root,
    canonical_root,
    env.empty_merkle_tree_root,
    MmrAppendWitness { carry_peaks: [], tail_bag: mmr.mmr_empty_root },
  )
  let header = ledger_state.HeaderV1 {
    ..single_withdrawal_header(),
    withdrawals_root: second_root,
  }
  let confirmed_state = ledger_state.ConfirmedState {
    ..merge_confirmed_state(),
    event_blocks_count: 1,
    mmr_root: first_root,
  }
  let witness = MmrAppendWitness {
    carry_peaks: [first_leaf],
    tail_bag: mmr.mmr_empty_root,
  }
  let expected_root = mmr.mmr_append(
    1,
    first_root,
    header.withdrawals_root,
    header.forced_transactions_root,
    witness,
  )
  run_live_merge(
    confirmed_state,
    header,
    2,
    expected_root,
    [],
    [header.operator_vkey],
    Some(witness),
    None,
  )
}

test merge_deposit_only_block_leaves_mmr_unchanged() {
  let header = single_deposit_header()
  run_live_merge(
    merge_confirmed_state(),
    header,
    0,
    mmr.mmr_empty_root,
    [],
    [header.operator_vkey],
    None,
    None,
  )
}

test merge_rejects_unexpected_mmr_witness_for_deposit_only_block() fail {
  let header = single_deposit_header()
  run_live_merge(
    merge_confirmed_state(),
    header,
    0,
    mmr.mmr_empty_root,
    [],
    [header.operator_vkey],
    Some(MmrAppendWitness { carry_peaks: [], tail_bag: mmr.mmr_empty_root }),
    None,
  )
}

test merge_rejects_missing_mmr_witness_for_withdrawal_block() fail {
  let header = single_withdrawal_header()
  run_live_merge(
    merge_confirmed_state(),
    header,
    0,
    mmr.mmr_empty_root,
    [],
    [header.operator_vkey],
    None,
    None,
  )
}

test merge_rejects_forged_mmr_witness_for_withdrawal_block() fail {
  let header = single_withdrawal_header()
  let forged_witness = MmrAppendWitness {
    carry_peaks: [],
    tail_bag: canonical_root,
  }
  run_live_merge(
    merge_confirmed_state(),
    header,
    1,
    canonical_root,
    [],
    [header.operator_vkey],
    Some(forged_witness),
    None,
  )
}

test merge_rejects_permissionless_merge_without_producer_reimbursement() fail {
  let header = single_deposit_header()
  run_live_merge(
    merge_confirmed_state(),
    header,
    0,
    mmr.mmr_empty_root,
    [],
    [other_vkey],
    None,
    None,
  )
}
