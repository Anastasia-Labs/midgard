use aiken/builtin
use aiken/crypto
use aiken/interval.{between}
use aiken/primitive/bytearray
use aiken_design_patterns/linked_list
use cardano/address
use cardano/assets
use cardano/transaction.{
  InlineDatum, Input, Mint, Output, OutputReference, Spend, Transaction,
}
use env
use midgard/availability_challenge as availability
use midgard/common/mmr.{MmrAppendWitness}
use midgard/correction_lock
use midgard/fee_accounts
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
    total_fees: 0,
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

fn needs_entry(header: ledger_state.HeaderV1) -> Bool {
  state_queue_validator.header_needs_mmr_entry(
    header.withdrawals_root,
    header.forced_transactions_root,
  )
}

test header_needs_mmr_entry_filters_to_withdrawals_and_forced_txs() {
  and {
    needs_entry(canonical_header()),
    needs_entry(single_withdrawal_header()),
    needs_entry(single_forced_transaction_header()),
    !needs_entry(empty_material_header()),
    !needs_entry(single_l2_transaction_header()),
    !needs_entry(single_deposit_header()),
  }
}

// ---------------------------------------------------------------------------
// Merge DA gate, MMR append, and producer-priority window checks.
// ---------------------------------------------------------------------------

const merge_state_queue_policy =
  #"33333333333333333333333333333333333333333333333333333333"

const merge_hub_oracle_policy =
  #"44444444444444444444444444444444444444444444444444444444"

const merge_fee_accounts_policy =
  #"54545454545454545454545454545454545454545454545454545454"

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
      value: assets.from_lovelace(2_000_000)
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
    merge_fee_accounts_policy,
    merge_state_queue_policy,
    tx,
    #"01",
    0,
    0,
    None,
    [],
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
// MMR append and producer-priority window on live merges.
// ---------------------------------------------------------------------------

fn permissionless_merge_ready() -> Int {
  merge_maturity() + state_queue.producer_merge_priority_duration_v1
}

fn run_live_merge(
  confirmed_state: ledger_state.ConfirmedState,
  header: ledger_state.HeaderV1,
  next_event_blocks_count: Int,
  next_mmr_root: ByteArray,
  extra_signatories: List<ByteArray>,
  lower_bound: Int,
  mmr_append_witness: Option<MmrAppendWitness>,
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
    outputs: [root_out],
    reference_inputs: [merge_idle_correction_lock()],
    mint: assets.from_asset(
      merge_state_queue_policy,
      bytearray.concat(state_queue.block_asset_name_prefix, head_key),
      -1,
    ),
    extra_signatories,
    validity_range: between(lower_bound, lower_bound + 1_000),
  }
  state_queue_validator.validate_merge_v1(
    merge_hub_oracle_policy,
    merge_correction_lock_script,
    merge_fee_accounts_policy,
    merge_state_queue_policy,
    tx,
    #"01",
    0,
    0,
    mmr_append_witness,
    [],
  )
}

/// Two-sided pin: the SDK's `PRODUCER_MERGE_PRIORITY_DURATION_MS` is `300_000n`.
test producer_merge_priority_duration_is_five_minutes() {
  state_queue.producer_merge_priority_duration_v1 == 300_000
}

test merge_permissionless_appends_withdrawal_block_to_mmr_after_priority_window() {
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
  and {
    run_live_merge(
      merge_confirmed_state(),
      header,
      1,
      expected_root,
      [other_vkey],
      permissionless_merge_ready(),
      Some(witness),
    ),
    run_live_merge(
      merge_confirmed_state(),
      header,
      1,
      expected_root,
      [],
      permissionless_merge_ready(),
      Some(witness),
    ),
  }
}

test merge_permissionless_rejects_one_ms_before_priority_window_ends() fail {
  let header = single_deposit_header()
  run_live_merge(
    merge_confirmed_state(),
    header,
    0,
    mmr.mmr_empty_root,
    [other_vkey],
    permissionless_merge_ready() - 1,
    None,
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
    [header.operator_vkey],
    merge_maturity(),
    Some(witness),
  )
}

test merge_deposit_only_block_leaves_mmr_unchanged() {
  let header = single_deposit_header()
  run_live_merge(
    merge_confirmed_state(),
    header,
    0,
    mmr.mmr_empty_root,
    [header.operator_vkey],
    merge_maturity(),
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
    [header.operator_vkey],
    merge_maturity(),
    Some(MmrAppendWitness { carry_peaks: [], tail_bag: mmr.mmr_empty_root }),
  )
}

test merge_rejects_missing_mmr_witness_for_withdrawal_block() fail {
  let header = single_withdrawal_header()
  run_live_merge(
    merge_confirmed_state(),
    header,
    0,
    mmr.mmr_empty_root,
    [header.operator_vkey],
    merge_maturity(),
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
    mmr.fold_prefix_peaks(
      [mmr.leaf_hash(header.withdrawals_root, header.forced_transactions_root)],
      canonical_root,
    ),
    [header.operator_vkey],
    merge_maturity(),
    Some(forged_witness),
  )
}

// ---------------------------------------------------------------------------
// Operator L2 fee credit checks on MergeToConfirmedStateV1.
// ---------------------------------------------------------------------------

fn fee_bearing_l2_header(total_fees: Int) -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 { ..single_l2_transaction_header(), total_fees }
}

fn fee_account_input(operator: ByteArray) -> Input {
  Input {
    output_reference: merge_out_ref(9),
    output: Output {
      address: address.from_script(merge_fee_accounts_policy),
      value: assets.from_lovelace(2_000_000)
        |> assets.add(
            merge_fee_accounts_policy,
            bytearray.concat(fee_accounts.node_asset_name_prefix, operator),
            1,
          ),
      datum: InlineDatum(
        linked_list.Element {
          data: linked_list.Node(
            fee_accounts.NodeData { accrued_lovelace: 1_000_000 },
          ),
          link: None,
        },
      ),
      reference_script: None,
    },
  }
}

fn run_fee_merge(
  header: ledger_state.HeaderV1,
  extra_inputs: List<Input>,
  redeemers: List<Pair<transaction.ScriptPurpose, Data>>,
  fee_credit: Option<state_queue.FeeCreditApproach>,
) -> Bool {
  let head_key = header_key(header)
  let confirmed_state = merge_confirmed_state()
  let root_out = merge_root_output(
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
  )
  let tx = Transaction {
    ..transaction.placeholder,
    inputs: [
      Input {
        output_reference: merge_out_ref(0),
        output: merge_root_output(confirmed_state, Some(head_key)),
      },
      merge_head_input_for(header, None),
      ..extra_inputs
    ],
    outputs: [root_out],
    reference_inputs: [merge_idle_correction_lock()],
    mint: assets.from_asset(
      merge_state_queue_policy,
      bytearray.concat(state_queue.block_asset_name_prefix, head_key),
      -1,
    ),
    extra_signatories: [header.operator_vkey],
    validity_range: between(merge_maturity(), merge_maturity() + 1_000),
    redeemers,
  }
  state_queue_validator.validate_merge_v1(
    merge_hub_oracle_policy,
    merge_correction_lock_script,
    merge_fee_accounts_policy,
    merge_state_queue_policy,
    tx,
    #"01",
    0,
    0,
    None,
    when fee_credit is {
      None -> []
      Some(credit) -> [credit]
    },
  )
}

test merge_accepts_create_and_credit_fee_account_for_fee_bearing_block() {
  let header = fee_bearing_l2_header(2_500_000)
  let mint_redeemer: Data = fee_accounts.CreateAndCredit {
    operator: header.operator_vkey,
    credited_amount: 2_500_000,
    anchor_element_output_index: 1,
    inserted_node_output_index: 2,
    state_queue_mint_redeemer_index: 0,
  }
  run_fee_merge(
    header,
    [],
    [Pair(Mint(merge_fee_accounts_policy), mint_redeemer)],
    Some(
      state_queue.CreateAndCreditFeeAccount {
        fee_accounts_mint_redeemer_index: 0,
      },
    ),
  )
}

test merge_accepts_credit_existing_fee_account_for_fee_bearing_block() {
  let header = fee_bearing_l2_header(2_500_000)
  let fee_in = fee_account_input(header.operator_vkey)
  let spend_redeemer: Data = fee_accounts.CreditFees {
    credited_amount: 2_500_000,
    fee_account_output_index: 1,
    state_queue_mint_redeemer_index: 0,
  }
  run_fee_merge(
    header,
    [fee_in],
    [Pair(Spend(fee_in.output_reference), spend_redeemer)],
    Some(
      state_queue.CreditExistingFeeAccount {
        fee_account_input_index: 2,
        fee_account_redeemer_index: 0,
      },
    ),
  )
}

test merge_rejects_missing_fee_credit_when_total_fees_positive() fail {
  let header = fee_bearing_l2_header(2_500_000)
  run_fee_merge(header, [], [], None)
}

test merge_rejects_fee_credit_when_total_fees_zero() fail {
  let header = fee_bearing_l2_header(0)
  let mint_redeemer: Data = fee_accounts.CreateAndCredit {
    operator: header.operator_vkey,
    credited_amount: 0,
    anchor_element_output_index: 1,
    inserted_node_output_index: 2,
    state_queue_mint_redeemer_index: 0,
  }
  run_fee_merge(
    header,
    [],
    [Pair(Mint(merge_fee_accounts_policy), mint_redeemer)],
    Some(
      state_queue.CreateAndCreditFeeAccount {
        fee_accounts_mint_redeemer_index: 0,
      },
    ),
  )
}

test merge_rejects_create_and_credit_amount_mismatch() fail {
  let header = fee_bearing_l2_header(2_500_000)
  let mint_redeemer: Data = fee_accounts.CreateAndCredit {
    operator: header.operator_vkey,
    credited_amount: 2_499_999,
    anchor_element_output_index: 1,
    inserted_node_output_index: 2,
    state_queue_mint_redeemer_index: 0,
  }
  run_fee_merge(
    header,
    [],
    [Pair(Mint(merge_fee_accounts_policy), mint_redeemer)],
    Some(
      state_queue.CreateAndCreditFeeAccount {
        fee_accounts_mint_redeemer_index: 0,
      },
    ),
  )
}

test merge_rejects_create_and_credit_operator_mismatch() fail {
  let header = fee_bearing_l2_header(2_500_000)
  let mint_redeemer: Data = fee_accounts.CreateAndCredit {
    operator: other_vkey,
    credited_amount: 2_500_000,
    anchor_element_output_index: 1,
    inserted_node_output_index: 2,
    state_queue_mint_redeemer_index: 0,
  }
  run_fee_merge(
    header,
    [],
    [Pair(Mint(merge_fee_accounts_policy), mint_redeemer)],
    Some(
      state_queue.CreateAndCreditFeeAccount {
        fee_accounts_mint_redeemer_index: 0,
      },
    ),
  )
}

test merge_rejects_create_and_credit_wrong_mint_redeemer_constructor() fail {
  let header = fee_bearing_l2_header(2_500_000)
  let wrong_redeemer: Data = fee_accounts.CloseEmptyAccount {
    anchor_element_input_outref: merge_out_ref(0),
    anchor_element_output_index: 1,
  }
  run_fee_merge(
    header,
    [],
    [Pair(Mint(merge_fee_accounts_policy), wrong_redeemer)],
    Some(
      state_queue.CreateAndCreditFeeAccount {
        fee_accounts_mint_redeemer_index: 0,
      },
    ),
  )
}

test merge_rejects_credit_existing_wrong_operator_nft() fail {
  let header = fee_bearing_l2_header(2_500_000)
  let fee_in = fee_account_input(other_vkey)
  let spend_redeemer: Data = fee_accounts.CreditFees {
    credited_amount: 2_500_000,
    fee_account_output_index: 1,
    state_queue_mint_redeemer_index: 0,
  }
  run_fee_merge(
    header,
    [fee_in],
    [Pair(Spend(fee_in.output_reference), spend_redeemer)],
    Some(
      state_queue.CreditExistingFeeAccount {
        fee_account_input_index: 2,
        fee_account_redeemer_index: 0,
      },
    ),
  )
}

test merge_rejects_credit_existing_non_fee_accounts_utxo_bypass() fail {
  let header = fee_bearing_l2_header(2_500_000)
  let fake_in = Input {
    output_reference: merge_out_ref(77),
    output: Output {
      address: address.from_script(merge_fee_accounts_policy),
      value: assets.from_lovelace(2_000_000),
      datum: transaction.NoDatum,
      reference_script: None,
    },
  }
  let spend_redeemer: Data = fee_accounts.CreditFees {
    credited_amount: 2_500_000,
    fee_account_output_index: 1,
    state_queue_mint_redeemer_index: 0,
  }
  run_fee_merge(
    header,
    [fake_in],
    [Pair(Spend(fake_in.output_reference), spend_redeemer)],
    Some(
      state_queue.CreditExistingFeeAccount {
        fee_account_input_index: 2,
        fee_account_redeemer_index: 0,
      },
    ),
  )
}

test merge_rejects_credit_existing_wrong_spend_redeemer_constructor() fail {
  let header = fee_bearing_l2_header(2_500_000)
  let fee_in = fee_account_input(header.operator_vkey)
  let wrong_redeemer: Data = fee_accounts.ListStateTransition
  run_fee_merge(
    header,
    [fee_in],
    [Pair(Spend(fee_in.output_reference), wrong_redeemer)],
    Some(
      state_queue.CreditExistingFeeAccount {
        fee_account_input_index: 2,
        fee_account_redeemer_index: 0,
      },
    ),
  )
}

test merge_rejects_credit_existing_amount_mismatch() fail {
  let header = fee_bearing_l2_header(2_500_000)
  let fee_in = fee_account_input(header.operator_vkey)
  let spend_redeemer: Data = fee_accounts.CreditFees {
    credited_amount: 2_500_001,
    fee_account_output_index: 1,
    state_queue_mint_redeemer_index: 0,
  }
  run_fee_merge(
    header,
    [fee_in],
    [Pair(Spend(fee_in.output_reference), spend_redeemer)],
    Some(
      state_queue.CreditExistingFeeAccount {
        fee_account_input_index: 2,
        fee_account_redeemer_index: 0,
      },
    ),
  )
}

/// Ledger inputs are deliberately in reverse queue order. The second
/// producer must separately authorize its priority window and get its own
/// credit. Keep a live suffix to exercise the continued root link.
fn merge_two(
  second: state_queue.StateQueueNode,
  indices: ByteArray,
  signers: List<ByteArray>,
  credit_b: Int,
  extra_inputs: List<Input>,
  rewrite_mint: fn(assets.Value) -> assets.Value,
) -> Bool {
  let first = fee_bearing_l2_header(12)
  let a = header_key(first)
  let b = header_key(second.header)
  let head = merge_head_input_for(first, None)
  let next = merge_head_input_for(second.header, None)
  expect InlineDatum(head_raw) = head.output.datum
  expect datum: state_queue.Datum = head_raw
  let head_data: state_queue.Datum = linked_list.Element {
    ..datum,
    link: Some(b),
  }
  let next_data: state_queue.Datum = linked_list.Element {
    data: linked_list.Node(second),
    link: Some(merge_confirmed_header_hash),
  }
  let account_a = fee_account_input(first.operator_vkey)
  let account_b = Input {
    ..fee_account_input(other_vkey),
    output_reference: merge_out_ref(10),
  }
  let credit = fn(amount) {
    let raw: Data = fee_accounts.CreditFees {
      credited_amount: amount,
      fee_account_output_index: 1,
      state_queue_mint_redeemer_index: 0,
    }
    raw
  }
  let tx = Transaction {
    ..transaction.placeholder,
    inputs: [
      Input {
        output_reference: merge_out_ref(0),
        output: Output { ..next.output, datum: InlineDatum(next_data) },
      },
      Input {
        ..head,
        output: Output { ..head.output, datum: InlineDatum(head_data) },
      },
      Input {
        output_reference: merge_out_ref(3),
        output: merge_root_output(merge_confirmed_state(), Some(a)),
      },
      account_a,
      account_b,
      ..extra_inputs
    ],
    outputs: [
      merge_root_output(
        ledger_state.ConfirmedState {
          ..merge_confirmed_state(),
          header_hash: b,
          prev_header_hash: a,
          utxo_root: second.header.utxos_root,
          end_time: second.header.end_time,
        },
        Some(merge_confirmed_header_hash),
      ),
    ],
    reference_inputs: [merge_idle_correction_lock()],
    mint: assets.from_asset(
      merge_state_queue_policy,
      bytearray.concat(state_queue.block_asset_name_prefix, a),
      -1,
    )
      |> assets.add(
          merge_state_queue_policy,
          bytearray.concat(state_queue.block_asset_name_prefix, b),
          -1,
        )
      |> rewrite_mint,
    extra_signatories: signers,
    validity_range: between(merge_maturity(), merge_maturity() + 1_000),
    redeemers: [
      Pair(Spend(account_a.output_reference), credit(12)),
      Pair(Spend(account_b.output_reference), credit(credit_b)),
    ],
  }
  state_queue_validator.validate_merge_v1(
    merge_hub_oracle_policy,
    merge_correction_lock_script,
    merge_fee_accounts_policy,
    merge_state_queue_policy,
    tx,
    indices,
    2,
    0,
    None,
    [
      state_queue.CreditExistingFeeAccount {
        fee_account_input_index: 3,
        fee_account_redeemer_index: 0,
      },
      state_queue.CreditExistingFeeAccount {
        fee_account_input_index: 4,
        fee_account_redeemer_index: 1,
      },
    ],
  )
}

fn second_producer_node() -> state_queue.StateQueueNode {
  state_queue.StateQueueNode {
    header: ledger_state.HeaderV1 {
      ..fee_bearing_l2_header(17),
      operator_vkey: other_vkey,
      prev_header_hash: header_key(fee_bearing_l2_header(12)),
      start_time: 2_000,
      end_time: 3_000,
      utxos_root: second_root,
    },
    block_time: merge_head_block_time(),
    da_commitment: merge_commitment_hash,
    availability_challenge: None,
    proven_fraud: None,
  }
}

const both_producers = [canonical_header_key, other_vkey]

test batch_credits_two_producers_and_preserves_suffix() {
  merge_two(
    second_producer_node(),
    #"0100",
    both_producers,
    17,
    [],
    fn(v) { v },
  )
}

test batch_requires_each_priority_signature() fail {
  merge_two(
    second_producer_node(),
    #"0100",
    [canonical_header_key],
    17,
    [],
    fn(v) { v },
  )
}

test batch_refuses_undercredit() fail {
  merge_two(
    second_producer_node(),
    #"0100",
    both_producers,
    16,
    [],
    fn(v) { v },
  )
}

test batch_refuses_repeated_index() fail {
  merge_two(
    second_producer_node(),
    #"0101",
    both_producers,
    17,
    [],
    fn(v) { v },
  )
}

test batch_refuses_challenged_successor() fail {
  let second = state_queue.StateQueueNode {
    ..second_producer_node(),
    availability_challenge: Some(
      availability.Challenged {
        challenge_asset_name: merge_challenge_asset_name,
      },
    ),
  }
  merge_two(second, #"0100", both_producers, 17, [], fn(v) { v })
}

test batch_refuses_marked_successor() fail {
  let second = state_queue.StateQueueNode {
    ..second_producer_node(),
    proven_fraud: Some(merge_challenge_asset_name),
  }
  merge_two(second, #"0100", both_producers, 17, [], fn(v) { v })
}

test batch_refuses_immature_successor() fail {
  let second = state_queue.StateQueueNode {
    ..second_producer_node(),
    block_time: merge_head_block_time() + 1,
  }
  merge_two(second, #"0100", both_producers, 17, [], fn(v) { v })
}

test batch_refuses_unaccounted_node() fail {
  let extra = Input {
    ..merge_head_input_for(single_deposit_header(), None),
    output_reference: merge_out_ref(11),
  }
  merge_two(
    second_producer_node(),
    #"0100",
    both_producers,
    17,
    [extra],
    fn(v) { v },
  )
}

test batch_refuses_extra_mint() fail {
  merge_two(
    second_producer_node(),
    #"0100",
    both_producers,
    17,
    [],
    fn(v) { assets.add(v, merge_state_queue_policy, "extra", 1) },
  )
}

test batch_refuses_wrong_burn_quantity() fail {
  merge_two(
    second_producer_node(),
    #"0100",
    both_producers,
    17,
    [],
    fn(v) {
      assets.add(
        v,
        merge_state_queue_policy,
        bytearray.concat(
          state_queue.block_asset_name_prefix,
          header_key(second_producer_node().header),
        ),
        -1,
      )
    },
  )
}
