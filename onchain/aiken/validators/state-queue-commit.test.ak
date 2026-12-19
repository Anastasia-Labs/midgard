//// Full-transaction fixtures for the state-queue `CommitBlockHeader` arm
//// (`state_queue.validate_commit_block_header_v1`).
////
//// Each honest fixture is one complete, internally consistent commit
//// transaction. Every index the commit arm reads lives in the
//// `CommitBlockHeader` mint redeemer carried in `tx.redeemers`, so a fixture is
//// just a `Transaction`: `validates_commit` recovers the indices from that
//// redeemer and calls the arm directly, and `commit_is_accepted` also runs the
//// state-queue mint policy, the commit yield (rewarding) validator and the
//// state-queue spending validator over the same transaction.
////
//// Three honest shapes:
//// - root anchor: the queue is empty and the spent anchor is the
////   confirmed-state root;
//// - node anchor: a one-node queue whose tail is also the head;
//// - deep queue: a two-node queue whose head is authenticated by a separate
////   reference input.
////
//// Layout shared by every shape:
//// - inputs: [0] spent anchor;
//// - reference inputs: [0] commit yield script, [1] scheduler, [2] Idle
////   correction lock, [3] active-operator node;
//// - outputs: [0] continued anchor, [1] new block node, all with
////   `reference_script: None`;
//// - redeemers: [0] state-queue mint `CommitBlockHeader`, [1] anchor spend
////   `LinkedListMutation`, [2] DA verifier withdrawal, [3] commit yield
////   withdrawal.

use aiken/builtin
use aiken/collection/list
use aiken/crypto.{ScriptHash}
use aiken/interval.{between}
use aiken/primitive/bytearray
use aiken_design_patterns/linked_list
use cardano/address.{Address, Script}
use cardano/assets
use cardano/transaction.{
  InlineDatum, Input, Mint, Output, OutputReference, Spend, Transaction,
  Withdraw,
}
use env
use midgard/availability_challenge as availability
use midgard/common/utils
use midgard/correction_lock
use midgard/da_verifier
use midgard/hub_oracle as hub
use midgard/ledger_state.{
  ConfirmedState, HeaderV1, genesis_confirmed_state_v1, protocol_version_v1,
}
use midgard/operator_directory/active_operators
use midgard/scheduler
use midgard/script_context_v1.{L1SlotConfigV1}
use midgard/state_queue.{CommitBlockHeader, InitV1, MintRedeemer}
use midgard/state_queue_yield
use state_queue as state_queue_validator
use state_queue_yields

// ## Deployment identities

const state_queue_policy =
  #"a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1"

const state_queue_spend_script =
  #"a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2"

const hub_oracle_policy =
  #"a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3"

const correction_lock_script =
  #"a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4"

const active_operators_policy =
  #"a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5"

const scheduler_policy =
  #"a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7"

const fraud_proof_policy =
  #"a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8a8"

const da_verifier_script =
  #"b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1b1"

const availability_policy =
  #"b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2b2"

const reference_script_auth_policy =
  #"b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3"

const commit_yield_script =
  #"b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4"

/// The commit yield's L1 slot config: one-second slots, with slot `s`
/// starting at `1 + 1_000 * s`, so slot `s` ends at `1_000 * (s + 1)`.
const test_slot_config =
  L1SlotConfigV1 { zero_time: 1, zero_slot: 0, slot_length: 1_000 }

/// The slot whose last millisecond is `block_time` under `test_slot_config`
/// (R3). Every fixture commit time is a whole second.
fn slot_ending_at(block_time: Int) -> Int {
  block_time / 1_000 - 1
}

// ## Fixture values

/// The operator committing the new block.
const operator = #"c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1"

/// The operator that committed the blocks already queued.
const earlier_operator =
  #"c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2"

const confirmed_header_hash =
  #"d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1d1"

const confirmed_prev_header_hash =
  #"d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2"

const confirmed_utxo_root =
  #"e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1"

const head_utxo_root =
  #"e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2"

const tail_utxo_root =
  #"e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3"

const new_utxo_root =
  #"e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4e4"

/// The deposit, transition-trace and event-to-step root of a one-deposit block.
const one_deposit_root =
  #"d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5d5"

const attested_commitment_hash =
  #"f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1"

const challenge_asset_name =
  #"44414348f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2"

/// A script hash attached to outputs to probe the `reference_script` pins.
const probe_reference_script: ScriptHash =
  #"f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3"

const inputs_transaction_id =
  #"0101010101010101010101010101010101010101010101010101010101010101"

const reference_inputs_transaction_id =
  #"0202020202020202020202020202020202020202020202020202020202020202"

const element_lovelace = 2_000_000

/// Fixed positions of the shared layout (see the module header).
const anchor_input_index = 0

const yield_ref_input_index = 0

const scheduler_ref_input_index = 1

const active_operator_ref_input_index = 3

const continued_anchor_output_index = 0

const new_block_output_index = 1

// ## Primitive builders

fn state_queue_address() -> Address {
  address.from_script(state_queue_spend_script)
}

fn out_ref(transaction_id: ByteArray, output_index: Int) -> OutputReference {
  OutputReference { transaction_id, output_index }
}

fn header_hash(header: HeaderV1) -> ByteArray {
  crypto.blake2b_224(builtin.serialise_data(header))
}

fn node_asset_name(key: ByteArray) -> ByteArray {
  bytearray.concat(state_queue.block_asset_name_prefix, key)
}

/// A one-deposit V1 block, valid under `header_v1_is_valid` and the commit's
/// event-count rule.
fn block_header(
  block_operator: ByteArray,
  prev_header_hash: ByteArray,
  prev_utxos_root: ByteArray,
  utxos_root: ByteArray,
  start_time: Int,
  end_time: Int,
) -> HeaderV1 {
  HeaderV1 {
    prev_utxos_root,
    utxos_root,
    withdrawals_root: env.empty_merkle_tree_root,
    forced_transactions_root: env.empty_merkle_tree_root,
    transactions_root: env.empty_merkle_tree_root,
    deposits_root: one_deposit_root,
    transition_trace_root: one_deposit_root,
    event_to_step_root: one_deposit_root,
    validation_traces_root: env.empty_merkle_tree_root,
    withdrawal_count: 0,
    forced_transaction_count: 0,
    l2_transaction_count: 0,
    deposit_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
    validation_trace_count: 0,
    start_time,
    end_time,
    block_slot: slot_ending_at(end_time),
    expected_network_id: 0,
    min_fee_a: 0,
    min_fee_b: 0,
    total_fees: 0,
    prev_header_hash,
    operator_vkey: block_operator,
    protocol_version: protocol_version_v1,
  }
}

/// An ordinary (non-genesis) confirmed state ending at 1_000.
fn confirmed_state() -> ConfirmedState {
  ConfirmedState {
    header_hash: confirmed_header_hash,
    prev_header_hash: confirmed_prev_header_hash,
    utxo_root: confirmed_utxo_root,
    start_time: 0,
    end_time: 1_000,
    protocol_version: protocol_version_v1,
    event_blocks_count: 0,
    mmr_root: #"0000000000000000000000000000000000000000000000000000000000000000",
  }
}

fn root_output(link: Option<ByteArray>) -> Output {
  let datum: state_queue.Datum = linked_list.Element {
    data: linked_list.Root(confirmed_state()),
    link,
  }
  Output {
    address: state_queue_address(),
    value: assets.from_lovelace(element_lovelace)
      |> assets.add(
          state_queue_policy,
          state_queue.confirmed_state_asset_name,
          1,
        ),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

/// A node committed in normal mode: its commit time is its header's end.
fn node_output(
  header: HeaderV1,
  availability_challenge: Option<availability.ChallengeStatus>,
  link: Option<ByteArray>,
) -> Output {
  node_output_at(header, header.end_time, availability_challenge, link)
}

fn node_output_at(
  header: HeaderV1,
  block_time: Int,
  availability_challenge: Option<availability.ChallengeStatus>,
  link: Option<ByteArray>,
) -> Output {
  let datum: state_queue.Datum = linked_list.Element {
    data: linked_list.Node(
      state_queue.StateQueueNode {
        header,
        block_time,
        da_commitment: attested_commitment_hash,
        availability_challenge,
        proven_fraud: None,
      },
    ),
    link,
  }
  Output {
    address: state_queue_address(),
    value: assets.from_lovelace(element_lovelace)
      |> assets.add(state_queue_policy, node_asset_name(header_hash(header)), 1),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

/// Same element, relinked. The commit arm requires the continued anchor to
/// keep its address, NFT and data, and to point at the new node.
fn relink(element: Output, link: Option<ByteArray>) -> Output {
  expect InlineDatum(datum_data) = element.datum
  expect linked_list.Element { data, .. }: state_queue.Datum = datum_data
  let relinked: state_queue.Datum = linked_list.Element { data, link }
  Output { ..element, datum: InlineDatum(relinked) }
}

fn active_operator_reference_input(active_operator: ByteArray) -> Input {
  let datum: active_operators.Datum = linked_list.Element {
    data: linked_list.Node(active_operators.NodeData { inactivity_strikes: 0 }),
    link: None,
  }
  Input {
    output_reference: out_ref(
      reference_inputs_transaction_id,
      active_operator_ref_input_index,
    ),
    output: Output {
      address: address.from_script(active_operators_policy),
      value: assets.from_lovelace(element_lovelace)
        |> assets.add(
            active_operators_policy,
            bytearray.concat(
              active_operators.node_asset_name_prefix,
              active_operator,
            ),
            1,
          ),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn commit_yield_reference_input() -> Input {
  Input {
    output_reference: out_ref(reference_inputs_transaction_id, 0),
    output: Output {
      address: address.from_script(reference_script_auth_policy),
      value: assets.from_lovelace(element_lovelace)
        |> assets.add(
            reference_script_auth_policy,
            state_queue_yield.commit_role,
            1,
          ),
      datum: transaction.NoDatum,
      reference_script: Some(commit_yield_script),
    },
  }
}

fn scheduler_reference_input(scheduled_operator: ByteArray) -> Input {
  let datum: scheduler.SchedDatum = scheduler.ActiveOperator {
    operator: scheduled_operator,
    start_time: 0,
  }
  Input {
    output_reference: out_ref(reference_inputs_transaction_id, 1),
    output: Output {
      address: address.from_script(scheduler_policy),
      value: assets.from_lovelace(element_lovelace)
        |> assets.add(scheduler_policy, scheduler.asset_name, 1),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn idle_correction_lock_reference_input() -> Input {
  Input {
    output_reference: out_ref(reference_inputs_transaction_id, 2),
    output: Output {
      address: address.from_script(correction_lock_script),
      value: assets.from_lovelace(element_lovelace)
        |> assets.add(hub_oracle_policy, correction_lock.asset_name, 1),
      datum: InlineDatum(correction_lock.Idle),
      reference_script: None,
    },
  }
}

// ## Commit transaction assembly

/// Assemble one commit transaction in the shared layout. `anchor` is the
/// spent terminal element (the root or the tail node).
/// The commit is in normal mode: its commit time is the new header's end.
fn commit_transaction(anchor: Output, new_header: HeaderV1) -> Transaction {
  commit_transaction_at(anchor, new_header, new_header.end_time)
}

/// `commit_transaction` with the new node's `block_time` given. The
/// validity range's inclusive upper bound is `block_time` (R1).
fn commit_transaction_at(
  anchor: Output,
  new_header: HeaderV1,
  block_time: Int,
) -> Transaction {
  append_transaction(anchor, [new_header], block_time)
}

fn append_transaction(
  anchor: Output,
  headers: List<HeaderV1>,
  block_time: Int,
) -> Transaction {
  let keys = list.map(headers, header_hash)
  let anchor_input = Input {
    output_reference: out_ref(inputs_transaction_id, anchor_input_index),
    output: anchor,
  }
  let commit_redeemer: Data = CommitBlockHeader {
    yield_to_ref_input_index: yield_ref_input_index,
    new_block_output_index,
    continued_latest_block_output_index: continued_anchor_output_index,
    operator,
    scheduler_ref_input_index,
    active_operator_ref_input_index,
  }
  let anchor_spend_redeemer: Data = state_queue.LinkedListMutation
  let yield_redeemer: Data = state_queue.YieldStateQueueV1
  let da_verifier_redeemer: Data = list.map(
    keys,
    fn(key) {
      da_verifier.DaVerifierRedeemer {
        header_hash: key,
        da_commitment: attested_commitment_hash,
        proof: 0,
      }
    },
  )
  let children = list.indexed_map(
    headers,
    fn(i, header) {
      node_output_at(header, block_time, None, list.at(keys, i + 1))
    },
  )
  Transaction {
    ..transaction.placeholder,
    inputs: [anchor_input],
    reference_inputs: [
      commit_yield_reference_input(),
      scheduler_reference_input(operator),
      idle_correction_lock_reference_input(),
      active_operator_reference_input(operator),
    ],
    outputs: [relink(anchor, list.head(keys)), ..children],
    mint: list.foldl(
      keys,
      assets.zero,
      fn(key, mint) {
        assets.add(mint, state_queue_policy, node_asset_name(key), 1)
      },
    ),
    withdrawals: [
      Pair(Script(da_verifier_script), 0),
      Pair(Script(commit_yield_script), 0),
    ],
    // The commit binds `block_time` to the inclusive upper bound.
    validity_range: between(block_time - 500, block_time),
    extra_signatories: [operator],
    redeemers: [
      Pair(Mint(state_queue_policy), commit_redeemer),
      Pair(Spend(anchor_input.output_reference), anchor_spend_redeemer),
      Pair(Withdraw(Script(da_verifier_script)), da_verifier_redeemer),
      Pair(Withdraw(Script(commit_yield_script)), yield_redeemer),
    ],
  }
}

/// Empty queue: the spent anchor is the confirmed-state root (link `None`).
/// The new header carries over the confirmed state
/// (`commit_block_header_carries_confirmed_state_v1`); both optional queue
/// references are `None`.
fn honest_root_anchor_commit() -> Transaction {
  let confirmed = confirmed_state()
  commit_transaction(
    root_output(None),
    block_header(
      operator,
      confirmed.header_hash,
      confirmed.utxo_root,
      new_utxo_root,
      confirmed.end_time,
      2_000,
    ),
  )
}

/// The first queued block, committed by `earlier_operator` on top of the
/// confirmed state.
fn head_header() -> HeaderV1 {
  let confirmed = confirmed_state()
  block_header(
    earlier_operator,
    confirmed.header_hash,
    confirmed.utxo_root,
    head_utxo_root,
    confirmed.end_time,
    2_000,
  )
}

/// The second queued block, on top of `head_header`.
fn tail_header() -> HeaderV1 {
  let head = head_header()
  block_header(
    earlier_operator,
    header_hash(head),
    head.utxos_root,
    tail_utxo_root,
    head.end_time,
    3_000,
  )
}

/// The new block appended after `anchor`, carrying it over exactly
/// (`commit_block_header_carries_previous_block_v1`).
fn header_after(anchor: HeaderV1) -> HeaderV1 {
  block_header(
    operator,
    header_hash(anchor),
    anchor.utxos_root,
    new_utxo_root,
    anchor.end_time,
    anchor.end_time + 1_000,
  )
}

/// One-node queue with the given head status: the spent tail is the head.
fn node_anchor_commit_with_head_status(
  head_status: Option<availability.ChallengeStatus>,
) -> Transaction {
  let head = head_header()
  commit_transaction(node_output(head, head_status, None), header_after(head))
}

/// One-node queue whose unchallenged head is the spent tail.
fn honest_node_anchor_commit() -> Transaction {
  node_anchor_commit_with_head_status(None)
}

/// Two-node queue: root -> unchallenged head -> unchallenged tail. The spent
/// anchor is the tail; neither root nor head is referenced, so tail commits
/// and head merges execute concurrently in the same L1 block.
fn honest_deep_queue_commit() -> Transaction {
  let tail = tail_header()
  commit_transaction(node_output(tail, None, None), header_after(tail))
}

// ## Mutators for later negatives

/// Rewrite the output at `index` and leave every other field alone.
fn with_output_at(
  tx: Transaction,
  index: Int,
  rewrite: fn(Output) -> Output,
) -> Transaction {
  Transaction {
    ..tx,
    outputs: list.indexed_map(
      tx.outputs,
      fn(i, output) {
        if i == index {
          rewrite(output)
        } else {
          output
        }
      },
    ),
  }
}

/// Attach `script_hash` as the new block node's reference script.
fn with_new_node_reference_script(
  tx: Transaction,
  script_hash: ScriptHash,
) -> Transaction {
  with_output_at(
    tx,
    new_block_output_index,
    fn(output) { Output { ..output, reference_script: Some(script_hash) } },
  )
}

/// Attach `script_hash` as the continued anchor's (root or tail) reference
/// script.
fn with_anchor_reference_script(
  tx: Transaction,
  script_hash: ScriptHash,
) -> Transaction {
  with_output_at(
    tx,
    continued_anchor_output_index,
    fn(output) { Output { ..output, reference_script: Some(script_hash) } },
  )
}

fn without_operator_signature(tx: Transaction) -> Transaction {
  Transaction { ..tx, extra_signatories: [] }
}

// ## Script entry points

/// The `CommitBlockHeader` redeemer the fixture carries for the state-queue
/// mint policy.
fn commit_redeemer_of(tx: Transaction) -> MintRedeemer {
  expect redeemer: MintRedeemer = utils.get_unique_mint_redeemer(
    tx.redeemers,
    state_queue_policy,
  )
  redeemer
}

/// The commit arm itself, with the indices taken from the fixture's redeemer.
fn validates_commit(tx: Transaction) -> Bool {
  expect
      CommitBlockHeader {
        new_block_output_index,
        continued_latest_block_output_index,
        operator,
        scheduler_ref_input_index,
        active_operator_ref_input_index,
        ..
      }
    = commit_redeemer_of(tx)
  state_queue_validator.validate_commit_block_header_v1(
    hub_oracle_policy,
    correction_lock_script,
    active_operators_policy,
    scheduler_policy,
    da_verifier_script,
    state_queue_policy,
    tx,
    new_block_output_index,
    continued_latest_block_output_index,
    operator,
    scheduler_ref_input_index,
    active_operator_ref_input_index,
    test_slot_config,
  )
}

/// The deployed route: the commit yield (rewarding) validator, which reads
/// the unique state-queue mint redeemer from `tx.redeemers`.
fn commit_yield_accepts(tx: Transaction) -> Bool {
  state_queue_yields.commit.withdraw(
    state_queue_policy,
    hub_oracle_policy,
    correction_lock_script,
    active_operators_policy,
    scheduler_policy,
    da_verifier_script,
    test_slot_config,
    state_queue.YieldStateQueueV1,
    Script(commit_yield_script),
    tx,
  )
}

/// The state-queue mint policy, which delegates the commit to the
/// authenticated zero-valued yield withdrawal.
fn state_queue_mint_accepts(tx: Transaction) -> Bool {
  state_queue_validator.mint.mint(
    hub_oracle_policy,
    correction_lock_script,
    reference_script_auth_policy,
    commit_redeemer_of(tx),
    state_queue_policy,
    tx,
  )
}

/// The state-queue spending validator on the spent anchor.
fn anchor_spend_accepts(tx: Transaction) -> Bool {
  expect Some(anchor_input) = list.at(tx.inputs, anchor_input_index)
  expect InlineDatum(anchor_datum) = anchor_input.output.datum
  state_queue_validator.spend.spend(
    state_queue_policy,
    Some(availability_policy),
    fraud_proof_policy,
    Some(anchor_datum),
    state_queue.LinkedListMutation,
    anchor_input.output_reference,
    tx,
  )
}

/// Every state-queue script the commit transaction runs accepts it.
fn commit_is_accepted(tx: Transaction) -> Bool {
  and {
    validates_commit(tx),
    commit_yield_accepts(tx),
    state_queue_mint_accepts(tx),
    anchor_spend_accepts(tx),
  }
}

// ## Honest controls

test state_queue_commit_accepts_honest_root_anchor_append() {
  commit_is_accepted(honest_root_anchor_commit())
}

test state_queue_commit_accepts_honest_node_anchor_append() {
  commit_is_accepted(honest_node_anchor_commit())
}

test state_queue_commit_accepts_honest_deep_queue_append() {
  commit_is_accepted(honest_deep_queue_commit())
}

// The first child carries a deposit. All continuations carry one normal
// transaction, reusing the slot and covering the empty event interval.
fn first_child() -> HeaderV1 {
  block_header(
    operator,
    confirmed_header_hash,
    confirmed_utxo_root,
    new_utxo_root,
    1_000,
    2_000,
  )
}

fn continuation(previous: HeaderV1) -> HeaderV1 {
  HeaderV1 {
    ..l2_block_header_with_fees(0),
    prev_header_hash: header_hash(previous),
    prev_utxos_root: previous.utxos_root,
    start_time: previous.end_time,
  }
}

fn four_children() -> List<HeaderV1> {
  let a = first_child()
  let b = continuation(a)
  let c = continuation(b)
  [a, b, c, continuation(c)]
}

fn append_children(count: Int) -> List<HeaderV1> {
  let first = first_child()
  list.reverse(
    list.foldl(
      list.range(2, count),
      [first],
      fn(_, acc) {
        expect [last, ..] = acc
        [continuation(last), ..acc]
      },
    ),
  )
}

test state_queue_commit_appends_twenty_linked_nodes_at_one_slot() {
  commit_is_accepted(
    append_transaction(root_output(None), append_children(20), 2_000),
  )
}

test state_queue_commit_refuses_a_twenty_first_node() fail {
  validates_commit(
    append_transaction(root_output(None), append_children(21), 2_000),
  )
}

test state_queue_commit_refuses_an_empty_append() fail {
  validates_commit(append_transaction(root_output(None), [], 2_000))
}

test state_queue_commit_refuses_a_continuation_with_user_events() fail {
  let a = first_child()
  let b = block_header(
    operator,
    header_hash(a),
    a.utxos_root,
    new_utxo_root,
    2_000,
    2_000,
  )
  validates_commit(append_transaction(root_output(None), [a, b], 2_000))
}

test state_queue_commit_refuses_a_continuation_after_a_catch_up_slice() fail {
  let a = HeaderV1 { ..first_child(), end_time: 1_500 }
  validates_commit(
    append_transaction(root_output(None), [a, continuation(a)], 2_000),
  )
}

test state_queue_commit_refuses_a_continuation_at_another_slot() fail {
  let a = first_child()
  let b = HeaderV1 { ..continuation(a), block_slot: a.block_slot + 1 }
  validates_commit(append_transaction(root_output(None), [a, b], 2_000))
}

test state_queue_commit_refuses_a_continuation_with_a_different_operator() fail {
  let a = first_child()
  let b = HeaderV1 { ..continuation(a), operator_vkey: earlier_operator }
  validates_commit(append_transaction(root_output(None), [a, b], 2_000))
}

test state_queue_commit_refuses_a_continuation_with_a_different_parent() fail {
  let a = first_child()
  let b = HeaderV1 {
    ..continuation(a),
    prev_header_hash: confirmed_header_hash,
  }
  validates_commit(append_transaction(root_output(None), [a, b], 2_000))
}

test state_queue_commit_refuses_a_disconnected_child() fail {
  let tx = append_transaction(root_output(None), four_children(), 2_000)
  validates_commit(with_output_at(tx, 2, fn(output) { relink(output, None) }))
}

test state_queue_commit_refuses_an_extra_mint() fail {
  let tx = append_transaction(root_output(None), four_children(), 2_000)
  validates_commit(
    Transaction {
      ..tx,
      mint: assets.add(
        tx.mint,
        state_queue_policy,
        node_asset_name(unrelated_key),
        1,
      ),
    },
  )
}

fn validate_changed_proofs(
  change: fn(List<da_verifier.DaVerifierRedeemer>) ->
    List<da_verifier.DaVerifierRedeemer>,
) -> Bool {
  let tx = append_transaction(root_output(None), four_children(), 2_000)
  validates_commit(
    Transaction {
      ..tx,
      redeemers: list.map(
        tx.redeemers,
        fn(pair) {
          if pair.1st == Withdraw(Script(da_verifier_script)) {
            expect proofs: List<da_verifier.DaVerifierRedeemer> = pair.2nd
            let changed: Data = change(proofs)
            Pair(pair.1st, changed)
          } else {
            pair
          }
        },
      ),
    },
  )
}

test state_queue_commit_refuses_a_missing_terminal_proof() fail {
  validate_changed_proofs(fn(proofs) { list.take(proofs, 3) })
}

/// The fixture commitments are equal. Only the header identities differ.
test state_queue_commit_refuses_reordered_proofs() fail {
  validate_changed_proofs(list.reverse)
}

// ## Sanity negatives (the fixtures are not vacuous)

/// Refused by the commit arm's first check,
/// `expect operator |> utils.has_signed(extra_signatories)`.
test state_queue_commit_rejects_root_anchor_without_operator_signature() fail {
  validates_commit(without_operator_signature(honest_root_anchor_commit()))
}

/// Appends remain allowed while a queued node is `Challenged`: commits touch
/// only the tail and the idle correction lock, so an open DA challenge never
/// halts L2 block production or collides with head merges.
test state_queue_commit_accepts_node_anchor_behind_challenged_head() {
  commit_is_accepted(
    node_anchor_commit_with_head_status(
      Some(availability.Challenged { challenge_asset_name }),
    ),
  )
}

/// Refused by `da_verifier.require_da_verifier_withdraw`: missing withdrawal.
test state_queue_commit_rejects_missing_da_verifier_withdrawal() fail {
  let tx = honest_root_anchor_commit()
  validates_commit(
    Transaction { ..tx, withdrawals: [Pair(Script(commit_yield_script), 0)] },
  )
}

/// The DA withdrawal must attest to the commitment in the output datum.
test state_queue_commit_rejects_da_verifier_commitment_mismatch() fail {
  let tx = honest_root_anchor_commit()
  let wrong_redeemer: Data = [
    da_verifier.DaVerifierRedeemer {
      header_hash: header_hash(
        block_header(
          operator,
          confirmed_header_hash,
          confirmed_utxo_root,
          new_utxo_root,
          1_000,
          2_000,
        ),
      ),
      da_commitment: #"0000000000000000000000000000000000000000000000000000000000000000",
      proof: 0,
    },
  ]
  validates_commit(
    Transaction {
      ..tx,
      redeemers: list.map(
        tx.redeemers,
        fn(pair) {
          if pair.1st == Withdraw(Script(da_verifier_script)) {
            Pair(pair.1st, wrong_redeemer)
          } else {
            pair
          }
        },
      ),
    },
  )
}

/// Refused by `correction_lock.references_idle`: once any fraud removal or DA
/// timeout acquires the correction lock, further commits halt until pruning
/// finishes.
test state_queue_commit_rejects_locked_correction_lock() fail {
  let tx = honest_deep_queue_commit()
  let locked_lock = Input {
    ..idle_correction_lock_reference_input(),
    output: Output {
      ..idle_correction_lock_reference_input().output,
      datum: InlineDatum(
        correction_lock.Locked {
          target_header_hash: header_hash(head_header()),
          correction_identity: correction_lock.AvailabilityChallenge {
            challenge_asset_name,
          },
        },
      ),
    },
  }
  validates_commit(
    Transaction {
      ..tx,
      reference_inputs: [
        commit_yield_reference_input(),
        scheduler_reference_input(operator),
        locked_lock,
        active_operator_reference_input(operator),
      ],
    },
  )
}

test state_queue_commit_rejects_missing_active_operator_ref_input() fail {
  let tx = honest_root_anchor_commit()
  validates_commit(
    Transaction {
      ..tx,
      reference_inputs: [
        commit_yield_reference_input(),
        scheduler_reference_input(operator),
        idle_correction_lock_reference_input(),
      ],
    },
  )
}

test state_queue_commit_rejects_wrong_active_operator_ref_input() fail {
  let tx = honest_root_anchor_commit()
  validates_commit(
    Transaction {
      ..tx,
      reference_inputs: [
        commit_yield_reference_input(),
        scheduler_reference_input(operator),
        idle_correction_lock_reference_input(),
        active_operator_reference_input(earlier_operator),
      ],
    },
  )
}

// ## Reference-script pins (the state-queue element invariant)
//
// `validate_completed_fraud_record` requires the fraud node to carry no
// reference script on both sides. Every state-queue element output must
// therefore carry none, or a node could be made unmarkable and fraud in it
// unprovable. Each negative below is its honest control with one output
// carrying `Some(probe_reference_script)`; the controls are the three
// `state_queue_commit_accepts_honest_*_append` tests above.

/// Control: `state_queue_commit_accepts_honest_root_anchor_append`. Refused
/// by the reference script check in `validate_appended_nodes`.
test state_queue_commit_rejects_new_node_reference_script_on_root_anchor() fail {
  validates_commit(
    with_new_node_reference_script(
      honest_root_anchor_commit(),
      probe_reference_script,
    ),
  )
}

/// Control: `state_queue_commit_accepts_honest_node_anchor_append`. Refused
/// by the reference script check in `validate_appended_nodes`.
test state_queue_commit_rejects_new_node_reference_script_on_node_anchor() fail {
  validates_commit(
    with_new_node_reference_script(
      honest_node_anchor_commit(),
      probe_reference_script,
    ),
  )
}

/// Control: `state_queue_commit_accepts_honest_root_anchor_append`. Refused
/// by the reference script check
/// in `validate_commit_block_header_v1`: the continued confirmed-state root.
test state_queue_commit_rejects_continued_root_anchor_reference_script() fail {
  validates_commit(
    with_anchor_reference_script(
      honest_root_anchor_commit(),
      probe_reference_script,
    ),
  )
}

/// Control: `state_queue_commit_accepts_honest_deep_queue_append`. Refused
/// by the reference script check
/// in `validate_commit_block_header_v1`: the continued tail node, which is
/// not the queue head.
test state_queue_commit_rejects_continued_tail_anchor_reference_script() fail {
  validates_commit(
    with_anchor_reference_script(
      honest_deep_queue_commit(),
      probe_reference_script,
    ),
  )
}

// ## State-queue node lovelace freedom and header width bounds
//
// State-queue node lovelace is unconstrained by the script (Cardano's ledger
// enforces min-UTxO on every output, and subsequent linking / challenge /
// fraud-record transactions may top up whatever min-UTxO delta a larger datum
// requires). The commit arm still runs `commit_block_header_width_is_bounded_v1`
// to bound `utxos_root`, `min_fee_a`, and `min_fee_b`.

/// Add `delta` lovelace to the output at `index`.
fn with_output_lovelace_delta(
  tx: Transaction,
  index: Int,
  delta: Int,
) -> Transaction {
  with_output_at(
    tx,
    index,
    fn(output) {
      Output {
        ..output,
        value: assets.add(
          output.value,
          assets.ada_policy_id,
          assets.ada_asset_name,
          delta,
        ),
      }
    },
  )
}

/// `honest_root_anchor_commit` with its new header passed through `rewrite`.
/// The new node's key, NFT and the anchor's link follow the rewritten header.
fn root_anchor_commit_with_header(
  rewrite: fn(HeaderV1) -> HeaderV1,
) -> Transaction {
  let confirmed = confirmed_state()
  commit_transaction(
    root_output(None),
    rewrite(
      block_header(
        operator,
        confirmed.header_hash,
        confirmed.utxo_root,
        new_utxo_root,
        confirmed.end_time,
        2_000,
      ),
    ),
  )
}

/// Control: `state_queue_commit_accepts_honest_root_anchor_append`. Refused by
/// `header.total_event_count > 0` in `commit_block_header_output_is_valid_v1`:
/// the same block with no events (every count zero, every count-tied root
/// empty) still moves the ledger root.
test state_queue_commit_rejects_zero_event_block() fail {
  validates_commit(
    root_anchor_commit_with_header(
      fn(header) {
        HeaderV1 {
          ..header,
          deposits_root: env.empty_merkle_tree_root,
          transition_trace_root: env.empty_merkle_tree_root,
          event_to_step_root: env.empty_merkle_tree_root,
          deposit_count: 0,
          total_event_count: 0,
          transition_step_count: 0,
        }
      },
    ),
  )
}

// ## The new node's key is its header's hash, and the header is V1-valid
//
// The commit is the only arm that mints a block NFT; every other arm that
// outputs a node keeps its NFT and header. So this is the one place a node
// whose key is not its header's hash, or whose header is not a valid V1
// header, could enter the queue, and the read sites do not re-check it. Each
// negative is tried through the root anchor and the node anchor.

/// `honest_node_anchor_commit` with its new header passed through `rewrite`.
/// The new node's key, NFT and the anchor's link follow the rewritten header.
fn node_anchor_commit_with_header(
  rewrite: fn(HeaderV1) -> HeaderV1,
) -> Transaction {
  let head = head_header()
  commit_transaction(node_output(head, None, None), rewrite(header_after(head)))
}

/// Re-key the new node: its NFT, the mint and the anchor's link name `key`,
/// while the header is unchanged. The DA verifier redeemer still names the
/// header's real hash, so only the key check can refuse it.
fn with_new_node_key(tx: Transaction, key: ByteArray) -> Transaction {
  let rekeyed = with_output_at(
    tx,
    new_block_output_index,
    fn(output) {
      Output {
        ..output,
        value: assets.from_lovelace(element_lovelace)
          |> assets.add(state_queue_policy, node_asset_name(key), 1),
      }
    },
  )
    |> with_output_at(
        continued_anchor_output_index,
        fn(output) { relink(output, Some(key)) },
      )
  Transaction {
    ..rekeyed,
    mint: assets.from_asset(state_queue_policy, node_asset_name(key), 1),
  }
}

/// A 28-byte key that is not the hash of any fixture header.
const unrelated_key =
  #"e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9e9"

/// Control: `state_queue_commit_accepts_honest_root_anchor_append`. Refused by
/// the header hash binding in `validate_appended_nodes`.
test state_queue_commit_rejects_node_key_not_header_hash_on_root_anchor() fail {
  validates_commit(
    with_new_node_key(honest_root_anchor_commit(), unrelated_key),
  )
}

/// Control: `state_queue_commit_accepts_honest_node_anchor_append`. Refused by
/// the header hash binding in `validate_appended_nodes`.
test state_queue_commit_rejects_node_key_not_header_hash_on_node_anchor() fail {
  validates_commit(
    with_new_node_key(honest_node_anchor_commit(), unrelated_key),
  )
}

fn with_protocol_version_two(header: HeaderV1) -> HeaderV1 {
  HeaderV1 { ..header, protocol_version: 2 }
}

/// Control: `state_queue_commit_accepts_honest_root_anchor_append`. Refused by
/// `header.protocol_version == protocol_version_v1` in `header_v1_is_valid`,
/// reached through `commit_block_header_output_is_valid_v1`.
test state_queue_commit_rejects_non_v1_header_on_root_anchor() fail {
  validates_commit(root_anchor_commit_with_header(with_protocol_version_two))
}

/// Control: `state_queue_commit_accepts_honest_node_anchor_append`. Refused by
/// `header.protocol_version == protocol_version_v1` in `header_v1_is_valid`,
/// reached through `commit_block_header_output_is_valid_v1`.
test state_queue_commit_rejects_non_v1_header_on_node_anchor() fail {
  validates_commit(node_anchor_commit_with_header(with_protocol_version_two))
}

/// A header whose total event count disagrees with its per-kind counts.
fn with_inconsistent_event_count(header: HeaderV1) -> HeaderV1 {
  HeaderV1 { ..header, total_event_count: header.total_event_count + 1 }
}

/// Control: `state_queue_commit_accepts_honest_root_anchor_append`. Refused by
/// `header.total_event_count == header.withdrawal_count + ...` in
/// `header_v1_is_valid`, reached through
/// `commit_block_header_output_is_valid_v1`.
test state_queue_commit_rejects_invalid_header_on_root_anchor() fail {
  validates_commit(
    root_anchor_commit_with_header(with_inconsistent_event_count),
  )
}

/// Control: `state_queue_commit_accepts_honest_node_anchor_append`. Refused by
/// `header.total_event_count == header.withdrawal_count + ...` in
/// `header_v1_is_valid`, reached through
/// `commit_block_header_output_is_valid_v1`.
test state_queue_commit_rejects_invalid_header_on_node_anchor() fail {
  validates_commit(
    node_anchor_commit_with_header(with_inconsistent_event_count),
  )
}

/// The largest value each bounded header Int may take.
const largest_bounded_header_int =
  state_queue_validator.commit_header_int_exclusive_bound_v1 - 1

/// State-queue node lovelace is unconstrained by the commit validator: a new
/// node may carry any ledger-valid ADA amount.
test state_queue_commit_leaves_new_node_lovelace_unconstrained() {
  and {
    commit_is_accepted(
      with_output_lovelace_delta(
        honest_node_anchor_commit(),
        new_block_output_index,
        -500_000,
      ),
    ),
    commit_is_accepted(
      with_output_lovelace_delta(
        honest_node_anchor_commit(),
        new_block_output_index,
        500_000,
      ),
    ),
  }
}

/// Continued anchor lovelace (root or tail node) is unconstrained by the commit
/// validator: an anchor may gain or release lovelace when its datum changes
/// size (e.g. topping up a root drained to min-ADA by merge or
/// `remove_last_unavailable_block_v1`).
test state_queue_commit_leaves_continued_anchor_lovelace_unconstrained() {
  and {
    commit_is_accepted(
      with_output_lovelace_delta(
        honest_root_anchor_commit(),
        continued_anchor_output_index,
        1_000_000,
      ),
    ),
    commit_is_accepted(
      with_output_lovelace_delta(
        honest_root_anchor_commit(),
        continued_anchor_output_index,
        -500_000,
      ),
    ),
    commit_is_accepted(
      with_output_lovelace_delta(
        honest_deep_queue_commit(),
        continued_anchor_output_index,
        200_000,
      ),
    ),
    commit_is_accepted(
      with_output_lovelace_delta(
        honest_deep_queue_commit(),
        continued_anchor_output_index,
        -500_000,
      ),
    ),
  }
}

/// Every bounded header Int at its largest admissible value is accepted by
/// every script the commit runs.
test state_queue_commit_accepts_header_ints_at_the_largest_bounded_value() {
  commit_is_accepted(
    root_anchor_commit_with_header(
      fn(header) {
        HeaderV1 {
          ..header,
          min_fee_a: largest_bounded_header_int,
          min_fee_b: largest_bounded_header_int,
          total_fees: 0,
        }
      },
    ),
  )
}

/// Control: `state_queue_commit_accepts_honest_root_anchor_append`. Refused
/// by `bytearray.length(header.utxos_root) == 32` in
/// `commit_block_header_width_is_bounded_v1`: a 33-byte `utxos_root`.
test state_queue_commit_rejects_33_byte_utxos_root() fail {
  validates_commit(
    root_anchor_commit_with_header(
      fn(header) {
        HeaderV1 { ..header, utxos_root: bytearray.push(new_utxo_root, 0) }
      },
    ),
  )
}

/// Control: `state_queue_commit_accepts_honest_root_anchor_append`. Refused
/// by `bytearray.length(header.utxos_root) == 32` in
/// `commit_block_header_width_is_bounded_v1`: a 31-byte `utxos_root`.
test state_queue_commit_rejects_31_byte_utxos_root() fail {
  validates_commit(
    root_anchor_commit_with_header(
      fn(header) {
        HeaderV1 { ..header, utxos_root: bytearray.drop(new_utxo_root, 1) }
      },
    ),
  )
}

/// Control: `state_queue_commit_accepts_header_ints_at_the_largest_bounded_value`.
/// Refused by `header.min_fee_a < commit_header_int_exclusive_bound_v1` in
/// `commit_block_header_width_is_bounded_v1`: `min_fee_a` at the bound.
test state_queue_commit_rejects_min_fee_a_at_the_bound() fail {
  validates_commit(
    root_anchor_commit_with_header(
      fn(header) {
        HeaderV1 {
          ..header,
          min_fee_a: state_queue_validator.commit_header_int_exclusive_bound_v1,
        }
      },
    ),
  )
}

/// Control: `state_queue_commit_accepts_header_ints_at_the_largest_bounded_value`.
/// Refused by `header.min_fee_b < commit_header_int_exclusive_bound_v1` in
/// `commit_block_header_width_is_bounded_v1`: `min_fee_b` at the bound.
test state_queue_commit_rejects_min_fee_b_at_the_bound() fail {
  validates_commit(
    root_anchor_commit_with_header(
      fn(header) {
        HeaderV1 {
          ..header,
          min_fee_b: state_queue_validator.commit_header_int_exclusive_bound_v1,
        }
      },
    ),
  )
}

// ## Commit time (R1-R3 over the full commit transaction)
//
// The honest controls above are normal-mode commits (`block_time ==
// end_time`). The fixtures below add an event-only catch-up commit and probe
// each rule through every script the commit runs.

/// The catch-up commit's time, one second after the honest root-anchor
/// header's `end_time` would have been.
const catch_up_block_time = 3_000

/// An event-only header on the confirmed state that ends at 1_500, committed
/// at `catch_up_block_time` (`block_slot` names that commit time's slot).
fn catch_up_header() -> HeaderV1 {
  let confirmed = confirmed_state()
  HeaderV1 {
    ..block_header(
      operator,
      confirmed.header_hash,
      confirmed.utxo_root,
      new_utxo_root,
      confirmed.end_time,
      1_500,
    ),
    block_slot: slot_ending_at(catch_up_block_time),
  }
}

fn catch_up_root_anchor_commit() -> Transaction {
  commit_transaction_at(
    root_output(None),
    catch_up_header(),
    catch_up_block_time,
  )
}

/// Move the commit's validity window so its inclusive upper bound is `upper`.
fn with_validity_upper_bound(tx: Transaction, upper: Int) -> Transaction {
  Transaction { ..tx, validity_range: between(upper - 500, upper) }
}

/// An event-only block whose covered interval ends before its commit time is
/// accepted by every script the commit runs.
test state_queue_commit_accepts_catch_up_root_anchor_append() {
  commit_is_accepted(catch_up_root_anchor_commit())
}

/// Control: `state_queue_commit_accepts_catch_up_root_anchor_append`. Refused
/// by `block_time == inclusive_commit_upper_bound` (R1) in
/// `commit_bound_header_time_is_valid`: the node's `block_time` and
/// `block_slot` agree, but the commit lands one slot later.
test state_queue_commit_rejects_backdated_block_time() fail {
  validates_commit(
    with_validity_upper_bound(
      catch_up_root_anchor_commit(),
      catch_up_block_time + 1_000,
    ),
  )
}

/// Control: `state_queue_commit_accepts_catch_up_root_anchor_append`. Refused
/// by `header.l2_transaction_count == 0 || header.end_time == block_time` (R2)
/// in `commit_bound_header_time_is_valid`: the same catch-up interval with one
/// L2 transaction.
test state_queue_commit_rejects_l2_block_ending_before_its_block_time() fail {
  let header = HeaderV1 {
    ..catch_up_header(),
    deposits_root: env.empty_merkle_tree_root,
    deposit_count: 0,
    transactions_root: new_utxo_root,
    transition_trace_root: new_utxo_root,
    event_to_step_root: new_utxo_root,
    validation_traces_root: new_utxo_root,
    l2_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
    validation_trace_count: 1,
  }
  validates_commit(
    commit_transaction_at(root_output(None), header, catch_up_block_time),
  )
}

/// Control: `state_queue_commit_accepts_catch_up_root_anchor_append`. Refused
/// by the `block_slot` equation (R3) in `commit_bound_header_time_is_valid`:
/// the header names the next slot.
test state_queue_commit_rejects_block_slot_that_disagrees() fail {
  validates_commit(
    commit_transaction_at(
      root_output(None),
      HeaderV1 {
        ..catch_up_header(),
        block_slot: slot_ending_at(catch_up_block_time) + 1,
      },
      catch_up_block_time,
    ),
  )
}

/// Control: `state_queue_commit_accepts_honest_root_anchor_append`. Refused
/// by the `block_slot` equation (R3) in `commit_bound_header_time_is_valid`:
/// the honest header, with its hash and so its key unchanged, committed again
/// one slot later. A removed header can never return with a new commit time.
test state_queue_commit_rejects_recommit_of_a_header_at_a_later_time() fail {
  let confirmed = confirmed_state()
  validates_commit(
    commit_transaction_at(
      root_output(None),
      block_header(
        operator,
        confirmed.header_hash,
        confirmed.utxo_root,
        new_utxo_root,
        confirmed.end_time,
        2_000,
      ),
      3_000,
    ),
  )
}

// ## InitV1: the genesis root

const init_upper_bound = 10_000

const init_root_output_index = 0

/// A minimal `InitV1` transaction: it mints the confirmed-state root, the hub
/// oracle NFT and the correction-lock singleton, and produces the genesis root
/// (at `init_root_output_index`) and the Idle correction lock.
fn honest_init_transaction() -> Transaction {
  expect Some(genesis) = genesis_confirmed_state_v1(init_upper_bound)
  let root_datum: state_queue.Datum = linked_list.Element {
    data: linked_list.Root(genesis),
    link: None,
  }
  Transaction {
    ..transaction.placeholder,
    outputs: [
      Output {
        address: state_queue_address(),
        value: assets.from_lovelace(element_lovelace)
          |> assets.add(
              state_queue_policy,
              state_queue.confirmed_state_asset_name,
              1,
            ),
        datum: InlineDatum(root_datum),
        reference_script: None,
      },
      Output {
        address: address.from_script(correction_lock_script),
        value: assets.from_lovelace(element_lovelace)
          |> assets.add(hub_oracle_policy, correction_lock.asset_name, 1),
        datum: InlineDatum(correction_lock.Idle),
        reference_script: None,
      },
    ],
    mint: assets.from_asset(
      state_queue_policy,
      state_queue.confirmed_state_asset_name,
      1,
    )
      |> assets.add(hub_oracle_policy, hub.asset_name, 1)
      |> assets.add(hub_oracle_policy, correction_lock.asset_name, 1),
    validity_range: between(init_upper_bound - 500, init_upper_bound),
  }
}

/// The state-queue mint policy under `InitV1`.
fn init_is_accepted(tx: Transaction) -> Bool {
  state_queue_validator.mint.mint(
    hub_oracle_policy,
    correction_lock_script,
    reference_script_auth_policy,
    InitV1 { output_index: init_root_output_index },
    state_queue_policy,
    tx,
  )
}

test state_queue_init_accepts_honest_genesis_root() {
  init_is_accepted(honest_init_transaction())
}

/// Control: `state_queue_init_accepts_honest_genesis_root`. Refused by
/// `expect element_output_has_no_reference_script(root_output)` in the
/// `InitV1` arm of the state-queue mint policy.
test state_queue_init_rejects_root_reference_script() fail {
  init_is_accepted(
    with_output_at(
      honest_init_transaction(),
      init_root_output_index,
      fn(output) {
        Output { ..output, reference_script: Some(probe_reference_script) }
      },
    ),
  )
}

// ## Header total_fees commit invariants

fn l2_block_header_with_fees(total_fees: Int) -> HeaderV1 {
  let confirmed = confirmed_state()
  HeaderV1 {
    ..block_header(
      operator,
      confirmed.header_hash,
      confirmed.utxo_root,
      new_utxo_root,
      confirmed.end_time,
      2_000,
    ),
    deposits_root: env.empty_merkle_tree_root,
    deposit_count: 0,
    transactions_root: one_deposit_root,
    l2_transaction_count: 1,
    total_fees,
  }
}

test state_queue_commit_accepts_l2_block_with_positive_total_fees() {
  commit_is_accepted(
    commit_transaction(root_output(None), l2_block_header_with_fees(500_000)),
  )
}

test state_queue_commit_accepts_forced_only_block_with_positive_total_fees() {
  let confirmed = confirmed_state()
  let forced_header = HeaderV1 {
    ..block_header(
      operator,
      confirmed.header_hash,
      confirmed.utxo_root,
      new_utxo_root,
      confirmed.end_time,
      2_000,
    ),
    deposits_root: env.empty_merkle_tree_root,
    deposit_count: 0,
    forced_transactions_root: one_deposit_root,
    forced_transaction_count: 1,
    total_fees: 250_000,
  }
  commit_is_accepted(commit_transaction(root_output(None), forced_header))
}

test state_queue_commit_accepts_total_fees_below_width_bound() {
  commit_is_accepted(
    commit_transaction(
      root_output(None),
      l2_block_header_with_fees(
        state_queue_validator.commit_header_int_exclusive_bound_v1 - 1,
      ),
    ),
  )
}

test state_queue_commit_rejects_positive_total_fees_on_deposit_only_block() fail {
  let confirmed = confirmed_state()
  let bad_header = HeaderV1 {
    ..block_header(
      operator,
      confirmed.header_hash,
      confirmed.utxo_root,
      new_utxo_root,
      confirmed.end_time,
      2_000,
    ),
    total_fees: 1,
  }
  validates_commit(commit_transaction(root_output(None), bad_header))
}

test state_queue_commit_rejects_positive_total_fees_on_withdrawal_only_block() fail {
  let confirmed = confirmed_state()
  let bad_header = HeaderV1 {
    ..block_header(
      operator,
      confirmed.header_hash,
      confirmed.utxo_root,
      new_utxo_root,
      confirmed.end_time,
      2_000,
    ),
    deposits_root: env.empty_merkle_tree_root,
    deposit_count: 0,
    withdrawals_root: one_deposit_root,
    withdrawal_count: 1,
    total_fees: 1,
  }
  validates_commit(commit_transaction(root_output(None), bad_header))
}

test state_queue_commit_rejects_total_fees_at_width_bound() fail {
  validates_commit(
    commit_transaction(
      root_output(None),
      l2_block_header_with_fees(
        state_queue_validator.commit_header_int_exclusive_bound_v1,
      ),
    ),
  )
}

// ## Header l2_transaction_count V1 capacity boundary

fn l2_block_header_with_tx_count(l2_transaction_count: Int) -> HeaderV1 {
  HeaderV1 {
    ..l2_block_header_with_fees(0),
    l2_transaction_count,
    total_event_count: l2_transaction_count,
    transition_step_count: l2_transaction_count,
  }
}

test state_queue_commit_accepts_l2_transaction_count_at_v1_maximum() {
  commit_is_accepted(
    commit_transaction(
      root_output(None),
      l2_block_header_with_tx_count(150_000),
    ),
  )
}

/// Control: `state_queue_commit_accepts_l2_transaction_count_at_v1_maximum`.
/// Refused by `header.l2_transaction_count <= max_l2_transaction_count_v1` in
/// `header_v1_is_valid`, reached through
/// `commit_block_header_output_is_valid_v1`.
test state_queue_commit_rejects_l2_transaction_count_above_v1_maximum() fail {
  validates_commit(
    commit_transaction(
      root_output(None),
      l2_block_header_with_tx_count(150_001),
    ),
  )
}
