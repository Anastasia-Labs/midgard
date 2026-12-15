use aiken/collection/list
use aiken/crypto.{VerificationKeyHash}
use aiken/primitive/bytearray
use aiken_design_patterns/linked_list
use cardano/assets.{AssetName, PolicyId}
use cardano/transaction.{
  Input, Output, OutputReference, Transaction, ValidityRange,
}
use midgard/availability_challenge as availability
use midgard/common/mmr.{MmrAppendWitness}
use midgard/common/utils
use midgard/fraud_proof
use midgard/fraud_proof_catalogue as catalogue
use midgard/ledger_state.{
  ConfirmedState, HeaderHash, HeaderV1, block_maturity_duration_v1,
}
use midgard/script_context_v1.{L1SlotConfigV1, slot_to_posix_time_v1}

pub const confirmed_state_asset_name: AssetName = "MIDGARD_CONFIRMED_STATE"

/// Short for "Midgard Block". In hex it will be: #"4d424c43"
///
/// > [!NOTE]
/// > This should not be longer than 4 bytes, as it is followed by header hashes
/// > which are hashed with Blake2b-224. 4 bytes makes up block asset names to
/// > occupy all available 32 bytes.
pub const block_asset_name_prefix: AssetName = "MBLC"

pub const block_asset_name_prefix_length: Int =
  bytearray.length(block_asset_name_prefix)

pub type StateQueueNode {
  header: HeaderV1,
  /// POSIX milliseconds at which the block was committed: the commit
  /// transaction's inclusive validity upper bound. `header.end_time` is what
  /// the block covers; `block_time` is when it was committed, and every
  /// maturity and challenge clock runs from it. The commit arm binds it to
  /// the header's hashed `block_slot` (`commit_bound_header_time_is_valid`),
  /// and no transition may change it.
  block_time: Int,
  /// Immutable DA commitment verified upfront at `CommitBlockHeader` time by
  /// the deployment-parameterized `da_verifier` withdraw-zero validator.
  da_commitment: ByteArray,
  /// Optional availability-challenge marker for interactive challenge schemes
  /// (`committee-v1`). Always `None` for non-challenge schemes (`celestia-v1`).
  availability_challenge: Option<availability.ChallengeStatus>,
  /// Completed fraud, never proof initiation. The marked header cannot merge.
  proven_fraud: Option<AssetName>,
}

/// A commit appends at most twenty ordinary, independently challengeable nodes.
pub const max_commit_blocks = 20

/// Bind the first block's commit time and covered interval to the L1
/// transaction that commits it.
///
/// - R1: `block_time` is the commit's inclusive validity upper bound, and the
///   covered interval is non-empty and ends no later than it.
/// - R2: a block carrying L2 transactions covers up to its commit time, so
///   only an event-only (catch-up) block may end before `block_time`.
/// - R3: the hashed header field `block_slot` is the L1 slot whose last
///   millisecond is `block_time`, so the header itself commits to its commit
///   time and cannot be re-committed later with another one.
///
/// R3 also bounds `block_slot` to the ledger's slot domain: `block_time` is a
/// ledger-validated upper bound, so its slot is a non-negative 64-bit word.
pub fn commit_bound_header_time_is_valid(
  header: HeaderV1,
  block_time: Int,
  slot_config: L1SlotConfigV1,
  commit_validity_range: ValidityRange,
) -> Bool {
  let (_, inclusive_commit_upper_bound) = utils.get_inclusive_bounds_of_a_short_validity_range(
    commit_validity_range,
  )
  and {
    block_time == inclusive_commit_upper_bound,
    header.start_time < header.end_time,
    header.end_time <= block_time,
    header.l2_transaction_count == 0 || header.end_time == block_time,
    slot_to_posix_time_v1(slot_config, header.block_slot) + slot_config.slot_length - 1 == block_time,
  }
}

pub type Datum =
  linked_list.Element<ConfirmedState, StateQueueNode>

/// Inductive invariant: no state-queue element output (a block node or the
/// confirmed-state root) carries a reference script. Every arm that creates
/// an element and every arm that continues one requires this of its output,
/// so an element input never carries one either. The linked-list library does
/// not look at reference scripts, so each arm pins it here.
/// `validate_completed_fraud_record` requires `None` on both sides of the
/// fraud node; without this invariant a node carrying a reference script
/// could never be marked, and fraud in it would be unprovable.
pub fn element_output_has_no_reference_script(output: Output) -> Bool {
  output.reference_script == None
}

/// Producer-exclusive merge priority window after `block_maturity_duration_v1`
/// (5 minutes). During
/// `[block_time + block_maturity_duration_v1, block_time + block_maturity_duration_v1 + producer_merge_priority_duration_v1)`,
/// only the committing block producer (`header.operator_vkey`) may merge the
/// block (reclaiming its own min-UTxO naturally in transaction change). At or
/// after `block_time + block_maturity_duration_v1 + producer_merge_priority_duration_v1`,
/// anyone may merge permissionlessly and keep the consumed block node's ADA as
/// a fee and liveness bounty.
pub const producer_merge_priority_duration_v1: Int = 300_000

pub type SpendRedeemer {
  LinkedListMutation
  /// Authorizes only the retained-DA challenge status transitions whose
  /// availability policy redeemer names this exact queue input and its exact
  /// continuation. Timeout correction deliberately uses `LinkedListMutation`:
  /// it removes a node and must never be laundered through this status-only arm.
  AvailabilityStatusUpdate {
    state_queue_input_index: Int,
    state_queue_output_index: Int,
    availability_mint_redeemer_index: Int,
  }
  /// `m_fraud_proof_ref_input_index` is `None` when the completed proof token
  /// is minted by this transaction, or `Some(i)` when `reference_inputs[i]`
  /// holds an already-minted token of the fraud-proof policy.
  RecordCompletedFraud {
    state_queue_input_index: Int,
    state_queue_output_index: Int,
    fraud_proof_asset_name: AssetName,
    m_fraud_proof_ref_input_index: Option<Int>,
  }
}

/// Terminal history proofs either write the marker atomically or reference a
/// header already protected by another completed proof. The latter cannot be
/// rewritten repeatedly to obstruct correction or concurrent terminal proofs.
pub type CompletedFraudWitness {
  RecordedOutput { output_index: Int }
  PreviouslyRecorded { reference_input_index: Int }
}

/// How the fraudulent operator's bond is reached by a
/// `RemoveFraudulentBlockHeader` transaction.
///
/// The two bond-consuming constructors, and only they, pay the fraud prover's
/// reward; the handler locates it as the single output at the prover's bounty
/// address (`operator_directory.bounty_routing_is_exact_v1`).
/// `OperatorAlreadySlashed` consumes no operator-directory node, so it has no
/// bond to route, and the handler refuses any reward-shaped output on that arm.
pub type SlashingApproach {
  SlashActiveOperator { active_operators_redeemer_index: Int }
  SlashRetiredOperator { retired_operators_redeemer_index: Int }
  OperatorAlreadySlashed {
    active_operators_element_ref_input_index: Int,
    retired_operators_element_ref_input_index: Int,
  }
  /// The removed block is a descendant (`RemoveFraudulentBlocksLink`) of a
  /// block convicted under the validation-trace category. Its operator is not
  /// slashed and no reward is paid. This is the only arm such a removal
  /// accepts; the convicted block itself is always removed with a slash arm.
  DescendantOfValidationTraceConviction
}

pub type BlockRemovalApproach {
  RemoveLastFraudulentBlock {
    anchor_element_input_outref: OutputReference,
    anchor_element_output_index: Int,
  }
  RemoveFraudulentBlocksLink {
    fraudulent_node_input_outref: OutputReference,
    fraudulent_node_output_index: Int,
  }
}

/// Whether a fraud removal may use `slashing_approach`, given how it removes
/// the block and the authenticated fraud-proof asset name it cites.
///
/// A link removal (`RemoveFraudulentBlocksLink`) under a validation-trace
/// conviction removes a descendant whose operator is exempt: it must use
/// `DescendantOfValidationTraceConviction` or `OperatorAlreadySlashed`, never a
/// slash arm. The exemption is mandatory because the submitter chooses the
/// arm. Every other removal, including the convicted block's own
/// (`RemoveLastFraudulentBlock`) under any category, accepts the three slash
/// arms and never the exemption.
pub fn slashing_approach_admits_removal_v1(
  slashing_approach: SlashingApproach,
  block_removal_approach: BlockRemovalApproach,
  fraud_proof_asset_name: AssetName,
) -> Bool {
  let exempt_descendant = when block_removal_approach is {
    RemoveFraudulentBlocksLink { .. } ->
      catalogue.is_validation_trace_dispute(fraud_proof_asset_name)
    RemoveLastFraudulentBlock { .. } -> False
  }
  when slashing_approach is {
    SlashActiveOperator { .. } -> !exempt_descendant
    SlashRetiredOperator { .. } -> !exempt_descendant
    OperatorAlreadySlashed { .. } -> True
    DescendantOfValidationTraceConviction -> exempt_descendant
  }
}

/// Removal for an unavailable block anywhere in the queue after an
/// availability challenge times out. Descendants are pruned first, then the
/// unavailable target itself is removed against its predecessor (root or
/// previous block node).
pub type UnavailableRemovalApproach {
  PruneUnavailableBlockDescendant {
    unavailable_node_input_outref: OutputReference,
    unavailable_node_output_index: Int,
  }
  RemoveLastUnavailableBlock {
    predecessor_input_outref: OutputReference,
    predecessor_output_index: Int,
  }
}

/// How a fee-bearing merged block (`header.total_fees > 0`) credits the
/// committing operator's L1 `fee_accounts` linked-list node during
/// `MergeToConfirmedStateV1`.
pub type FeeCreditApproach {
  CreditExistingFeeAccount {
    fee_account_input_index: Int,
    fee_account_redeemer_index: Int,
  }
  CreateAndCreditFeeAccount { fee_accounts_mint_redeemer_index: Int }
}

pub type MintRedeemer {
  InitV1 { output_index: Int }
  Deinit
  /// `new_block_output_index` starts the consecutive outputs in chain order.
  CommitBlockHeader {
    yield_to_ref_input_index: Int,
    new_block_output_index: Int,
    continued_latest_block_output_index: Int,
    operator: VerificationKeyHash,
    scheduler_ref_input_index: Int,
    active_operator_ref_input_index: Int,
  }
  RemoveFraudulentBlockHeader {
    yield_to_ref_input_index: Int,
    fraudulent_operator: VerificationKeyHash,
    fraudulent_blocks_header_hash: HeaderHash,
    slashing_approach: SlashingApproach,
    fraud_proof_ref_input_index: Int,
    block_removal_approach: BlockRemovalApproach,
  }
  /// Deterministic DA-availability correction. The dedicated availability
  /// validator authenticates the expired challenge record and burns its
  /// challenge on the first transaction; the CorrectionLock singleton then
  /// carries the same DACH identity across permissionless descendant pruning.
  RemoveUnavailableBlockAfterTimeout {
    yield_to_ref_input_index: Int,
    unavailable_header_hash: HeaderHash,
    challenge_asset_name: AssetName,
    removal_approach: UnavailableRemovalApproach,
  }
  MergeToConfirmedStateV1 {
    yield_to_ref_input_index: Int,
    /// One absolute ledger input index per node, in FIFO order.
    header_input_indices: ByteArray,
    confirmed_state_input_index: Int,
    confirmed_state_output_index: Int,
    mmr_append_witness: Option<MmrAppendWitness>,
    fee_credits: List<FeeCreditApproach>,
  }
}

/// Canonical fieldless redeemer used by every state-queue rewarding validator.
/// The rewarding validator binds its work to the exact state-queue mint
/// redeemer in the same transaction, so the withdrawal does not duplicate the
/// operational payload.
pub type YieldRedeemerV1 {
  YieldStateQueueV1
}

pub fn get_confirmed_state(
  reference_inputs: List<Input>,
  state_queue_policy: ByteArray,
  state_queue_node_ref_input_index: Int,
) -> ConfirmedState {
  expect Some(Input { output, .. }) = reference_inputs
    |> list.at(state_queue_node_ref_input_index)
  let linked_list_eval = {
    let
        _state_queue_element_address,
        _state_queue_element_lovelace,
        m_state_queue_element_key,
        state_queue_element_data,
        _state_queue_element_link
      <- linked_list.get_element_info(output)
    expect None = m_state_queue_element_key
    expect coerced_confirmed_state: ConfirmedState = state_queue_element_data
    coerced_confirmed_state
  }
  linked_list_eval
    |> finalize_linked_list(state_queue_policy)
}

pub fn get_block_datum_v1(
  reference_inputs: List<Input>,
  state_queue_policy: ByteArray,
  state_queue_node_ref_input_index: Int,
  return: fn(HeaderV1, HeaderHash) -> result,
) -> result {
  get_state_queue_node(
    reference_inputs,
    state_queue_policy,
    state_queue_node_ref_input_index,
    fn(state_queue_node, header_hash) {
      return(state_queue_node.header, header_hash)
    },
  )
}

pub fn get_state_queue_node(
  reference_inputs: List<Input>,
  state_queue_policy: ByteArray,
  state_queue_node_ref_input_index: Int,
  return: fn(StateQueueNode, HeaderHash) -> result,
) -> result {
  expect Some(Input { output, .. }) = reference_inputs
    |> list.at(state_queue_node_ref_input_index)
  get_node_info(
    output,
    state_queue_policy,
    fn(header_hash, node, _link) { return(node, header_hash) },
  )
}

fn get_node_info(
  output: Output,
  state_queue_policy: PolicyId,
  return: fn(HeaderHash, StateQueueNode, linked_list.Link) -> result,
) -> result {
  let linked_list_eval = {
    let _address, _lovelace, m_header_hash, data, link <- linked_list.get_element_info(
      output,
    )
    expect Some(header_hash) = m_header_hash
    expect state_queue_node: StateQueueNode = data
    return(header_hash, state_queue_node, link)
  }
  linked_list_eval
    |> finalize_linked_list(state_queue_policy)
}

/// None→Some(Challenged) for the availability open: the node keeps its
/// immutable `da_commitment` (pinned to `commitment_hash`) and gains the
/// challenge name. Returns the node's commit-bound `block_time`, from which
/// the open measures its challenge window.
pub fn validate_da_challenge_open_transition_v1(
  inputs: List<Input>,
  outputs: List<Output>,
  state_queue_policy: PolicyId,
  state_queue_input_index: Int,
  state_queue_output_index: Int,
  expected_header_hash: HeaderHash,
  commitment_hash: ByteArray,
  challenge_asset_name: AssetName,
) -> Int {
  let block_time <- da_availability_status_transition(
    inputs,
    outputs,
    state_queue_policy,
    state_queue_input_index,
    state_queue_output_index,
    expected_header_hash,
    commitment_hash,
    None,
    Some(availability.Challenged { challenge_asset_name }),
  )
  block_time
}

/// Exact in-place availability challenge transition for one authenticated
/// linked-list node (`da_commitment` stays immutable).
pub fn validate_da_availability_status_transition(
  inputs: List<Input>,
  outputs: List<Output>,
  state_queue_policy: PolicyId,
  state_queue_input_index: Int,
  state_queue_output_index: Int,
  expected_header_hash: HeaderHash,
  expected_commitment_hash: ByteArray,
  expected_input_challenge: Option<availability.ChallengeStatus>,
  expected_output_challenge: Option<availability.ChallengeStatus>,
) -> Bool {
  let _block_time <- da_availability_status_transition(
    inputs,
    outputs,
    state_queue_policy,
    state_queue_input_index,
    state_queue_output_index,
    expected_header_hash,
    expected_commitment_hash,
    expected_input_challenge,
    expected_output_challenge,
  )
  True
}

/// The one decode of both node sides. Only `availability_challenge` may
/// change: the node's address, single node NFT (verified by `get_node_info`),
/// link, header, commit time, immutable `da_commitment`, and fraud marker are
/// preserved, and the output carries no reference script. Lovelace is
/// unconstrained so a challenger may add whatever min-UTxO delta the larger
/// `Challenged` datum requires.
fn da_availability_status_transition(
  inputs: List<Input>,
  outputs: List<Output>,
  state_queue_policy: PolicyId,
  state_queue_input_index: Int,
  state_queue_output_index: Int,
  expected_header_hash: HeaderHash,
  expected_commitment_hash: ByteArray,
  expected_input_challenge: Option<availability.ChallengeStatus>,
  expected_output_challenge: Option<availability.ChallengeStatus>,
  return: fn(Int) -> result,
) -> result {
  expect Some(Input { output: input_output, .. }) = inputs
    |> list.at(state_queue_input_index)
  expect Some(output) = outputs |> list.at(state_queue_output_index)
  expect input_output.address == output.address
  expect element_output_has_no_reference_script(output)

  let input_header_hash, input_block, input_link <- get_node_info(
    input_output,
    state_queue_policy,
  )
  let output_header_hash, output_block, output_link <- get_node_info(
    output,
    state_queue_policy,
  )

  expect input_header_hash == expected_header_hash
  expect output_header_hash == expected_header_hash
  expect output_link == input_link
  expect input_block.da_commitment == expected_commitment_hash
  expect input_block.availability_challenge == expected_input_challenge
  expect output_block.header == input_block.header
  expect output_block.block_time == input_block.block_time
  expect output_block.da_commitment == input_block.da_commitment
  expect output_block.availability_challenge == expected_output_challenge
  expect output_block.proven_fraud == input_block.proven_fraud
  return(input_block.block_time)
}

/// Consume the challenged node, either in the terminal proof transaction or
/// in a later standalone record. A prepared merge loses its input; a
/// refreshed merge rejects the permanent marker.
/// Different headers need not contend on the global correction singleton.
/// The proof token is either minted by this transaction or held by an
/// authenticated reference input, so a proof finalized on its own can still
/// be recorded before the node matures.
pub fn validate_completed_fraud_record(
  tx: Transaction,
  state_queue_policy: PolicyId,
  fraud_proof_policy: PolicyId,
  input_index: Int,
  output_index: Int,
  proof_asset: AssetName,
  m_fraud_proof_ref_input_index: Option<Int>,
) -> Bool {
  expect Some(input) = list.at(tx.inputs, input_index)
  expect Some(output) = list.at(tx.outputs, output_index)
  let header_hash, before, before_link <- get_node_info(
    input.output,
    state_queue_policy,
  )
  let after_hash, after, after_link <- get_node_info(output, state_queue_policy)
  let (lower, upper) = utils.get_inclusive_bounds_of_a_short_validity_range(
    tx.validity_range,
  )
  and {
    bytearray.length(proof_asset) == 32,
    (fraud_proof.asset_name_to_header_hash(proof_asset) == header_hash)?,
    (before.proven_fraud == None)?,
    before.block_time < lower,
    (upper < before.block_time + block_maturity_duration_v1)?,
    when m_fraud_proof_ref_input_index is {
      None ->
        (assets.quantity_of(tx.mint, fraud_proof_policy, proof_asset) == 1)?
      Some(fraud_proof_ref_input_index) ->
        fraud_proof.get_proven_fraud_record_with_identity(
          tx.reference_inputs,
          fraud_proof_policy,
          fraud_proof_ref_input_index,
          fn(_header_hash, _fraud_prover, asset_name) {
            (asset_name == proof_asset)?
          },
        )
    },
    assets.tokens(tx.mint, state_queue_policy) == assets.tokens(
      assets.zero,
      state_queue_policy,
    ),
    input.output.address == output.address,
    input.output.reference_script == None,
    output.reference_script == None,
    after_hash == header_hash,
    after_link == before_link,
    after == StateQueueNode { ..before, proven_fraud: Some(proof_asset) },
  }
}

/// Called by event-history-dependent terminal steps, with the queue policy
/// authenticated during their header opening. Starting a thread is not enough:
/// the challenged header must be unmergeable in the same ledger transition
/// that produces the completed proof. Existing unrelated proof semantics are
/// not changed by this helper.
pub fn require_completed_fraud_witness(
  tx: Transaction,
  state_queue_policy: PolicyId,
  terminal_proof_asset: AssetName,
  witness: CompletedFraudWitness,
) -> Bool {
  let (output, newly_recorded) = when witness is {
    RecordedOutput { output_index } -> {
      expect Some(output) = list.at(tx.outputs, output_index)
      (output, True)
    }
    PreviouslyRecorded { reference_input_index } -> {
      expect Some(input) = list.at(tx.reference_inputs, reference_input_index)
      (input.output, False)
    }
  }
  let header_hash, node, _ <- get_node_info(output, state_queue_policy)
  expect Some(recorded_proof) = node.proven_fraud
  let (lower, upper) = utils.get_inclusive_bounds_of_a_short_validity_range(
    tx.validity_range,
  )
  and {
    bytearray.length(terminal_proof_asset) == 32,
    bytearray.length(recorded_proof) == 32,
    fraud_proof.asset_name_to_header_hash(terminal_proof_asset) == header_hash,
    fraud_proof.asset_name_to_header_hash(recorded_proof) == header_hash,
    !newly_recorded || recorded_proof == terminal_proof_asset,
    node.block_time < lower,
    upper < node.block_time + block_maturity_duration_v1,
  }
}

pub fn finalize_linked_list(
  eval: linked_list.ElementEval<a>,
  state_queue_policy: PolicyId,
) -> a {
  eval
    |> linked_list.run_element_with(
        state_queue_policy,
        confirmed_state_asset_name,
        block_asset_name_prefix,
        block_asset_name_prefix_length,
      )
}
