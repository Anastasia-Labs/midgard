use aiken/builtin
use aiken/collection/dict
use aiken/collection/list
use aiken/crypto.{VerificationKeyHash}
use aiken/primitive/bytearray
use aiken_design_patterns/linked_list
use cardano/address.{from_script, from_verification_key, with_delegation_key}
use cardano/assets.{AssetName, Lovelace, PolicyId, quantity_of}
use cardano/transaction.{
  InlineDatum, Input, Mint, NoDatum, Output, OutputReference, ScriptPurpose,
  Spend, Transaction,
}
use env
use midgard/availability_challenge as availability
use midgard/common/mmr.{MmrAppendWitness}
use midgard/common/utils
use midgard/common/value_data
use midgard/correction_lock
use midgard/da_verifier
use midgard/fee_accounts
use midgard/fraud_proof
use midgard/hub_oracle as hub
use midgard/ledger_state.{
  ConfirmedState, HeaderV1, block_maturity_duration_v1,
  genesis_confirmed_state_v1, header_v1_is_valid, protocol_version_v1,
}
use midgard/operator_directory.{SlashOperatorForBadState}
use midgard/operator_directory/active_operators
use midgard/operator_directory/retired_operators
use midgard/scheduler
use midgard/script_context_v1.{L1SlotConfigV1}
use midgard/state_queue.{
  AvailabilityStatusUpdate, BlockRemovalApproach, CommitBlockHeader,
  CreateAndCreditFeeAccount, CreditExistingFeeAccount, Deinit,
  DescendantOfValidationTraceConviction, FeeCreditApproach, InitV1,
  LinkedListMutation, MergeToConfirmedStateV1, MintRedeemer,
  OperatorAlreadySlashed, PruneUnavailableBlockDescendant,
  RemoveFraudulentBlockHeader, RemoveFraudulentBlocksLink,
  RemoveLastFraudulentBlock, RemoveLastUnavailableBlock,
  RemoveUnavailableBlockAfterTimeout, SlashActiveOperator, SlashRetiredOperator,
  SlashingApproach, SpendRedeemer, StateQueueNode, UnavailableRemovalApproach,
  commit_bound_header_time_is_valid, confirmed_state_asset_name,
  element_output_has_no_reference_script, finalize_linked_list,
  producer_merge_priority_duration_v1,
}
use midgard/state_queue_yield

/// Pure CommitBlockHeader structural seam. The full validator authenticates
/// the linked-list output before reaching this predicate; the covered
/// interval is checked with the commit time
/// (`commit_bound_header_time_is_valid`). A committed block carries at least
/// one event: `header_v1_is_valid` ties `total_event_count` to the sum of the
/// withdrawal, forced, L2 transaction and deposit counts.
pub fn commit_block_header_output_is_valid_v1(header: HeaderV1) -> Bool {
  and {
    header_v1_is_valid(header),
    header.total_event_count > 0,
  }
}

/// Exclusive upper bound (2^64) on the committed header's `min_fee_a`,
/// `min_fee_b`, and `total_fees`. No honest header reaches it: ledger fee
/// coefficients and cumulative block fees are 64-bit coin amounts. Below it a
/// non-negative Int's CBOR encoding is at most 9 bytes. `block_slot` needs no
/// bound here: the commit rule ties it to the ledger-validated commit time, so
/// it is a 64-bit slot number.
pub const commit_header_int_exclusive_bound_v1: Int = 18_446_744_073_709_551_616

/// Commit-time width bound on every header field that nothing else bounds, so
/// an operator cannot bloat a committed state-queue node datum with oversized
/// integers or non-32-byte roots. `header_v1_is_valid` bounds the count-tied
/// roots to 32 bytes (or the empty root), the counts to their V1 maxima,
/// `expected_network_id` to 0 or 1 and `protocol_version` to V1, but not
/// `utxos_root` and only the lower end of the three Ints below. The rest of the
/// header is bounded by carry-over or equality in the commit arm:
/// `prev_utxos_root`, `prev_header_hash` and `start_time` equal fields of the
/// anchor (itself bounded by this rule or by genesis), `end_time` is at most
/// the ledger-validated validity upper bound, `block_slot` is that bound's
/// slot, and `operator_vkey` is a required signer (a 28-byte key hash). This
/// lives here, not in `header_v1_is_valid`, so the TypeScript twin and the
/// fraud-proof goldens do not move.
pub fn commit_block_header_width_is_bounded_v1(header: HeaderV1) -> Bool {
  and {
    bytearray.length(header.utxos_root) == 32,
    header.min_fee_a < commit_header_int_exclusive_bound_v1,
    header.min_fee_b < commit_header_int_exclusive_bound_v1,
    header.total_fees < commit_header_int_exclusive_bound_v1,
  }
}

/// The scheduler reference is authenticated before its key reaches this pure
/// equality check; active-operator membership is authenticated directly via
/// the active-operators NFT on the reference input.
pub fn commit_block_header_operator_is_legitimate_v1(
  header_operator: ByteArray,
  redeemer_operator: ByteArray,
  scheduler_operator: ByteArray,
) -> Bool {
  and {
    header_operator == redeemer_operator,
    scheduler_operator == redeemer_operator,
  }
}

/// Exact carry-over required when appending after another queued block.
pub fn commit_block_header_carries_previous_block_v1(
  output_header: HeaderV1,
  previous_header_hash: ByteArray,
  previous_header: HeaderV1,
) -> Bool {
  and {
    output_header.prev_header_hash == previous_header_hash,
    output_header.prev_utxos_root == previous_header.utxos_root,
    output_header.start_time == previous_header.end_time,
  }
}

/// Exact carry-over required when the linked-list anchor is the confirmed
/// state. The protocol version is not carried: the new header is held to V1 by
/// `header_v1_is_valid`, so the genesis root's version zero never reaches it.
pub fn commit_block_header_carries_confirmed_state_v1(
  output_header: HeaderV1,
  confirmed_state: ConfirmedState,
) -> Bool {
  and {
    output_header.prev_header_hash == confirmed_state.header_hash,
    output_header.prev_utxos_root == confirmed_state.utxo_root,
    output_header.start_time == confirmed_state.end_time,
  }
}

/// Reward exclusivity: within
/// `RemoveFraudulentBlockHeader`, the reward is payable only by the
/// bond-consuming arms. Every other shape of that transaction has to carry no
/// reward-shaped payment at all: the `OperatorAlreadySlashed` arm, which a
/// second claim against an already-forfeited bond must use, and the
/// `DescendantOfValidationTraceConviction` arm, which slashes nothing. So a
/// duplicate fraud-proof token for the same header stays
/// harmless-but-unrewarded rather than funding a second claim. This covers a
/// second bad-state claim only; each other slashing reason pays its own bounty
/// from the bond its slash consumes.
pub fn no_output_pays_fraud_prover_reward_v1(
  outputs: List<Output>,
  fraud_prover: VerificationKeyHash,
  expected_reward: Lovelace,
) -> Bool {
  !list.any(
    outputs,
    fn(output) {
      operator_directory.bounty_output_is_exact_v1(
        output,
        operator_directory.bounty_address_v1(fraud_prover),
        expected_reward,
      )
    },
  )
}

/// Only blocks carrying withdrawals or forced transaction orders need an MMR
/// entry in `ConfirmedState`. Pure-L2 blocks and deposit-only blocks never
/// touch `mmr_root` (deposits are horizon-gated on `ConfirmedState.end_time`).
pub fn header_needs_mmr_entry(withdrawals: ByteArray, forced: ByteArray) -> Bool {
  or {
    withdrawals != env.empty_merkle_tree_root,
    forced != env.empty_merkle_tree_root,
  }
}

/// Each distinct producer gets one update in ascending key order. Creating
/// an account is a structural linked-list mutation and cannot share a tx
/// with updates, which require no mint under the fee policy.
fn validate_credits(
  totals: Pairs<ByteArray, Int>,
  credits: List<FeeCreditApproach>,
  fee_accounts_policy_id: PolicyId,
  inputs: List<Input>,
  redeemers: Pairs<ScriptPurpose, Data>,
) -> Bool {
  when totals is {
    [] -> credits == []
    [Pair(producer, fees), ..rest] -> {
      expect [credit, ..remaining] = credits
      expect
        when credit is {
          CreditExistingFeeAccount {
            fee_account_input_index,
            fee_account_redeemer_index,
          } -> {
            let fee_in = builtin.head_list(
              builtin.drop_list(fee_account_input_index, inputs),
            )
            expect
              quantity_of(
                fee_in.output.value,
                fee_accounts_policy_id,
                bytearray.concat(fee_accounts.node_asset_name_prefix, producer),
              ) == 1
            expect
                fee_accounts.CreditFees { credited_amount, .. }: fee_accounts.SpendRedeemer
              = redeemers
              |> utils.get_redeemer_at(
                  expected_purpose: Spend(fee_in.output_reference),
                  redeemer_index: fee_account_redeemer_index,
                )
            credited_amount == fees
          }
          CreateAndCreditFeeAccount { fee_accounts_mint_redeemer_index } -> {
            expect
                fee_accounts.CreateAndCredit { operator, credited_amount, .. }: fee_accounts.MintRedeemer
              = redeemers
              |> utils.get_redeemer_at(
                  expected_purpose: Mint(fee_accounts_policy_id),
                  redeemer_index: fee_accounts_mint_redeemer_index,
                )
            and {
              operator == producer,
              credited_amount == fees,
            }
          }
        }

      validate_credits(
        rest,
        remaining,
        fee_accounts_policy_id,
        inputs,
        redeemers,
      )
    }
  }
}

/// Read only the fields the fold needs. The MBLC token authenticates
/// Element.Node(StateQueueNode) and HeaderV1 at commit, and the only
/// in-place updates keep their shapes. Deep decoding repeats that work
/// once per input. See the signed emulator capacity test.
fn constructor_fields(data: Data) -> List<Data> {
  builtin.snd_pair(builtin.un_constr_data(data))
}

const none_marker: Data = builtin.constr_data(1, [])

fn merge_prefix(
  inputs: List<Input>,
  policy: PolicyId,
  burns: Value,
  indices: ByteArray,
  offset: Int,
  lower: Int,
  signers: List<VerificationKeyHash>,
  next: Data,
  previous: ByteArray,
  count: Int,
  peaks: List<ByteArray>,
  totals: dict.Dict<ByteArray, Int>,
  finish: fn(
    ByteArray,
    ByteArray,
    ByteArray,
    Int,
    Data,
    Int,
    List<ByteArray>,
    dict.Dict<ByteArray, Int>,
  ) ->
    Bool,
) -> Bool {
  // Only Some has a field. Reaching the end early fails at head_list.
  let key = builtin.un_b_data(builtin.head_list(constructor_fields(next)))
  let index = builtin.index_bytearray(indices, offset)
  let input = builtin.head_list(builtin.drop_list(index, inputs))
  let name = builtin.append_bytearray(state_queue.block_asset_name_prefix, key)
  let output = input.output
  // Every authentic queue value has ADA followed by its single NFT.
  let value: Data = output.value
  let token = builtin.head_list(builtin.tail_list(builtin.un_map_data(value)))
  expect builtin.fst_pair(token) == builtin.b_data(policy)
  expect
    builtin.snd_pair(token) == builtin.map_data(
      [Pair(builtin.b_data(name), value_data.one_int_data)],
    )
  expect builtin.lookup_value(policy, name, burns) == -1
  expect InlineDatum(raw) = output.datum
  let element = constructor_fields(raw)
  let node = constructor_fields(
    builtin.head_list(constructor_fields(builtin.head_list(element))),
  )
  let status = builtin.drop_list(3, node)
  expect builtin.head_list(builtin.tail_list(status)) == none_marker
  let challenge = builtin.head_list(status)
  expect challenge == none_marker || {
      expect
          Some(availability.Published { .. }): Option<
            availability.ChallengeStatus,
          >
        = challenge
      True
    }
  let block_time = builtin.un_i_data(builtin.head_list(builtin.tail_list(node)))
  let link = builtin.head_list(builtin.tail_list(element))
  let fields = constructor_fields(builtin.head_list(node))
  // HeaderV1 fields 22..24 are total_fees, prev_header_hash and operator_vkey.
  let fees_fields = builtin.drop_list(22, fields)
  let fees = builtin.un_i_data(builtin.head_list(fees_fields))
  let producer = builtin.un_b_data(
    builtin.head_list(builtin.drop_list(2, fees_fields)),
  )
  let maturity = block_time + block_maturity_duration_v1
  expect
    lower >= maturity + producer_merge_priority_duration_v1 || lower >= maturity && utils.has_signed(
      producer,
      signers,
    )
  let updated = if fees == 0 {
    totals
  } else {
    dict.insert_with(
      totals,
      producer,
      fees,
      fn(_, old, added, keep, _) { keep(old + added) },
    )
  }
  // Fields 2 and 3 are the withdrawal and forced transaction roots.
  let roots = builtin.drop_list(2, fields)
  let withdrawals = builtin.un_b_data(builtin.head_list(roots))
  let forced = builtin.un_b_data(builtin.head_list(builtin.tail_list(roots)))
  let (new_count, new_peaks) = if !header_needs_mmr_entry(withdrawals, forced) {
    (count, peaks)
  } else {
    (
      count + 1,
      mmr.append_peak(count, peaks, mmr.leaf_hash(withdrawals, forced)),
    )
  }
  if offset + 1 == builtin.length_of_bytearray(indices) {
    let utxos = builtin.un_b_data(builtin.head_list(builtin.tail_list(fields)))
    let end_time = builtin.un_i_data(
      builtin.head_list(builtin.drop_list(17, fields)),
    )
    finish(key, previous, utxos, end_time, link, new_count, new_peaks, updated)
  } else {
    merge_prefix(
      inputs,
      policy,
      burns,
      indices,
      offset + 1,
      lower,
      signers,
      link,
      key,
      new_count,
      new_peaks,
      updated,
      finish,
    )
  }
}

fn merge_to_confirmed_state(
  own_policy_id: PolicyId,
  fee_accounts_policy_id: PolicyId,
  self: Transaction,
  header_input_indices: ByteArray,
  confirmed_state_input_index: Int,
  confirmed_state_output_index: Int,
  mmr_append_witness: Option<MmrAppendWitness>,
  fee_credits: List<FeeCreditApproach>,
) -> Bool {
  let
      Transaction {
        inputs,
        outputs,
        mint,
        redeemers,
        extra_signatories,
        validity_range,
        ..
      }
    = self
  let size = builtin.length_of_bytearray(header_input_indices)
  let minted = assets.tokens(mint, own_policy_id)
  // A queue spend delegates to the mint policy. Cover every authentic input,
  // including any outside the supplied prefix. The queue is acyclic and its
  // NFT keys are unique, so checking the cardinalities closes both sets.
  expect dict.size(minted) == size
  expect
    list.count(
      inputs,
      fn(input) {
        value_data.has_any_policy_token(
          input.output.value,
          builtin.b_data(own_policy_id),
        )
      },
    ) == size + 1
  expect confirmed_state_input_index >= 0
  let root = builtin.head_list(
    builtin.drop_list(confirmed_state_input_index, inputs),
  )
  expect
    quantity_of(root.output.value, own_policy_id, confirmed_state_asset_name) == 1
  expect InlineDatum(raw) = root.output.datum
  expect
      linked_list.Element { data: linked_list.Root(state), link }: linked_list.Element<
        ConfirmedState,
        Data,
      >
    = raw
  expect Some(output) = list.at(outputs, confirmed_state_output_index)
  let address, _, name, data, output_link, reference_script <- linked_list.authenticate_element_utxo_and_get_info(
    output,
    own_policy_id,
  )
  expect name == confirmed_state_asset_name
  expect address == root.output.address
  expect reference_script == None
  expect linked_list.Root { data: continued } = data
  let peaks = when mmr_append_witness is {
    None -> []
    Some(witness) -> witness.carry_peaks
  }
  let minted_data: Data = dict.to_pairs(minted)
  let burns = builtin.un_value_data(
    builtin.map_data([Pair(builtin.b_data(own_policy_id), minted_data)]),
  )
  let root_link: Data = link
  let key, previous, utxos, end_time, next, count, final_peaks, totals <- merge_prefix(
    inputs,
    own_policy_id,
    burns,
    header_input_indices,
    0,
    utils.get_inclusive_lower_bound_of_interval(validity_range),
    extra_signatories,
    root_link,
    state.header_hash,
    state.event_blocks_count,
    peaks,
    dict.empty,
  )
  let expected_link: Data = output_link
  expect expected_link == next
  let mmr_root = if count == state.event_blocks_count {
    expect None = mmr_append_witness
    state.mmr_root
  } else {
    expect Some(witness) = mmr_append_witness
    expect builtin.length_of_bytearray(witness.tail_bag) == 32
    expect mmr.fold_prefix_peaks(peaks, witness.tail_bag) == state.mmr_root
    mmr.fold_prefix_peaks(final_peaks, witness.tail_bag)
  }
  let expected: Data = ConfirmedState {
    header_hash: key,
    prev_header_hash: previous,
    utxo_root: utxos,
    start_time: state.start_time,
    end_time,
    protocol_version: protocol_version_v1,
    event_blocks_count: count,
    mmr_root,
  }
  expect continued == expected
  validate_credits(
    dict.to_pairs(totals),
    fee_credits,
    fee_accounts_policy_id,
    inputs,
    redeemers,
  )
}

validator spend(
  state_queue_mint_script_hash: ByteArray,
  m_availability_policy_id: Option<PolicyId>,
  fraud_proof_policy_id: PolicyId,
) {
  spend(
    _datum: Option<Data>,
    redeemer: SpendRedeemer,
    own_ref: OutputReference,
    tx: Transaction,
  ) {
    when redeemer is {
      LinkedListMutation ->
        value_data.has_any_policy_token(
          tx.mint,
          builtin.b_data(state_queue_mint_script_hash),
        )
      AvailabilityStatusUpdate {
        state_queue_input_index,
        state_queue_output_index,
        availability_mint_redeemer_index,
      } -> {
        expect Some(availability_policy_id) = m_availability_policy_id
        expect Some(Input { output_reference, .. }) = tx.inputs
          |> list.at(state_queue_input_index)
        expect output_reference == own_ref

        availability_status_update_is_authorized_v1(
          tx.redeemers,
          availability_policy_id,
          availability_mint_redeemer_index,
          state_queue_input_index,
          state_queue_output_index,
        )
      }
      state_queue.RecordCompletedFraud {
        state_queue_input_index,
        state_queue_output_index,
        fraud_proof_asset_name,
        m_fraud_proof_ref_input_index,
      } -> {
        expect Some(input) = list.at(tx.inputs, state_queue_input_index)
        expect input.output_reference == own_ref
        state_queue.validate_completed_fraud_record(
          tx,
          state_queue_mint_script_hash,
          fraud_proof_policy_id,
          state_queue_input_index,
          state_queue_output_index,
          fraud_proof_asset_name,
          m_fraud_proof_ref_input_index,
        )
      }
    }
  }

  else(_) {
    fail
  }
}

/// Cross-policy authorization seam for the state-queue spending validator.
/// The availability mint policy owns the semantic status transition; this
/// helper proves that its selected redeemer names the exact queue input and
/// continuation being spent here. Only the two status-updating arms (open and
/// close) are admitted. Timeout removes queue structure and is therefore
/// excluded; availability is attested at commit by the DA verifier withdrawal.
pub fn availability_status_update_is_authorized_v1(
  redeemers: List<Pair<ScriptPurpose, Data>>,
  availability_policy_id: PolicyId,
  availability_mint_redeemer_index: Int,
  state_queue_input_index: Int,
  state_queue_output_index: Int,
) -> Bool {
  let redeemer_data = redeemers
    |> utils.get_redeemer_at(
        Mint(availability_policy_id),
        availability_mint_redeemer_index,
      )
  expect availability_redeemer: availability.MintRedeemerV1 = redeemer_data
  when availability_redeemer is {
    availability.OpenChallenge {
      state_queue_input_index: bound_input,
      state_queue_output_index: bound_output,
      ..
    } -> and {
        bound_input == state_queue_input_index,
        bound_output == state_queue_output_index,
      }
    availability.CloseChallenge {
      state_queue_input_index: bound_input,
      state_queue_output_index: bound_output,
      ..
    } -> and {
        bound_input == state_queue_input_index,
        bound_output == state_queue_output_index,
      }
    availability.SettleTranche { .. } -> False
    availability.TimeoutChallenge { .. } -> False
  }
}

/// The unique terminal NFT must survive correction of a challenged
/// node. Its own spend validates the burn, datum update and value.
fn preserves_open_challenge(
  node: StateQueueNode,
  outputs: List<Output>,
  m_availability_policy_id: Option<PolicyId>,
) -> Bool {
  when node.availability_challenge is {
    Some(availability.Challenged { challenge_asset_name }) -> {
      expect Some(policy) = m_availability_policy_id
      let unit = availability.terminal_accumulator_asset_name_v1(
        challenge_asset_name,
      )
      list.any(
        outputs,
        fn(output) {
          if quantity_of(output.value, policy, unit) == 1 {
            expect InlineDatum(data) = output.datum
            expect terminal: availability.TerminalAccumulatorDatumV1 = data
            terminal.detached
          } else {
            False
          }
        },
      )
    }
    _ -> True
  }
}

/// Remove the node currently linked from the fraud-proved anchor.
///
/// `linked_list.remove` authenticates both list inputs and proves that the
/// removed node is the anchor's current successor.  That structural relation
/// is the authority for pruning: after an earlier child has been removed, the
/// anchor can point directly at a later descendant whose own `prev_header_hash`
/// necessarily names the original chain rather than the anchor. The operator
/// being slashed must be the removed descendant's own operator, including
/// after scheduler rotation; the fraud proof remains bound to the anchor.
pub fn remove_fraudulent_blocks_link_v1(
  state_queue_policy_id: PolicyId,
  m_availability_policy_id: Option<PolicyId>,
  inputs: List<Input>,
  outputs: List<Output>,
  mint: assets.Value,
  fraudulent_operator: VerificationKeyHash,
  fraudulent_blocks_header_hash: ByteArray,
  fraudulent_node_input_outref: OutputReference,
  fraudulent_node_output_index: Int,
) -> Bool {
  expect Some(fraudulent_node_output) = outputs
    |> list.at(fraudulent_node_output_index)
  expect element_output_has_no_reference_script(fraudulent_node_output)
  {
    let
        _fraudulent_header_input,
        _fraudulent_header_lovelace_change,
        m_fraudulent_header_hash,
        _fraudulent_header_data,
        _removed_block_input,
        _removed_node_lovelace,
        _removed_node_header_hash,
        removed_node_header_data,
        _removed_node_link
      <- linked_list.remove(
      anchor_input_outref: fraudulent_node_input_outref,
      continued_anchor_element_output: fraudulent_node_output,
      inputs: inputs,
      tx_mint: mint,
    )
    expect Some(fraudulent_blocks_header_hash) == m_fraudulent_header_hash
    expect removed: StateQueueNode = removed_node_header_data
    expect removed.header.operator_vkey == fraudulent_operator
    expect preserves_open_challenge(removed, outputs, m_availability_policy_id)
    True
  }
    |> finalize_linked_list(state_queue_policy_id)
}

/// Remove the fraud-proved block itself once it is the terminal queue node.
///
/// As with descendant pruning, the slash names the removed header's operator.
/// Here the removed node is the fraud-proved target itself.
pub fn remove_last_fraudulent_block_v1(
  state_queue_policy_id: PolicyId,
  m_availability_policy_id: Option<PolicyId>,
  inputs: List<Input>,
  outputs: List<Output>,
  mint: assets.Value,
  fraudulent_operator: VerificationKeyHash,
  fraudulent_blocks_header_hash: ByteArray,
  anchor_element_input_outref: OutputReference,
  anchor_element_output_index: Int,
) -> Bool {
  expect Some(anchor_element_output) = outputs
    |> list.at(anchor_element_output_index)
  expect element_output_has_no_reference_script(anchor_element_output)
  {
    let
        _anchor_input,
        _anchor_lovelace_change,
        _m_anchor_key,
        _anchor_data,
        _removed_node_input,
        _removed_node_lovelace,
        removed_node_header_hash,
        removed_node_header_data,
        removed_node_link
      <- linked_list.remove(
      anchor_input_outref: anchor_element_input_outref,
      continued_anchor_element_output: anchor_element_output,
      inputs: inputs,
      tx_mint: mint,
    )
    expect fraudulent_blocks_header_hash == removed_node_header_hash
    expect removed: StateQueueNode = removed_node_header_data
    expect removed.header.operator_vkey == fraudulent_operator
    expect preserves_open_challenge(removed, outputs, m_availability_policy_id)
    removed_node_link == None
  }
    |> finalize_linked_list(state_queue_policy_id)
}

/// `authenticated_header_hash` is the node's NFT key, which the commit that
/// minted the node derived from its header.
fn unavailable_target_matches_v1(
  unavailable_header_hash: ByteArray,
  authenticated_header_hash: ByteArray,
  challenge_asset_name: ByteArray,
  node: StateQueueNode,
) -> Bool {
  and {
    authenticated_header_hash == unavailable_header_hash,
    // The challenge name is minted once, by the open that wrote this marker
    // together with the record holding the commitment behind `da_commitment`.
    node.availability_challenge == Some(
      availability.Challenged { challenge_asset_name },
    ),
  }
}

/// Prune the current descendant of a timed-out challenged node anywhere in the
/// state queue. Structural dependency authorizes pruning descendants before
/// removing the target node itself.
pub fn prune_unavailable_block_descendant_v1(
  state_queue_policy_id: PolicyId,
  m_availability_policy_id: Option<PolicyId>,
  inputs: List<Input>,
  outputs: List<Output>,
  mint: assets.Value,
  unavailable_header_hash: ByteArray,
  challenge_asset_name: ByteArray,
  unavailable_node_input_outref: OutputReference,
  unavailable_node_output_index: Int,
) -> Bool {
  expect Some(unavailable_node_output) = outputs
    |> list.at(unavailable_node_output_index)
  expect element_output_has_no_reference_script(unavailable_node_output)
  {
    let
        _anchor_input,
        _anchor_lovelace_change,
        m_anchor_header_hash,
        anchor_node_data,
        _removed_input,
        _removed_lovelace,
        _removed_header_hash,
        removed_node_data,
        _removed_link
      <- linked_list.remove(
      anchor_input_outref: unavailable_node_input_outref,
      continued_anchor_element_output: unavailable_node_output,
      inputs: inputs,
      tx_mint: mint,
    )
    expect Some(authenticated_header_hash) = m_anchor_header_hash
    expect anchor_node: StateQueueNode = anchor_node_data
    expect
      unavailable_target_matches_v1(
        unavailable_header_hash,
        authenticated_header_hash,
        challenge_asset_name,
        anchor_node,
      )
    expect removed: StateQueueNode = removed_node_data
    preserves_open_challenge(removed, outputs, m_availability_policy_id)
  }
    |> finalize_linked_list(state_queue_policy_id)
}

/// Remove the terminal timed-out unavailable target from its immediate
/// predecessor (either the confirmed-state root or an earlier queued block).
pub fn remove_last_unavailable_block_v1(
  state_queue_policy_id: PolicyId,
  inputs: List<Input>,
  outputs: List<Output>,
  mint: assets.Value,
  unavailable_header_hash: ByteArray,
  challenge_asset_name: ByteArray,
  predecessor_input_outref: OutputReference,
  predecessor_output_index: Int,
) -> Bool {
  expect Some(predecessor_output) = outputs
    |> list.at(predecessor_output_index)
  expect element_output_has_no_reference_script(predecessor_output)
  {
    let
        _predecessor_input,
        _predecessor_lovelace_change,
        _predecessor_key,
        _predecessor_data,
        _removed_input,
        _removed_lovelace,
        authenticated_header_hash,
        removed_node_data,
        removed_link
      <- linked_list.remove(
      anchor_input_outref: predecessor_input_outref,
      continued_anchor_element_output: predecessor_output,
      inputs: inputs,
      tx_mint: mint,
    )
    expect removed_node: StateQueueNode = removed_node_data
    expect
      unavailable_target_matches_v1(
        unavailable_header_hash,
        authenticated_header_hash,
        challenge_asset_name,
        removed_node,
      )
    removed_link == None
  }
    |> finalize_linked_list(state_queue_policy_id)
}

pub fn validate_commit_block_header_v1(
  hub_oracle_script_hash: PolicyId,
  correction_lock_script_hash: ByteArray,
  active_operators_policy_id: PolicyId,
  scheduler_script_hash: PolicyId,
  da_verifier_script_hash: PolicyId,
  own_policy_id: PolicyId,
  self: Transaction,
  new_block_output_index: Int,
  continued_latest_block_output_index: Int,
  operator: VerificationKeyHash,
  scheduler_ref_input_index: Int,
  active_operator_ref_input_index: Int,
  l1_slot_config: L1SlotConfigV1,
) -> Bool {
  let correction_lock_address = from_script(correction_lock_script_hash)
  let
      Transaction {
        inputs,
        outputs,
        reference_inputs,
        mint,
        withdrawals,
        extra_signatories,
        redeemers,
        validity_range,
        ..
      }
    = self
  expect operator |> utils.has_signed(extra_signatories)
  expect
    correction_lock.references_idle(
      reference_inputs,
      hub_oracle_script_hash,
      correction_lock_address,
    )
  expect scheduler.ActiveOperator { operator: scheduled, .. } = scheduler.get_datum(
    reference_inputs,
    scheduler_script_hash,
    scheduler_ref_input_index,
  )
  expect Some(active) = list.at(
    reference_inputs,
    active_operator_ref_input_index,
  )
  expect
    quantity_of(
      active.output.value,
      active_operators_policy_id,
      bytearray.concat(active_operators.node_asset_name_prefix, operator),
    ) == 1
  let proofs = da_verifier.require_da_verifier_withdraw(
    withdrawals,
    redeemers,
    da_verifier_script_hash,
  )

  // append_unordered requires a single mint and a terminal new node.
  // Authenticate its terminal anchor once, then consume the exact mint map
  // along the chain of new nodes instead.
  let anchor, _, anchor_asset, anchor_data, anchor_link <- linked_list.validate_singular_authentic_input(
    inputs,
    own_policy_id,
  )
  expect anchor_link == None
  expect Some(continued) = list.at(outputs, continued_latest_block_output_index)
  let address, _, asset, data, first_link, reference_script <- linked_list.authenticate_element_utxo_and_get_info(
    continued,
    own_policy_id,
  )
  expect reference_script == None
  expect address == anchor.output.address
  expect asset == anchor_asset
  expect data == anchor_data
  expect new_block_output_index >= 0
  expect
    validate_appended_nodes(
      own_policy_id,
      address.payment_credential,
      list.drop(outputs, new_block_output_index),
      first_link,
      proofs,
      assets.tokens(mint, own_policy_id),
      0,
      fn(header, block_time) {
        expect
          commit_block_header_operator_is_legitimate_v1(
            header.operator_vkey,
            operator,
            scheduled,
          )
        expect
          commit_bound_header_time_is_valid(
            header,
            block_time,
            l1_slot_config,
            validity_range,
          )
        when data is {
          linked_list.Root { data: raw } -> {
            expect asset == confirmed_state_asset_name
            expect confirmed: ConfirmedState = raw
            commit_block_header_carries_confirmed_state_v1(header, confirmed)
          }
          linked_list.Node { data: raw } -> {
            let prefix_length = state_queue.block_asset_name_prefix_length
            expect
              bytearray.take(asset, prefix_length) == state_queue.block_asset_name_prefix
            expect previous: StateQueueNode = raw
            commit_block_header_carries_previous_block_v1(
              header,
              bytearray.drop(asset, prefix_length),
              previous.header,
            )
          }
        }
      },
    )
  True
}

/// The proof list fixes the number and order of new outputs. Each step
/// consumes a distinct unit mint and authenticates the next link. Requiring
/// the list, chain and mint map to end together rules out omitted nodes.
fn validate_appended_nodes(
  policy: PolicyId,
  credential: address.Credential,
  outputs: List<Output>,
  next: Option<ByteArray>,
  proofs: List<da_verifier.DaVerifierRedeemer>,
  mints: dict.Dict<AssetName, Int>,
  count: Int,
  follows: fn(HeaderV1, Int) -> Bool,
) -> Bool {
  when proofs is {
    [] -> count > 0 && next == None && dict.is_empty(mints)
    [proof, ..rest] -> {
      expect count < state_queue.max_commit_blocks
      expect [output, ..remaining_outputs] = outputs
      let addr, _, name, data, link, reference_script <- linked_list.authenticate_element_utxo_and_get_info(
        output,
        policy,
      )
      expect reference_script == None
      expect addr.payment_credential == credential
      expect linked_list.Node { data: raw } = data
      expect node: StateQueueNode = raw
      expect node.proven_fraud == None
      expect node.availability_challenge == None
      let header = node.header
      let hash = crypto.blake2b_224(builtin.serialise_data(header))
      expect next == Some(hash)
      expect name == bytearray.concat(state_queue.block_asset_name_prefix, hash)
      expect (Some(1), remaining_mints) = dict.pop(mints, name)
      expect proof.header_hash == hash
      expect proof.da_commitment == node.da_commitment
      expect commit_block_header_output_is_valid_v1(header)
      expect commit_block_header_width_is_bounded_v1(header)
      expect follows(header, node.block_time)

      // The first block covers the L1 event horizon. Any continuation
      // covers (T, T] and advances only normal L2 transactions at that slot.
      validate_appended_nodes(
        policy,
        credential,
        remaining_outputs,
        link,
        rest,
        remaining_mints,
        count + 1,
        fn(child, time) {
          and {
            commit_block_header_carries_previous_block_v1(child, hash, header),
            child.operator_vkey == header.operator_vkey,
            time == node.block_time,
            child.block_slot == header.block_slot,
            child.start_time == time,
            child.end_time == time,
            child.total_event_count == child.l2_transaction_count,
          }
        },
      )
    }
  }
}

pub fn validate_remove_unavailable_v1(
  hub_oracle_script_hash: PolicyId,
  correction_lock_script_hash: ByteArray,
  m_availability_policy_id: Option<PolicyId>,
  own_policy_id: PolicyId,
  self: Transaction,
  unavailable_header_hash: ByteArray,
  challenge_asset_name: AssetName,
  removal_approach: UnavailableRemovalApproach,
) -> Bool {
  expect Some(availability_policy_id) = m_availability_policy_id
  let correction_lock_address = from_script(correction_lock_script_hash)
  let Transaction { inputs, outputs, mint, .. } = self
  let lock_input = correction_lock.unique_input(
    inputs,
    hub_oracle_script_hash,
    correction_lock_address,
  )
  let expected_lock = correction_lock.Locked {
    target_header_hash: unavailable_header_hash,
    correction_identity: correction_lock.AvailabilityChallenge {
      challenge_asset_name,
    },
  }
  expect
    when correction_lock.decode_datum(lock_input.output) is {
      correction_lock.Idle ->
        quantity_of(mint, availability_policy_id, challenge_asset_name) == -1
      current -> and {
          current == expected_lock,
          quantity_of(mint, availability_policy_id, challenge_asset_name) == 0,
        }
    }
  when removal_approach is {
    PruneUnavailableBlockDescendant {
      unavailable_node_input_outref,
      unavailable_node_output_index,
    } ->
      prune_unavailable_block_descendant_v1(
        own_policy_id,
        m_availability_policy_id,
        inputs,
        outputs,
        mint,
        unavailable_header_hash,
        challenge_asset_name,
        unavailable_node_input_outref,
        unavailable_node_output_index,
      )
    RemoveLastUnavailableBlock {
      predecessor_input_outref,
      predecessor_output_index,
    } ->
      remove_last_unavailable_block_v1(
        own_policy_id,
        inputs,
        outputs,
        mint,
        unavailable_header_hash,
        challenge_asset_name,
        predecessor_input_outref,
        predecessor_output_index,
      )
  }
}

pub fn validate_remove_fraudulent_v1(
  hub_oracle_script_hash: PolicyId,
  correction_lock_script_hash: ByteArray,
  active_operators_script_hash: PolicyId,
  retired_operators_script_hash: PolicyId,
  fraud_proof_script_hash: PolicyId,
  m_availability_policy_id: Option<PolicyId>,
  own_policy_id: PolicyId,
  self: Transaction,
  fraudulent_operator: VerificationKeyHash,
  fraudulent_blocks_header_hash: ByteArray,
  slashing_approach: SlashingApproach,
  fraud_proof_ref_input_index: Int,
  block_removal_approach: BlockRemovalApproach,
) -> Bool {
  let correction_lock_address = from_script(correction_lock_script_hash)
  let Transaction { inputs, outputs, reference_inputs, mint, redeemers, .. } = self

  // 0. Verify that fraud has been proved for the specified block header,
  //    and read the fraud prover off the same authentic reference input.
  //
  //    It is read first because the prover it also yields is what the
  //    slashing arms route the reward to, and the fraud-proof datum is where
  //    decision 0002 §2.3 says that identity lives.
  let referenced_fraudulent_header_hash, fraud_prover, fraud_proof_asset_name <- fraud_proof.get_proven_fraud_record_with_identity(
    reference_inputs,
    fraud_proof_script_hash,
    fraud_proof_ref_input_index,
  )
  expect referenced_fraudulent_header_hash == fraudulent_blocks_header_hash

  // A descendant of a block convicted under the validation-trace category is
  // removed without slashing its operator, and such a removal accepts no
  // slash arm. The category is the prefix of the authenticated token's asset
  // name read above, never a redeemer field.
  expect
    state_queue.slashing_approach_admits_removal_v1(
      slashing_approach,
      block_removal_approach,
      fraud_proof_asset_name,
    )

  expect _correction_lock_input = correction_lock.unique_input(
    inputs,
    hub_oracle_script_hash,
    correction_lock_address,
  )

  // Slash the operator of the block removed by this transaction. The target
  // and each descendant bind that identity from their own removed header.
  // 1. Let `slashing_approach` indicate whether that operator is active,
  //    retired, or already slashed.
  expect
    when slashing_approach is {
      SlashActiveOperator { active_operators_redeemer_index } -> {
        // 2a. If the operator is active:
        //     The transaction must Remove a node from the
        //     `active_operators` set via the `SlashOperatorBadState`
        //     redeemer. The `slashed_operator` argument provided to that
        //     redeemer must match `fraudulent_operator`.
        let slashing_reason_from_active_operators = operator_directory.cross_validate_slashing_reason(
          fraudulent_operator,
          active_operators_script_hash,
          active_operators_redeemer_index,
          fn(redeemer_data: Data) {
            expect active_operators.SlashOperator { slashing_arguments, .. } = redeemer_data
            slashing_arguments
          },
          redeemers,
        )
        expect SlashOperatorForBadState { .. } = slashing_reason_from_active_operators

        // 2a-i. This arm consumes the operator's bond, so it is the
        //       reward-bearing transaction: exactly
        //       `env.fraud_prover_reward` must reach the prover named by
        //       the fraud-proof datum.
        //
        //       The slash is deliberately permissionless once the permanent
        //       proof token exists. The prover authenticated its identity
        //       when opening the computation thread; a second signature
        //       here would let an unavailable prover block correction, and
        //       protects no prover-controlled input.
        //
        //       The reward rides the slash rather than the target block's
        //       removal. Decision 0002 §2.3 reads "only the transaction that both
        //       consumes the operator-directory node and removes the
        //       fraud-proved target block can pay the reward", but the two
        //       cannot always coincide: a fraudulent block with successors
        //       has them pruned first, one `RemoveFraudulentBlocksLink`
        //       transaction at a time, each presenting a
        //       `slashing_approach`, and `OperatorAlreadySlashed` is only
        //       constructible after the slash. The slash therefore happens
        //       on the first pruning transaction. Pinning the reward to the
        //       bond is where decision 0002 §2.4 puts the idempotency boundary ("at
        //       most one reward from an operator's slashable bond"): the
        //       singleton directory node is consumed exactly once, so one
        //       reward is payable however many proof tokens exist for the
        //       header. Under a validation-trace conviction the pruning
        //       transactions use `DescendantOfValidationTraceConviction`
        //       instead and slash nothing, so the convicted operator's bond,
        //       and with it the reward, is consumed by the target's own
        //       `RemoveLastFraudulentBlock`.
        operator_directory.bounty_routing_is_exact_v1(
          outputs,
          operator_directory.bounty_address_v1(fraud_prover),
          env.fraud_prover_reward,
        )
      }
      SlashRetiredOperator { retired_operators_redeemer_index } -> {
        // 2b. If the operator is retired:
        //     The transaction must Remove a node from the
        //     `retired_operators` set via the `SlashOperatorBadState`
        //     redeemer. The `slashed_operator` argument provided to that
        //     redeemer must match `fraudulent_operator`.
        let slashing_reason_from_retired_operators = operator_directory.cross_validate_slashing_reason(
          fraudulent_operator,
          retired_operators_script_hash,
          retired_operators_redeemer_index,
          fn(redeemer_data: Data) {
            expect retired_operators.SlashOperator { slashing_arguments } = redeemer_data
            slashing_arguments
          },
          redeemers,
        )
        expect SlashOperatorForBadState { .. } = slashing_reason_from_retired_operators

        // 2b-i. Same reward routing as the active arm: the retired
        //       operator's bond is the same single slashable tranche.
        operator_directory.bounty_routing_is_exact_v1(
          outputs,
          operator_directory.bounty_address_v1(fraud_prover),
          env.fraud_prover_reward,
        )
      }
      OperatorAlreadySlashed {
        active_operators_element_ref_input_index,
        retired_operators_element_ref_input_index,
      } ->
        // 2c. If the operator has already been slashed:
        //     The transaction must refer to elements from both the active
        //     and retired operators directories (which are ordered linked
        //     lists), and show that neither lists include the fraudulent
        //     operator.
        and {
          // 2c-i. No bond is consumed here, so no reward may be paid —
          //       the reward-exclusivity half that keeps a second claim
          //       against an already-forfeited bond unrewarded.
          no_output_pays_fraud_prover_reward_v1(
            outputs,
            fraud_prover,
            env.fraud_prover_reward,
          ),
          fraudulent_operator
            |> operator_directory.operator_is_not_a_member(
                reference_inputs: reference_inputs,
                element_ref_input_index: active_operators_element_ref_input_index,
              )
            |> active_operators.finalize_linked_list(
                active_operators_script_hash,
              ),
          fraudulent_operator
            |> operator_directory.operator_is_not_a_member(
                reference_inputs: reference_inputs,
                element_ref_input_index: retired_operators_element_ref_input_index,
              )
            |> retired_operators.finalize_linked_list(
                nft_policy_id: retired_operators_script_hash,
              ),
        }
      DescendantOfValidationTraceConviction ->
        // 2d. The removed block descends from a block convicted under the
        //     validation-trace category (admitted above): no directory
        //     input, no slash, and so no reward.
        no_output_pays_fraud_prover_reward_v1(
          outputs,
          fraud_prover,
          env.fraud_prover_reward,
        )
    }

  // Remove fraudulent block or its link from the state queue:
  // 3. Let `block_removal_approach` be a redeemer argument that specifies
  //    whether the fraudulent block itself can be removed:
  expect
    when block_removal_approach is {
      RemoveFraudulentBlocksLink {
        fraudulent_node_input_outref,
        fraudulent_node_output_index,
      } ->
        // 4a. If the fraudulent block has a link, its successor node must
        //     be removed first.
        //
        //     > [!NOTE]
        //     > The successor node is also considered fraudulent because
        //     > of getting appended to a fraudulent block, so it does not
        //     > need to have an associated fraud proof token. Its own
        //     > operator must match the slash: the authenticated list link proves
        //     > descent from the fraud-proved anchor, while the removed
        //     > header identifies its culpable operator after rotation.
        remove_fraudulent_blocks_link_v1(
          own_policy_id,
          m_availability_policy_id,
          inputs: inputs,
          outputs: outputs,
          mint: mint,
          fraudulent_operator: fraudulent_operator,
          fraudulent_blocks_header_hash: fraudulent_blocks_header_hash,
          fraudulent_node_input_outref: fraudulent_node_input_outref,
          fraudulent_node_output_index: fraudulent_node_output_index,
        )
      RemoveLastFraudulentBlock {
        anchor_element_input_outref,
        anchor_element_output_index,
      } ->
        // 4b. If the fraudulent block has no links, it can be removed
        //     from the very end of the state queue.
        remove_last_fraudulent_block_v1(
          own_policy_id,
          m_availability_policy_id,
          inputs: inputs,
          outputs: outputs,
          mint: mint,
          fraudulent_operator: fraudulent_operator,
          fraudulent_blocks_header_hash: fraudulent_blocks_header_hash,
          anchor_element_input_outref: anchor_element_input_outref,
          anchor_element_output_index: anchor_element_output_index,
        )
    }

  // Done. The fraud-proof reference input is verified at step 0 above.
  True
}

pub fn validate_merge_v1(
  hub_oracle_script_hash: PolicyId,
  correction_lock_script_hash: ByteArray,
  fee_accounts_policy_id: PolicyId,
  own_policy_id: PolicyId,
  self: Transaction,
  header_input_indices: ByteArray,
  confirmed_state_input_index: Int,
  confirmed_state_output_index: Int,
  mmr_append_witness: Option<MmrAppendWitness>,
  fee_credits: List<FeeCreditApproach>,
) -> Bool {
  let correction_lock_address = from_script(correction_lock_script_hash)
  expect
    correction_lock.references_idle(
      self.reference_inputs,
      hub_oracle_script_hash,
      correction_lock_address,
    )
  merge_to_confirmed_state(
    own_policy_id,
    fee_accounts_policy_id,
    self,
    header_input_indices,
    confirmed_state_input_index,
    confirmed_state_output_index,
    mmr_append_witness,
    fee_credits,
  )
}

fn require_operational_yield_v1(
  reference_script_auth_policy_id: PolicyId,
  role_asset_name: AssetName,
  yield_to_ref_input_index: Int,
  self: Transaction,
) -> Bool {
  let Transaction { reference_inputs, withdrawals, redeemers, .. } = self
  expect _yield_script_hash = state_queue_yield.require_authenticated_zero_yield(
    reference_inputs,
    withdrawals,
    redeemers,
    reference_script_auth_policy_id,
    role_asset_name,
    yield_to_ref_input_index,
  )
  True
}

validator mint(
  hub_oracle_script_hash: PolicyId,
  correction_lock_script_hash: ByteArray,
  reference_script_auth_policy_id: PolicyId,
) {
  mint(redeemer: MintRedeemer, own_policy_id: PolicyId, self: Transaction) {
    let correction_lock_address = from_script(correction_lock_script_hash)
    when redeemer is {
      InitV1 { output_index } -> {
        let Transaction { outputs, mint, validity_range, .. } = self

        expect Some(root_output) = outputs |> list.at(output_index)
        // The genesis root starts the state-queue element invariant: no
        // element output carries a reference script.
        expect element_output_has_no_reference_script(root_output)
        let correction_lock_output = correction_lock.unique_output(
          outputs,
          hub_oracle_script_hash,
          correction_lock_address,
        )
        expect
          correction_lock.decode_datum(correction_lock_output) == correction_lock.Idle
        expect
          quantity_of(mint, hub_oracle_script_hash, correction_lock.asset_name) == 1
        let (_current_time_lower, current_time_upper) = utils.get_inclusive_bounds_of_a_short_validity_range(
          validity_range,
        )

        expect Some(expected_genesis_state) = genesis_confirmed_state_v1(
          current_time_upper,
        )
        let expected_root_data: Data = expected_genesis_state

        expect
          linked_list.init(
            nonce_validated: quantity_of(
              mint,
              hub_oracle_script_hash,
              hub.asset_name,
            ) == 1,
            produced_element_output: root_output,
            tx_mint: mint,
            root_validator: fn(_, _root_lovelace: Lovelace, root_data: Data) -> Bool {
              root_data == expected_root_data
            },
          )
            |> linked_list.run_root_with(
                own_policy_id,
                confirmed_state_asset_name,
              )

        True
      }
      Deinit -> {
        let Transaction { inputs, outputs, mint, .. } = self

        // 1. Hub oracle NFT must be getting burnt.
        expect quantity_of(mint, hub_oracle_script_hash, hub.asset_name) == -1

        let correction_lock_input = correction_lock.unique_input(
          inputs,
          hub_oracle_script_hash,
          correction_lock_address,
        )
        expect
          correction_lock.decode_datum(correction_lock_input.output) == correction_lock.Idle
        expect
          quantity_of(mint, hub_oracle_script_hash, correction_lock.asset_name) == -1
        expect correction_lock.has_no_output(outputs, hub_oracle_script_hash)
        // 2. Linked list de-initialization must be valid. No other validations
        //    required.
        expect
          linked_list.deinit(
            inputs: inputs,
            tx_mint: mint,
            root_validator: fn(_, _, _) -> Bool { True },
          )
            |> linked_list.run_root_with(
                own_policy_id,
                confirmed_state_asset_name,
              )

        // Done.
        True
      }
      CommitBlockHeader { yield_to_ref_input_index, .. } ->
        require_operational_yield_v1(
          reference_script_auth_policy_id,
          state_queue_yield.commit_role,
          yield_to_ref_input_index,
          self,
        )
      RemoveUnavailableBlockAfterTimeout { yield_to_ref_input_index, .. } ->
        require_operational_yield_v1(
          reference_script_auth_policy_id,
          state_queue_yield.unavailable_timeout_role,
          yield_to_ref_input_index,
          self,
        )
      RemoveFraudulentBlockHeader { yield_to_ref_input_index, .. } ->
        require_operational_yield_v1(
          reference_script_auth_policy_id,
          state_queue_yield.fraud_removal_role,
          yield_to_ref_input_index,
          self,
        )
      MergeToConfirmedStateV1 { yield_to_ref_input_index, .. } ->
        require_operational_yield_v1(
          reference_script_auth_policy_id,
          state_queue_yield.merge_role,
          yield_to_ref_input_index,
          self,
        )
    }
  }

  else(_) {
    fail
  }
}

const sample_header_hash_a =
  #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const sample_header_hash_b =
  #"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

const sample_genesis_header_hash =
  #"00000000000000000000000000000000000000000000000000000000"

const sample_operator =
  #"cccccccccccccccccccccccccccccccccccccccccccccccccccccccc"

const sample_other_operator =
  #"dddddddddddddddddddddddddddddddddddddddddddddddddddddddd"

const sample_utxo_root_a =
  #"1111111111111111111111111111111111111111111111111111111111111111"

const sample_utxo_root_b =
  #"2222222222222222222222222222222222222222222222222222222222222222"

const sample_event_root =
  #"3333333333333333333333333333333333333333333333333333333333333333"

/// A one-deposit block moving the ledger root from a to b.
fn sample_header() -> HeaderV1 {
  HeaderV1 {
    prev_utxos_root: sample_utxo_root_a,
    utxos_root: sample_utxo_root_b,
    withdrawals_root: env.empty_merkle_tree_root,
    forced_transactions_root: env.empty_merkle_tree_root,
    transactions_root: env.empty_merkle_tree_root,
    deposits_root: sample_event_root,
    transition_trace_root: sample_event_root,
    event_to_step_root: sample_event_root,
    validation_traces_root: env.empty_merkle_tree_root,
    withdrawal_count: 0,
    forced_transaction_count: 0,
    l2_transaction_count: 0,
    deposit_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
    validation_trace_count: 0,
    start_time: 100,
    end_time: 200,
    block_slot: 0,
    expected_network_id: 0,
    min_fee_a: 0,
    min_fee_b: 0,
    total_fees: 0,
    prev_header_hash: sample_header_hash_a,
    operator_vkey: sample_operator,
    protocol_version: protocol_version_v1,
  }
}

test header_shape_control_and_protocol_mutations() {
  let control = sample_header()
  and {
    commit_block_header_output_is_valid_v1(control),
    !commit_block_header_output_is_valid_v1(
      HeaderV1 { ..control, protocol_version: 0 },
    ),
    !commit_block_header_output_is_valid_v1(
      HeaderV1 { ..control, protocol_version: 2 },
    ),
  }
}

/// The one-deposit block with no events: the same root move, every count zero and
/// every count-tied root empty.
fn sample_zero_event_header() -> HeaderV1 {
  HeaderV1 {
    ..sample_header(),
    deposits_root: env.empty_merkle_tree_root,
    transition_trace_root: env.empty_merkle_tree_root,
    event_to_step_root: env.empty_merkle_tree_root,
    deposit_count: 0,
    total_event_count: 0,
    transition_step_count: 0,
  }
}

/// Control: `header_shape_control_and_protocol_mutations`. The
/// zero-event header is well formed (`header_v1_is_valid`) and is refused only
/// by `total_event_count > 0` in `commit_block_header_output_is_valid_v1`.
test zero_event_header_is_refused_at_commit() {
  let empty = sample_zero_event_header()
  and {
    header_v1_is_valid(empty),
    !commit_block_header_output_is_valid_v1(empty),
    !commit_block_header_output_is_valid_v1(
      HeaderV1 { ..empty, utxos_root: empty.prev_utxos_root },
    ),
  }
}

/// Each event kind alone satisfies the commit's event-count rule.
test one_event_of_each_kind_commits() {
  let empty = sample_zero_event_header()
  and {
    commit_block_header_output_is_valid_v1(sample_header()),
    commit_block_header_output_is_valid_v1(
      HeaderV1 {
        ..empty,
        withdrawals_root: sample_event_root,
        transition_trace_root: sample_event_root,
        event_to_step_root: sample_event_root,
        withdrawal_count: 1,
        total_event_count: 1,
        transition_step_count: 1,
      },
    ),
    commit_block_header_output_is_valid_v1(
      HeaderV1 {
        ..empty,
        forced_transactions_root: sample_event_root,
        transition_trace_root: sample_event_root,
        event_to_step_root: sample_event_root,
        forced_transaction_count: 1,
        total_event_count: 1,
        transition_step_count: 1,
      },
    ),
    commit_block_header_output_is_valid_v1(
      HeaderV1 {
        ..empty,
        transactions_root: sample_event_root,
        transition_trace_root: sample_event_root,
        event_to_step_root: sample_event_root,
        l2_transaction_count: 1,
        total_event_count: 1,
        transition_step_count: 1,
      },
    ),
  }
}

test validation_context_scalar_control_and_mutations() {
  let control = sample_header()
  let supported_network_and_runtime_values = HeaderV1 {
    ..control,
    block_slot: 1,
    expected_network_id: 1,
    min_fee_a: 44,
    min_fee_b: 155_381,
  }
  and {
    commit_block_header_output_is_valid_v1(control),
    commit_block_header_output_is_valid_v1(supported_network_and_runtime_values),
    !commit_block_header_output_is_valid_v1(
      HeaderV1 { ..control, expected_network_id: -1 },
    ),
    !commit_block_header_output_is_valid_v1(
      HeaderV1 { ..control, expected_network_id: 2 },
    ),
    !commit_block_header_output_is_valid_v1(
      HeaderV1 { ..control, expected_network_id: 255 },
    ),
    !commit_block_header_output_is_valid_v1(
      HeaderV1 { ..control, min_fee_a: -1 },
    ),
    !commit_block_header_output_is_valid_v1(
      HeaderV1 { ..control, min_fee_b: -1 },
    ),
  }
}

test scheduled_operator_control_and_independent_mutations() {
  and {
    commit_block_header_operator_is_legitimate_v1(
      sample_operator,
      sample_operator,
      sample_operator,
    ),
    !commit_block_header_operator_is_legitimate_v1(
      sample_other_operator,
      sample_operator,
      sample_operator,
    ),
    !commit_block_header_operator_is_legitimate_v1(
      sample_operator,
      sample_operator,
      sample_other_operator,
    ),
    !commit_block_header_operator_is_legitimate_v1(
      sample_operator,
      sample_other_operator,
      sample_operator,
    ),
  }
}

test previous_header_control_and_independent_mutations() {
  let previous = sample_header()
  let output = HeaderV1 {
    ..sample_header(),
    prev_header_hash: sample_header_hash_b,
    prev_utxos_root: previous.utxos_root,
    start_time: previous.end_time,
    end_time: previous.end_time + 100,
  }
  and {
    commit_block_header_carries_previous_block_v1(
      output,
      sample_header_hash_b,
      previous,
    ),
    !commit_block_header_carries_previous_block_v1(
      HeaderV1 { ..output, prev_header_hash: sample_header_hash_a },
      sample_header_hash_b,
      previous,
    ),
    !commit_block_header_carries_previous_block_v1(
      HeaderV1 { ..output, prev_utxos_root: sample_utxo_root_a },
      sample_header_hash_b,
      previous,
    ),
    !commit_block_header_carries_previous_block_v1(
      HeaderV1 { ..output, start_time: previous.end_time - 1 },
      sample_header_hash_b,
      previous,
    ),
    !commit_block_header_carries_previous_block_v1(
      HeaderV1 { ..output, start_time: previous.end_time + 1 },
      sample_header_hash_b,
      previous,
    ),
  }
}

test confirmed_genesis_control_and_independent_mutations() {
  expect Some(genesis) = genesis_confirmed_state_v1(100)
  let output = HeaderV1 {
    ..sample_header(),
    prev_header_hash: sample_genesis_header_hash,
    prev_utxos_root: env.empty_merkle_tree_root,
  }
  and {
    commit_block_header_carries_confirmed_state_v1(output, genesis),
    !commit_block_header_carries_confirmed_state_v1(
      HeaderV1 { ..output, prev_header_hash: sample_header_hash_b },
      genesis,
    ),
    !commit_block_header_carries_confirmed_state_v1(
      HeaderV1 { ..output, prev_utxos_root: sample_utxo_root_b },
      genesis,
    ),
    !commit_block_header_carries_confirmed_state_v1(
      HeaderV1 { ..output, start_time: genesis.end_time - 1 },
      genesis,
    ),
    !commit_block_header_carries_confirmed_state_v1(
      HeaderV1 { ..output, start_time: genesis.end_time + 1 },
      genesis,
    ),
  }
}

test confirmed_ordinary_control_and_independent_mutations() {
  let ordinary = ConfirmedState {
    header_hash: sample_header_hash_b,
    prev_header_hash: sample_header_hash_a,
    utxo_root: sample_utxo_root_a,
    start_time: 0,
    end_time: 100,
    protocol_version: protocol_version_v1,
    event_blocks_count: 0,
    mmr_root: mmr.mmr_empty_root,
  }
  let output = HeaderV1 {
    ..sample_header(),
    prev_header_hash: sample_header_hash_b,
  }
  and {
    commit_block_header_carries_confirmed_state_v1(output, ordinary),
    !commit_block_header_carries_confirmed_state_v1(
      output,
      ConfirmedState { ..ordinary, header_hash: sample_header_hash_a },
    ),
    !commit_block_header_carries_confirmed_state_v1(
      output,
      ConfirmedState { ..ordinary, end_time: ordinary.end_time + 1 },
    ),
  }
}

// ## Fraud-prover reward routing
//
// The lovelace figure below is decision 0002 §2.2's bounded-acceptance
// `fraud_prover_reward` (400 tADA) used purely as a **test vector**. Nothing
// here is an economics authority: the compiled validator routes
// `env.fraud_prover_reward` unchanged. Exercising the seams at the bounded
// profile amount makes "one lovelace over" and "one lovelace under"
// observable without duplicating the environment as test authority.

const d3_fraud_prover =
  #"eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee"

const d3_other_key = #"ffffffffffffffffffffffffffffffffffffffffffffffffffffffff"

const d3_reward: Lovelace = 400_000_000

const d3_foreign_policy =
  #"abababababababababababababababababababababababababababab"

fn d3_reward_output(lovelace: Lovelace) -> Output {
  Output {
    address: from_verification_key(d3_fraud_prover),
    value: assets.from_lovelace(lovelace),
    datum: NoDatum,
    reference_script: None,
  }
}

fn d3_unrelated_output() -> Output {
  Output {
    address: from_verification_key(d3_other_key),
    value: assets.from_lovelace(d3_reward),
    datum: NoDatum,
    reference_script: None,
  }
}

/// Reward exactness: the reward reaches the fraud prover's enterprise address and
/// nowhere else, at exactly the ruled amount. Over- and under-payment are
/// refused symmetrically because the slashed node pays this output and the
/// pinned transaction fee, so a lovelace either way is taken from the
/// treasury's share or from the prover's.
test d3_reward_output_exactness_control_and_mutations() {
  let control = d3_reward_output(d3_reward)
  and {
    operator_directory.bounty_output_is_exact_v1(
      control,
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_output_is_exact_v1(
      d3_reward_output(d3_reward + 1),
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_output_is_exact_v1(
      d3_reward_output(d3_reward - 1),
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_output_is_exact_v1(
      Output { ..control, address: from_verification_key(d3_other_key) },
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_output_is_exact_v1(
      Output {
        ..control,
        address: from_verification_key(d3_fraud_prover)
          |> with_delegation_key(d3_other_key),
      },
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_output_is_exact_v1(
      Output { ..control, address: from_script(d3_fraud_prover) },
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_output_is_exact_v1(
      Output {
        ..control,
        value: assets.from_lovelace(d3_reward)
          |> assets.add(d3_foreign_policy, "smuggled", 1),
      },
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_output_is_exact_v1(
      Output { ..control, reference_script: Some(d3_foreign_policy) },
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_output_is_exact_v1(
      Output { ..control, datum: InlineDatum(0) },
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
  }
}

/// Reward routing: exactly one output pays the prover's bounty address, and it is
/// the exact reward. No such output is accepted only while the expected reward
/// is zero. Under either release profile a missing reward output is a
/// refusal, because paying nothing is not paying `fraud_prover_reward`.
test d3_reward_routing_control_and_mutations() {
  let control = [d3_unrelated_output(), d3_reward_output(d3_reward)]
  let delegated_reward = Output {
    ..d3_reward_output(d3_reward),
    address: from_verification_key(d3_fraud_prover)
      |> with_delegation_key(d3_other_key),
  }
  and {
    operator_directory.bounty_routing_is_exact_v1(
      control,
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    operator_directory.bounty_routing_is_exact_v1(
      [d3_unrelated_output()],
      operator_directory.bounty_address_v1(d3_fraud_prover),
      0,
    ),
    !operator_directory.bounty_routing_is_exact_v1(
      [d3_unrelated_output()],
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_routing_is_exact_v1(
      [d3_unrelated_output(), delegated_reward],
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_routing_is_exact_v1(
      [d3_unrelated_output(), d3_reward_output(d3_reward + 1)],
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_routing_is_exact_v1(
      [d3_unrelated_output(), d3_reward_output(d3_reward - 1)],
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_routing_is_exact_v1(
      [d3_reward_output(d3_reward), d3_reward_output(d3_reward + 1)],
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !operator_directory.bounty_routing_is_exact_v1(
      [d3_reward_output(d3_reward), d3_reward_output(d3_reward)],
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
  }
}

/// Reward exclusivity: the arms that consume no bond may pay no reward. The second
/// row is the double-claim refusal — a repeat `RemoveFraudulentBlockHeader`
/// against an already-forfeited bond (the only shape a duplicate fraud-proof
/// token for the same header can take) cannot carry the payout.
///
/// The third row states the guard's exact reach: only reward-*shaped*
/// payments are refused, so any other amount passes. The guard states the
/// exclusivity rule and protects no bond; a directory spend bundled into the same transaction
/// answers to its own validator for its lovelace.
test d4_reward_exclusivity_control_and_double_claim() {
  and {
    no_output_pays_fraud_prover_reward_v1(
      [d3_unrelated_output()],
      d3_fraud_prover,
      d3_reward,
    ),
    !no_output_pays_fraud_prover_reward_v1(
      [d3_unrelated_output(), d3_reward_output(d3_reward)],
      d3_fraud_prover,
      d3_reward,
    ),
    no_output_pays_fraud_prover_reward_v1(
      [d3_reward_output(d3_reward + 1)],
      d3_fraud_prover,
      d3_reward,
    ),
  }
}

/// A duplicate-registration slash pays its bounty claimant
/// exactly the reward. Bundled with an already-slashed or exempt removal whose
/// fraud prover is that claimant, the bounty is reward-shaped and the removal
/// refuses the transaction; with another claimant it does not. The slash and
/// the removal go through as separate transactions.
test d4_refuses_a_bundled_slash_bounty_to_the_fraud_prover() {
  let bounty_to_prover = d3_reward_output(d3_reward)
  let bounty_to_other = d3_unrelated_output()
  and {
    operator_directory.bounty_routing_is_exact_v1(
      [bounty_to_prover],
      operator_directory.bounty_address_v1(d3_fraud_prover),
      d3_reward,
    ),
    !no_output_pays_fraud_prover_reward_v1(
      [bounty_to_prover],
      d3_fraud_prover,
      d3_reward,
    ),
    operator_directory.bounty_routing_is_exact_v1(
      [bounty_to_other],
      operator_directory.bounty_address_v1(d3_other_key),
      d3_reward,
    ),
    no_output_pays_fraud_prover_reward_v1(
      [bounty_to_other],
      d3_fraud_prover,
      d3_reward,
    ),
  }
}
