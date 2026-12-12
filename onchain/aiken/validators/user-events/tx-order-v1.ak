use aiken/cbor
use aiken/crypto.{ScriptHash}
use aiken/merkle_patricia_forestry as mpf
use aiken_design_patterns/linked_list
use aiken_design_patterns/singular_utxo_indexer
use cardano/address
use cardano/assets.{PolicyId, add}
use cardano/transaction.{
  InlineDatum, Input, Mint, NoDatum, Output, OutputReference, Transaction,
}
use env
use midgard/common/mmr
use midgard/common/utils
use midgard/hub_oracle as hub
use midgard/ledger_state.{
  ConfirmedState, ForcedInclusionTxV1, ForcedTxProofSourceV1, TxOrderEventV1,
  TxOrderPayloadV1,
}
use midgard/rejection_reason_v1
use midgard/state_queue
use midgard/transition_trace
use midgard/user_events
use midgard/user_events/tx_order_v1.{
  Datum, Membership, MintRedeemer, SpendRedeemer, admitted_order_datum,
  forced_inclusion_key_value, forced_tx_is_admissible_v1,
  material_carriage_matches_event, verify_order_material,
}

validator spend(hub_oracle: ScriptHash) {
  spend(
    datum: Option<Datum>,
    redeemer: SpendRedeemer,
    own_out_ref: OutputReference,
    tx: Transaction,
  ) {
    let Transaction { inputs, outputs, reference_inputs, redeemers, .. } = tx

    let
        SpendRedeemer {
          input_index,
          output_index,
          hub_ref_input_index,
          confirmed_state_ref_input_index,
          burn_redeemer_index,
          block_proof,
          membership,
          validity_override,
        }
      = redeemer

    let
        hub.Datum {
          tx_order: tx_order_policy_id,
          state_queue: state_queue_policy_id,
          ..
        }
      = hub.get_datum(reference_inputs, hub_oracle, hub_ref_input_index)

    let ConfirmedState { mmr_root, .. } = state_queue.get_confirmed_state(
      reference_inputs,
      state_queue_policy_id,
      confirmed_state_ref_input_index,
    )
    expect mmr.mmr_verify_leaf(mmr_root, block_proof)
    let forced_transactions_root = block_proof.forced_transactions_root

    expect Some(tx_order_datum) = datum
    let
        user_events.OptimisticDatum {
          event: tx_order_event,
          inclusion_time: _inclusion_time,
          refund_address,
          refund_datum,
          ..
        }
      = tx_order_datum

    expect
        MintRedeemer {
          event: user_events.BurnEventNFT {
            nonce_asset_name: burn_asset_name,
            ..
          },
          ..
        }: MintRedeemer
      = utils.get_redeemer_at(
      redeemers,
      Mint(tx_order_policy_id),
      burn_redeemer_index,
    )

    let input, output <- singular_utxo_indexer.one_to_one(
      input_index,
      output_index,
      own_out_ref,
      inputs,
      outputs,
      True,
    )

    let Input { output: Output { value: own_value, .. }, .. } = input
    expect
        Output {
          address: output_address,
          value: output_value,
          datum: output_datum,
          reference_script: None,
        }
      = output
    expect output_address == refund_address
    expect output_datum == refund_datum
    expect
      output_value == (
        own_value
          |> add(tx_order_policy_id, burn_asset_name, -1)
      )
    let tx_order_id, forced_inclusion_tx <- forced_inclusion_key_value(
      tx_order_event_data: tx_order_event,
      validity_override: validity_override,
    )

    let Membership { phas_root, count, proof } = membership
    expect count > 0
    expect
      transition_trace.counted_root_is_consistent(
        transition_trace.ForcedTransactionsV1RootDomain,
        forced_transactions_root,
        phas_root,
        count,
      )
    mpf.has(
      mpf.from_root(phas_root),
      cbor.serialise(tx_order_id),
      cbor.serialise(forced_inclusion_tx),
      proof,
    )
  }

  else(_) {
    fail
  }
}

/// `field_preimage_certificate_policy_id` is the §8.6 certificate minting
/// policy, consulted by the field-access door on tier-3 carriage only. It is the
/// same deployment role the validation-trace validators take, so one deployed
/// certificate policy serves both readers.
validator mint(
  hub_oracle: ScriptHash,
  field_preimage_certificate_policy_id: PolicyId,
) {
  mint(redeemer: MintRedeemer, own_policy: PolicyId, tx: Transaction) {
    let MintRedeemer { event, material_carriage } = redeemer

    // A burn reads no material, so it must carry no vector rather than carry one
    // nothing looks at: an unread wire field is where a second spelling of the
    // same transaction hides (§6.1). The rule lives in the library so it has a
    // refuting negative — this module has no test harness.
    expect material_carriage_matches_event(event, material_carriage)

    let l1_id, output_tx_order_value, order_data <- user_events.validate_mint(
      hub_oracle,
      fn(hub_datum) {
        let hub.Datum { tx_order_addr, .. } = hub_datum
        tx_order_addr
      },
      // A tx-order's validity range is closed and at most the event range long.
      fn(validity_range) {
        let (_, valid_to) = utils.get_inclusive_bounds_of_a_bounded_validity_range(
          validity_range,
          env.max_event_validity_range_length,
        )
        valid_to
      },
      event,
      own_policy,
      tx,
    )

    let output_tx_order_nft_triplet = utils.get_single_asset_from_value_apart_from_ada(
      output_tx_order_value,
    )
    expect output_tx_order_nft_triplet == (own_policy, l1_id, 1)

    // validate_mint checked only the first three datum fields; hold the whole
    // datum to the admitted order type.
    let order = admitted_order_datum(order_data)
    forced_tx_is_admissible_v1(
      verify_order_material(
        order.event.tx,
        material_carriage,
        tx.reference_inputs,
        field_preimage_certificate_policy_id,
      ),
    )
  }

  else(_) {
    fail
  }
}

// ---------------------------------------------------------------------------
// Spend handler tests: ConfirmedState MMR + forced_transactions_root MPF
// ---------------------------------------------------------------------------

const test_hub_policy =
  #"c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0"

const test_sq_policy =
  #"c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1"

const test_order_policy =
  #"c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2"

const test_owner_vkh =
  #"77777777777777777777777777777777777777777777777777777777"

const test_tx_id =
  #"3333333333333333333333333333333333333333333333333333333333333333"

const test_order_tx_id =
  #"4444444444444444444444444444444444444444444444444444444444444444"

const test_commit_hash =
  #"5555555555555555555555555555555555555555555555555555555555555555"

fn test_spend_fixture() -> (Datum, SpendRedeemer, OutputReference, Transaction) {
  let s = address.from_script
  let misc = #"a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0"
  let order_id = OutputReference { transaction_id: test_tx_id, output_index: 4 }
  let nonce_name = user_events.out_ref_to_nonce(order_id)
  let source = ForcedTxProofSourceV1 {
    compact_cbor: #"01",
    witness_set_compact_cbor: #"0203",
    field_preimage_lengths_cbor: #"04",
  }
  let event = TxOrderEventV1 {
    id: order_id,
    tx: TxOrderPayloadV1 {
      tx_id: test_order_tx_id,
      transaction_commitment: test_commit_hash,
      submitted_source: source,
    },
  }
  let order_datum: Datum = user_events.OptimisticDatum {
    event,
    inclusion_time: 123,
    witness: misc,
    refund_address: address.from_verification_key(test_owner_vkh),
    refund_datum: NoDatum,
  }
  let verdict = rejection_reason_v1.ForcedTxValid
  let forced_tx = ForcedInclusionTxV1 {
    tx_id: test_order_tx_id,
    submitted_source: source,
    verdict,
  }
  let phas_root = mpf.insert(
    mpf.empty,
    cbor.serialise(order_id),
    cbor.serialise(forced_tx),
    [],
  )
    |> mpf.root
  let forced_root = transition_trace.commit_counted_root(
    transition_trace.ForcedTransactionsV1RootDomain,
    phas_root,
    1,
  )
  let mmr_root = mmr.mmr_append(
    0,
    mmr.mmr_empty_root,
    env.empty_merkle_tree_root,
    forced_root,
    mmr.MmrAppendWitness { carry_peaks: [], tail_bag: mmr.mmr_empty_root },
  )
  let block_proof = mmr.EventBlockProof {
    withdrawals_root: env.empty_merkle_tree_root,
    forced_transactions_root: forced_root,
    path_bits: 0,
    siblings: [],
    prefix_peaks: [],
    tail_bag: mmr.mmr_empty_root,
  }
  let hub_datum: Data = hub.Datum {
    registered_operators: misc,
    active_operators: misc,
    retired_operators: misc,
    scheduler: misc,
    state_queue: test_sq_policy,
    fraud_proof_catalogue: misc,
    fraud_proof: misc,
    deposit: misc,
    withdrawal: misc,
    tx_order: test_order_policy,
    registered_operators_addr: s(misc),
    active_operators_addr: s(misc),
    retired_operators_addr: s(misc),
    scheduler_addr: s(misc),
    state_queue_addr: s(test_sq_policy),
    fraud_proof_catalogue_addr: s(misc),
    fraud_proof_addr: s(misc),
    deposit_addr: s(misc),
    withdrawal_addr: s(misc),
    tx_order_addr: s(test_order_policy),
    reserve_addr: s(misc),
    reserve_observer: misc,
    fee_accounts: #"54545454545454545454545454545454545454545454545454545454",
    fee_accounts_addr: s(misc),
  }
  let confirmed_el: Data = linked_list.Element {
    data: linked_list.Root {
      data: ConfirmedState {
        header_hash: #"01",
        prev_header_hash: #"02",
        utxo_root: #"03",
        start_time: 0,
        end_time: 500,
        protocol_version: ledger_state.protocol_version_v1,
        event_blocks_count: 1,
        mmr_root,
      },
    },
    link: None,
  }
  let own_out_ref = OutputReference {
    transaction_id: test_tx_id,
    output_index: 0,
  }
  let burn_redeemer: Data = MintRedeemer {
    event: user_events.BurnEventNFT {
      nonce_asset_name: nonce_name,
      witness_unregistration_redeemer_index: 0,
    },
    material_carriage: [],
  }
  let tx = Transaction {
    ..transaction.placeholder,
    inputs: [
      Input {
        output_reference: own_out_ref,
        output: Output {
          address: s(test_order_policy),
          value: assets.from_lovelace(5_000_000)
            |> add(test_order_policy, nonce_name, 1),
          datum: InlineDatum(order_datum),
          reference_script: None,
        },
      },
    ],
    reference_inputs: [
      Input {
        output_reference: OutputReference {
          transaction_id: test_tx_id,
          output_index: 10,
        },
        output: Output {
          address: s(test_hub_policy),
          value: assets.from_lovelace(2_000_000)
            |> add(test_hub_policy, hub.asset_name, 1),
          datum: InlineDatum(hub_datum),
          reference_script: None,
        },
      },
      Input {
        output_reference: OutputReference {
          transaction_id: test_tx_id,
          output_index: 11,
        },
        output: Output {
          address: s(test_sq_policy),
          value: assets.from_lovelace(2_000_000)
            |> add(test_sq_policy, state_queue.confirmed_state_asset_name, 1),
          datum: InlineDatum(confirmed_el),
          reference_script: None,
        },
      },
    ],
    outputs: [
      Output {
        address: address.from_verification_key(test_owner_vkh),
        value: assets.from_lovelace(5_000_000),
        datum: NoDatum,
        reference_script: None,
      },
    ],
    redeemers: [Pair(Mint(test_order_policy), burn_redeemer)],
  }
  let redeemer = SpendRedeemer {
    input_index: 0,
    output_index: 0,
    hub_ref_input_index: 0,
    confirmed_state_ref_input_index: 1,
    burn_redeemer_index: 0,
    block_proof,
    membership: Membership { phas_root, count: 1, proof: [] },
    validity_override: verdict,
  }
  (order_datum, redeemer, own_out_ref, tx)
}

test tx_order_spend_accepts_honest_mmr_and_mpf_proof() {
  let (datum, redeemer, own_out_ref, tx) = test_spend_fixture()
  spend.spend(test_hub_policy, Some(datum), redeemer, own_out_ref, tx)
}

test tx_order_spend_rejects_forged_mmr_block_proof() fail {
  let (datum, redeemer, own_out_ref, tx) = test_spend_fixture()
  let bad = SpendRedeemer {
    ..redeemer,
    block_proof: mmr.EventBlockProof {
      ..redeemer.block_proof,
      tail_bag: test_order_tx_id,
    },
  }
  spend.spend(test_hub_policy, Some(datum), bad, own_out_ref, tx)
}

test tx_order_spend_rejects_zero_count_membership() fail {
  let (datum, redeemer, own_out_ref, tx) = test_spend_fixture()
  let bad = SpendRedeemer {
    ..redeemer,
    membership: Membership { ..redeemer.membership, count: 0 },
  }
  spend.spend(test_hub_policy, Some(datum), bad, own_out_ref, tx)
}

test tx_order_spend_rejects_mismatched_refund_output() fail {
  let (datum, redeemer, own_out_ref, tx) = test_spend_fixture()
  expect [refund] = tx.outputs
  spend.spend(
    test_hub_policy,
    Some(datum),
    redeemer,
    own_out_ref,
    Transaction {
      ..tx,
      outputs: [Output { ..refund, value: assets.from_lovelace(4_999_999) }],
    },
  )
}
