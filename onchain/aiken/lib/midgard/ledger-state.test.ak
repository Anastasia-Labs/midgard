use aiken/cbor
use aiken/crypto
use cardano/transaction.{OutputReference}
use midgard/common/mmr
use midgard/ledger_state
use midgard/state_queue

fn sample_header_v1() -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    prev_utxos_root: #"0101010101010101010101010101010101010101010101010101010101010101",
    utxos_root: #"0202020202020202020202020202020202020202020202020202020202020202",
    withdrawals_root: ledger_state.genesis_utxo_root,
    forced_transactions_root: ledger_state.genesis_utxo_root,
    transactions_root: #"0303030303030303030303030303030303030303030303030303030303030303",
    deposits_root: ledger_state.genesis_utxo_root,
    transition_trace_root: #"0404040404040404040404040404040404040404040404040404040404040404",
    event_to_step_root: #"0505050505050505050505050505050505050505050505050505050505050505",
    validation_traces_root: ledger_state.genesis_utxo_root,
    withdrawal_count: 0,
    forced_transaction_count: 0,
    l2_transaction_count: 1,
    deposit_count: 0,
    total_event_count: 1,
    transition_step_count: 1,
    validation_trace_count: 0,
    start_time: 1,
    end_time: 2,
    block_slot: 0,
    expected_network_id: 0,
    min_fee_a: 0,
    min_fee_b: 0,
    total_fees: 0,
    prev_header_hash: #"06060606060606060606060606060606060606060606060606060606",
    operator_vkey: #"07070707070707070707070707070707070707070707070707070707",
    protocol_version: ledger_state.protocol_version_v1,
  }
}

test l01_header_v1_aiken_cbor_and_hash_vector_is_exact() {
  let encoded = cbor.serialise(sample_header_v1())
  and {
    encoded == #"d8799f582001010101010101010101010101010101010101010101010101010101010101015820020202020202020202020202020202020202020202020202020202020202020258200e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a858200e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a85820030303030303030303030303030303030303030303030303030303030303030358200e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8582004040404040404040404040404040404040404040404040404040404040404045820050505050505050505050505050505050505050505050505050505050505050558200e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a80000010001010001020000000000581c06060606060606060606060606060606060606060606060606060606581c0707070707070707070707070707070707070707070707070707070701ff",
    crypto.blake2b_224(encoded) == #"0acad276037384f829d1f6aae4f941112d5d97fb3bff54d912f8a9ac",
    ledger_state.header_v1_is_valid(sample_header_v1()),
  }
}

test l02_header_v1_event_counts_are_exact() {
  and {
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 {
        ..sample_header_v1(),
        forced_transaction_count: 1,
      },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 { ..sample_header_v1(), transition_step_count: 0 },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 { ..sample_header_v1(), protocol_version: 2 },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 { ..sample_header_v1(), total_fees: -1 },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 {
        ..sample_header_v1(),
        transactions_root: ledger_state.genesis_utxo_root,
        deposits_root: #"0303030303030303030303030303030303030303030303030303030303030303",
        l2_transaction_count: 0,
        deposit_count: 1,
        total_fees: 1,
      },
    ),
    ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 { ..sample_header_v1(), total_fees: 2_500 },
    ),
  }
}

test l03_state_queue_node_v1_aiken_topology_and_datum_vector_is_exact() {
  let node: state_queue.StateQueueNode = state_queue.StateQueueNode {
    proven_fraud: None,
    header: sample_header_v1(),
    block_time: sample_header_v1().end_time,
    da_commitment: #"cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc",
    availability_challenge: None,
  }
  cbor.serialise(node) == #"d8799fd8799f582001010101010101010101010101010101010101010101010101010101010101015820020202020202020202020202020202020202020202020202020202020202020258200e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a858200e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a85820030303030303030303030303030303030303030303030303030303030303030358200e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8582004040404040404040404040404040404040404040404040404040404040404045820050505050505050505050505050505050505050505050505050505050505050558200e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a80000010001010001020000000000581c06060606060606060606060606060606060606060606060606060606581c0707070707070707070707070707070707070707070707070707070701ff025820ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccd87a80d87a80ff"
}

test l04_init_v1_and_merge_to_confirmed_state_v1_aiken_vectors_are_exact() {
  let init: state_queue.MintRedeemer = state_queue.InitV1 { output_index: 2 }
  let merge: state_queue.MintRedeemer = state_queue.MergeToConfirmedStateV1 {
    yield_to_ref_input_index: 0,
    header_node_key: #"11111111111111111111111111111111111111111111111111111111",
    confirmed_state_input_outref: OutputReference {
      transaction_id: #"4444444444444444444444444444444444444444444444444444444444444444",
      output_index: 0,
    },
    confirmed_state_output_index: 0,
    mmr_append_witness: Some(
      mmr.MmrAppendWitness {
        carry_peaks: [
          #"2121212121212121212121212121212121212121212121212121212121212121",
        ],
        tail_bag: mmr.mmr_empty_root,
      },
    ),
    fee_credit: None,
  }
  and {
    cbor.serialise(init) == #"d8799f02ff",
    cbor.serialise(merge) == #"d87e9f00581c11111111111111111111111111111111111111111111111111111111d8799f5820444444444444444444444444444444444444444444444444444444444444444400ff00d8799fd8799f9f58202121212121212121212121212121212121212121212121212121212121212121ff58200000000000000000000000000000000000000000000000000000000000000000ffffd87a80ff",
  }
}

fn confirmed_state(
  header_hash: ByteArray,
  prev_header_hash: ByteArray,
  utxo_root: ByteArray,
  start_time: Int,
  end_time: Int,
  protocol_version: Int,
) -> ledger_state.ConfirmedState {
  ledger_state.ConfirmedState {
    header_hash,
    prev_header_hash,
    utxo_root,
    start_time,
    end_time,
    protocol_version,
    event_blocks_count: 0,
    mmr_root: mmr.mmr_empty_root,
  }
}

test genesis_confirmed_state_is_the_exact_sentinel() {
  let exact_genesis = confirmed_state(
    ledger_state.genesis_header_hash,
    ledger_state.genesis_header_hash,
    ledger_state.genesis_utxo_root,
    10,
    10,
    ledger_state.genesis_protocol_version,
  )
  and {
    ledger_state.genesis_confirmed_state_v1(10) == Some(exact_genesis),
    ledger_state.genesis_confirmed_state_v1(-1) == None,
  }
}

test l05_header_v1_counted_roots_require_canonical_hash_length() {
  let valid_header = sample_header_v1()
  let zero_header = ledger_state.HeaderV1 {
    ..valid_header,
    transactions_root: ledger_state.genesis_utxo_root,
    transition_trace_root: ledger_state.genesis_utxo_root,
    event_to_step_root: ledger_state.genesis_utxo_root,
    l2_transaction_count: 0,
    total_event_count: 0,
    transition_step_count: 0,
  }
  and {
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 { ..valid_header, transition_trace_root: #"aa" },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 {
        ..valid_header,
        transition_trace_root: #"0404040404040404040404040404040404040404040404040404040404040404aa",
      },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 {
        ..valid_header,
        transition_trace_root: ledger_state.genesis_utxo_root,
      },
    ),
    ledger_state.header_v1_is_valid(valid_header),
    ledger_state.header_v1_is_valid(zero_header),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 {
        ..zero_header,
        transition_trace_root: valid_header.transition_trace_root,
      },
    ),
  }
}

// The block commits no validation-trace descriptor, so the validation-trace
// pair is the empty tree with count zero whatever the block carries.
test l06_header_v1_validation_trace_pair_is_the_empty_tree() {
  let pinned = sample_header_v1()
  let busy = ledger_state.HeaderV1 {
    ..pinned,
    forced_transactions_root: #"0909090909090909090909090909090909090909090909090909090909090909",
    forced_transaction_count: 1,
    total_event_count: 2,
    transition_step_count: 2,
  }
  let descriptor_root = #"0808080808080808080808080808080808080808080808080808080808080808"
  and {
    ledger_state.header_v1_is_valid(pinned),
    ledger_state.header_v1_is_valid(busy),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 { ..busy, validation_traces_root: descriptor_root },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 { ..busy, validation_trace_count: 1 },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 { ..busy, validation_trace_count: 2 },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 {
        ..busy,
        validation_traces_root: descriptor_root,
        validation_trace_count: 2,
      },
    ),
    !ledger_state.header_v1_is_valid(
      ledger_state.HeaderV1 { ..busy, validation_trace_count: -1 },
    ),
  }
}

test l07_header_v1_l2_transaction_count_and_user_event_bounds() {
  let base = sample_header_v1()
  let non_empty_root = #"0909090909090909090909090909090909090909090909090909090909090909"
  let max_l2 = ledger_state.HeaderV1 {
    ..base,
    l2_transaction_count: 150_000,
    total_event_count: 150_000,
    transition_step_count: 150_000,
  }
  let over_max_l2 = ledger_state.HeaderV1 {
    ..base,
    l2_transaction_count: 150_001,
    total_event_count: 150_001,
    transition_step_count: 150_001,
  }
  let max_combined = ledger_state.HeaderV1 {
    ..base,
    withdrawals_root: non_empty_root,
    forced_transactions_root: non_empty_root,
    deposits_root: non_empty_root,
    withdrawal_count: 10_000,
    forced_transaction_count: 10_000,
    l2_transaction_count: 150_000,
    deposit_count: 10_000,
    total_event_count: 180_000,
    transition_step_count: 180_000,
  }
  let over_max_withdrawal = ledger_state.HeaderV1 {
    ..max_combined,
    withdrawal_count: 10_001,
    total_event_count: 180_001,
    transition_step_count: 180_001,
  }
  let over_max_forced = ledger_state.HeaderV1 {
    ..max_combined,
    forced_transaction_count: 10_001,
    total_event_count: 180_001,
    transition_step_count: 180_001,
  }
  let over_max_deposit = ledger_state.HeaderV1 {
    ..max_combined,
    deposit_count: 10_001,
    total_event_count: 180_001,
    transition_step_count: 180_001,
  }
  and {
    ledger_state.max_l2_transaction_count_v1 == 150_000,
    ledger_state.max_withdrawal_count_v1 == 10_000,
    ledger_state.max_forced_transaction_count_v1 == 10_000,
    ledger_state.max_deposit_count_v1 == 10_000,
    ledger_state.header_v1_is_valid(max_l2),
    !ledger_state.header_v1_is_valid(over_max_l2),
    ledger_state.header_v1_is_valid(max_combined),
    !ledger_state.header_v1_is_valid(over_max_withdrawal),
    !ledger_state.header_v1_is_valid(over_max_forced),
    !ledger_state.header_v1_is_valid(over_max_deposit),
  }
}
