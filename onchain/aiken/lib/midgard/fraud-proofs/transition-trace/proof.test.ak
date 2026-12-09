use aiken/builtin
use aiken/cbor
use aiken/crypto.{blake2b_256}
use aiken/merkle_patricia_forestry.{Leaf}
use aiken/merkle_patricia_forestry as mpf
use aiken/merkle_patricia_forestry/helpers.{combine, nibble, suffix}
use aiken/merkle_patricia_forestry/merkling.{null_hash}
use aiken/primitive/bytearray
use cardano/address.{Address}
use cardano/assets
use cardano/transaction.{InlineDatum, Input, NoDatum, Output, OutputReference}
use env
use midgard/cbor_deserialise
use midgard/common/utils
use midgard/event_history/order_facts
use midgard/event_history/proof_fixture as history
use midgard/forced_submission_fixture as forced_fixture
use midgard/fraud_proofs/native_tx/compact as native_compact
use midgard/fraud_proofs/native_tx/components as native_components
use midgard/fraud_proofs/native_tx/preimages as native_preimages
use midgard/fraud_proofs/native_tx/transaction as native_transaction
use midgard/fraud_proofs/native_tx/types as native_types
use midgard/fraud_proofs/transition_trace/proof
use midgard/fraud_proofs/transition_trace/timing_fixture
use midgard/hub_oracle
use midgard/ledger_output_descriptor_v1
use midgard/ledger_state
use midgard/mpf_branch_opening_fixture as opening_fixture
use midgard/native_tx_field_access_v1
use midgard/rejection_reason_v1
use midgard/transition_trace
use midgard/user_events
use midgard/user_events/tx_order_v1 as tx_order

const h28_a = #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const h28_b = #"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

const h32_a =
  #"1111111111111111111111111111111111111111111111111111111111111111"

const h32_b =
  #"2222222222222222222222222222222222222222222222222222222222222222"

const h32_c =
  #"3333333333333333333333333333333333333333333333333333333333333333"

const h64_a =
  #"44444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444444"

const fraud_category_id = #"00000004"

const zero_hash =
  #"0000000000000000000000000000000000000000000000000000000000000000"

fn out_ref(ix: Int) -> OutputReference {
  OutputReference { transaction_id: h32_a, output_index: ix }
}

fn dummy_address() -> Address {
  address.from_script(h28_a)
}

fn dummy_hub_datum() -> hub_oracle.Datum {
  hub_oracle.Datum {
    registered_operators: h28_a,
    active_operators: h28_a,
    retired_operators: h28_a,
    scheduler: h28_a,
    state_queue: h28_a,
    fraud_proof_catalogue: h28_a,
    fraud_proof: h28_a,
    deposit: h28_a,
    withdrawal: h28_a,
    tx_order: h28_a,
    registered_operators_addr: dummy_address(),
    active_operators_addr: dummy_address(),
    retired_operators_addr: dummy_address(),
    scheduler_addr: dummy_address(),
    state_queue_addr: dummy_address(),
    fraud_proof_catalogue_addr: dummy_address(),
    fraud_proof_addr: dummy_address(),
    deposit_addr: dummy_address(),
    withdrawal_addr: dummy_address(),
    tx_order_addr: dummy_address(),
    reserve_addr: dummy_address(),
    reserve_observer: h28_a,
    fee_accounts: h28_a,
    fee_accounts_addr: dummy_address(),
  }
}

fn base_header() -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    prev_utxos_root: h32_a,
    utxos_root: h32_b,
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
    start_time: 10,
    end_time: 20,
    block_slot: 0,
    expected_network_id: 0,
    min_fee_a: 0,
    min_fee_b: 0,
    total_fees: 0,
    prev_header_hash: h28_b,
    operator_vkey: h28_a,
    protocol_version: ledger_state.protocol_version_v1,
  }
}

fn traced_header(
  trace_root: ByteArray,
  event_to_step_root: ByteArray,
) -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    ..base_header(),
    transition_trace_root: trace_root,
    event_to_step_root,
    withdrawal_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }
}

fn prove(
  header: ledger_state.HeaderV1,
  fault: proof.TransitionFault,
) -> proof.TransitionFaultProof {
  let header_data: Data = header
  proof.TransitionFaultProof {
    challenged_header_hash: utils.serialise_and_hash_28(header_data),
    header,
    fault,
  }
}

fn asset_name_for(header: ledger_state.HeaderV1) -> ByteArray {
  let header_data: Data = header
  fraud_category_id
    |> bytearray.concat(utils.serialise_and_hash_28(header_data))
}

fn trace_membership(
  transition_step: ledger_state.TransitionStep,
) -> transition_trace.IndexedTraceProof {
  let key_bytes = cbor.serialise(transition_step.step_index)
  let value_bytes = cbor.serialise(transition_step)
  let phas_root = mpf.root(mpf.insert(mpf.empty, key_bytes, value_bytes, []))
  transition_trace.RootMembershipProof {
    domain: transition_trace.TransitionTraceRootDomain,
    root: transition_trace.commit_counted_root(
      transition_trace.TransitionTraceRootDomain,
      phas_root,
      1,
    ),
    phas_root,
    count: 1,
    key: transition_step.step_index,
    value: transition_step,
    proof: [],
  }
}

fn empty_non_membership(
  domain: transition_trace.RootDomain,
  key: key,
) -> transition_trace.RootNonMembershipProof<key> {
  transition_trace.RootNonMembershipProof {
    domain,
    root: env.empty_merkle_tree_root,
    phas_root: env.empty_merkle_tree_root,
    count: 0,
    key,
    proof: [],
  }
}

fn empty_root_count_proof(
  domain: transition_trace.RootDomain,
) -> transition_trace.RootCountProof {
  transition_trace.RootCountProof {
    domain,
    root: env.empty_merkle_tree_root,
    phas_root: env.empty_merkle_tree_root,
    count: 0,
  }
}

fn step(
  ix: Int,
  event_key: ledger_state.EventKey,
  phase: ledger_state.TransitionPhase,
  pre: ByteArray,
  post: ByteArray,
) -> ledger_state.TransitionStep {
  ledger_state.TransitionStep {
    schema_version: 1,
    step_index: ix,
    event_key,
    phase,
    pre_utxos_root: pre,
    post_utxos_root: post,
    pre_fees_collected: 0,
    post_fees_collected: 0,
  }
}

fn withdrawal_event_key(ix: Int) -> ledger_state.EventKey {
  ledger_state.WithdrawalEventKey { withdrawal_id: out_ref(ix) }
}

fn event_to_step_membership(
  event_key: ledger_state.EventKey,
  step_index: Int,
  phase: ledger_state.TransitionPhase,
) -> transition_trace.RootMembershipProof<
  ledger_state.EventKey,
  ledger_state.EventToStepValue,
> {
  let value = ledger_state.EventToStepValue { step_index, phase }
  let key_bytes = cbor.serialise(event_key)
  let value_bytes = cbor.serialise(value)
  let phas_root = mpf.root(mpf.insert(mpf.empty, key_bytes, value_bytes, []))
  transition_trace.RootMembershipProof {
    domain: transition_trace.EventToStepRootDomain,
    root: transition_trace.commit_counted_root(
      transition_trace.EventToStepRootDomain,
      phas_root,
      1,
    ),
    phas_root,
    count: 1,
    key: event_key,
    value,
    proof: [],
  }
}

fn withdrawal_source_membership(
  withdrawal_id: ledger_state.WithdrawalId,
  info: ledger_state.WithdrawalInfo,
) -> transition_trace.RootMembershipProof<
  ledger_state.WithdrawalId,
  ledger_state.WithdrawalInfo,
> {
  let key_bytes = cbor.serialise(withdrawal_id)
  let value_bytes = cbor.serialise(info)
  let phas_root = mpf.root(mpf.insert(mpf.empty, key_bytes, value_bytes, []))
  transition_trace.RootMembershipProof {
    domain: transition_trace.WithdrawalsRootDomain,
    root: transition_trace.commit_counted_root(
      transition_trace.WithdrawalsRootDomain,
      phas_root,
      1,
    ),
    phas_root,
    count: 1,
    key: withdrawal_id,
    value: info,
    proof: [],
  }
}

fn deposit_source_membership(
  deposit_id: ledger_state.DepositId,
  info: ledger_state.DepositInfo,
) -> transition_trace.RootMembershipProof<ledger_state.DepositId, ByteArray> {
  let key_bytes = cbor.serialise(deposit_id)
  let value_bytes = cbor.serialise(info)
  let phas_root = mpf.root(mpf.insert(mpf.empty, key_bytes, value_bytes, []))
  transition_trace.RootMembershipProof {
    domain: transition_trace.DepositsRootDomain,
    root: transition_trace.commit_counted_root(
      transition_trace.DepositsRootDomain,
      phas_root,
      1,
    ),
    phas_root,
    count: 1,
    key: deposit_id,
    value: value_bytes,
    proof: [],
  }
}

fn forced_source_membership(
  tx_order_id: ledger_state.TxOrderId,
  tx: ledger_state.ForcedInclusionTxV1,
) -> transition_trace.RootMembershipProof<
  ledger_state.TxOrderId,
  ledger_state.ForcedInclusionTxV1,
> {
  let key_bytes = cbor.serialise(tx_order_id)
  let value_bytes = cbor.serialise(tx)
  let phas_root = mpf.root(mpf.insert(mpf.empty, key_bytes, value_bytes, []))
  transition_trace.RootMembershipProof {
    domain: transition_trace.ForcedTransactionsV1RootDomain,
    root: transition_trace.commit_counted_root(
      transition_trace.ForcedTransactionsV1RootDomain,
      phas_root,
      1,
    ),
    phas_root,
    count: 1,
    key: tx_order_id,
    value: tx,
    proof: [],
  }
}

/// An L2 transaction source committed under the transactions root.
///
/// Under §4 the L2 transition authenticates the compact bytes against the
/// tx-id anchor through the §8.8 door, so there is nothing for a caller to
/// choose here: the source is `(tx_id, source)` and nothing else, and L2 source
/// membership is verified over raw key/value bytes.
fn raw_l2_source_membership(
  tx_id: ByteArray,
  compact_cbor: ByteArray,
) -> transition_trace.RootMembershipProof<ByteArray, ByteArray> {
  let witness_set_compact_cbor = native_l2_witness_set_compact_cbor()
  let field_preimage_lengths_cbor = native_l2_field_preimage_lengths_cbor()
  let source = ledger_state.L2TransactionSourceV1 {
    tx_id,
    source: ledger_state.NativeTxProofSourceV1 {
      compact_cbor,
      witness_set_compact_cbor,
      field_preimage_lengths_cbor,
    },
  }
  let source_cbor = cbor.serialise(source)
  let phas_root = mpf.root(mpf.insert(mpf.empty, tx_id, source_cbor, []))
  transition_trace.RootMembershipProof {
    domain: transition_trace.TransactionsV1RootDomain,
    root: transition_trace.commit_counted_root(
      transition_trace.TransactionsV1RootDomain,
      phas_root,
      1,
    ),
    phas_root,
    count: 1,
    key: tx_id,
    value: source_cbor,
    proof: [],
  }
}

fn ledger_outref_key(out_ref: OutputReference) -> ByteArray {
  native_components.encode_midgard_tx_input(
    native_types.MidgardTxInput {
      tx_id: out_ref.transaction_id,
      output_index: out_ref.output_index,
    },
  )
}

fn native_input(
  tx_id: ByteArray,
  output_index: Int,
) -> native_types.MidgardTxInput {
  native_types.MidgardTxInput { tx_id, output_index }
}

fn native_output() -> native_types.MidgardTxOutput {
  native_types.MidgardTxOutput {
    address: native_types.MidgardAddress {
      protected: False,
      network_id: 0,
      payment_credential: native_types.PubKeyCredential(h28_a),
      stake_credential: None,
    },
    value: native_types.MidgardValue { lovelace: 1_000_000, assets: [] },
    datum_cbor: None,
    script_ref: None,
  }
}

fn native_output_cbor() -> ByteArray {
  native_components.encode_midgard_tx_output(native_output())
}

/// The exact bytes one output occupies in `utxos_root`.
///
/// Section 5.3 fixes the MPT value as the output's `LedgerOutputCommitmentV1`
/// descriptor, "not ... the full output bytes". Every ledger fixture below is
/// produced through this function rather than pinned as a literal, so a
/// descriptor that stopped agreeing with what `apply_l2_outputs` derives shows
/// up as a failing root comparison instead of a stale wire format that quietly
/// still matches.
fn ledger_value(output_index: Int, output_cbor: ByteArray) -> ByteArray {
  expect Some(value) = ledger_output_descriptor_v1.ledger_value_v1(
    output_index,
    output_cbor,
  )
  value
}

fn native_output_ledger_value(output_index: Int) -> ByteArray {
  ledger_value(output_index, native_output_cbor())
}

fn sample_deposit_info(network_id: Int) -> ledger_state.DepositInfo {
  ledger_state.DepositInfo {
    l2_address: dummy_address(),
    l2_network_id: network_id,
    l2_datum: None,
  }
}

fn native_deposit_output(network_id: Int) -> native_types.MidgardTxOutput {
  native_types.MidgardTxOutput {
    address: native_types.MidgardAddress {
      protected: False,
      network_id,
      payment_credential: native_types.ScriptCredential(h28_a),
      stake_credential: None,
    },
    value: native_types.MidgardValue {
      lovelace: 2_000_000,
      assets: [Pair(h28_b |> bytearray.concat(#"aa"), 7)],
    },
    datum_cbor: None,
    script_ref: None,
  }
}

fn native_deposit_output_cbor(network_id: Int) -> ByteArray {
  native_components.encode_midgard_tx_output(native_deposit_output(network_id))
}

fn ledger_delete_witness(
  key: ByteArray,
  value: ByteArray,
) -> proof.LedgerDeleteWitness {
  proof.LedgerDeleteWitness { key, value, opening: #"", delete_proof: [] }
}

fn forced_tx(
  validity: rejection_reason_v1.OperatorVerdictV1,
  compact_cbor: ByteArray,
) -> ledger_state.ForcedInclusionTxV1 {
  ledger_state.ForcedInclusionTxV1 {
    tx_id: h32_a,
    submitted_source: ledger_state.ForcedTxProofSourceV1 {
      compact_cbor,
      witness_set_compact_cbor: #"",
      field_preimage_lengths_cbor: #"",
    },
    verdict: validity,
  }
}

fn verdict_plutus_failed() -> rejection_reason_v1.OperatorVerdictV1 {
  rejection_reason_v1.ForcedTxInvalid {
    reason: rejection_reason_v1.PlutusExecutionFailed {
      purpose_kind: 0,
      purpose_index: 0,
    },
  }
}

fn empty_native_transaction() -> native_types.MidgardTransaction {
  let empty_mint: Data = builtin.list_data([])
  native_types.MidgardTransaction {
    version: native_types.native_tx_version_v1,
    validity: native_types.TxIsValid,
    body: native_types.MidgardTransactionBody {
      inputs: [],
      reference_inputs: [],
      outputs: [],
      fee: 0,
      validity_interval_start: -1,
      validity_interval_end: -1,
      required_observers: [],
      required_signers: [],
      mint: empty_mint,
      script_integrity_hash: zero_hash,
      auxiliary_data_hash: zero_hash,
      network_id: 0,
    },
    witness_set: native_types.MidgardTransactionWitnessSet {
      addr_tx_wits: [],
      script_tx_wits: [],
      redeemer_tx_wits: [],
    },
  }
}

fn authenticated_forced_tx(
  verdict: rejection_reason_v1.OperatorVerdictV1,
) -> ledger_state.ForcedInclusionTxV1 {
  authenticated_forced_tx_of(empty_native_transaction(), verdict)
}

/// The authenticated empty forced transaction, carrying the given native
/// validity interval scalars (slots; `-1` is open).
fn authenticated_forced_tx_with_interval(
  verdict: rejection_reason_v1.OperatorVerdictV1,
  validity_interval_start: Int,
  validity_interval_end: Int,
) -> ledger_state.ForcedInclusionTxV1 {
  let empty = empty_native_transaction()
  authenticated_forced_tx_of(
    native_types.MidgardTransaction {
      ..empty,
      body: native_types.MidgardTransactionBody {
        ..empty.body,
        validity_interval_start,
        validity_interval_end,
      },
    },
    verdict,
  )
}

fn authenticated_forced_tx_of(
  tx: native_types.MidgardTransaction,
  verdict: rejection_reason_v1.OperatorVerdictV1,
) -> ledger_state.ForcedInclusionTxV1 {
  let compact = native_transaction.midgard_transaction_to_compact(tx)
  let proof_source = native_transaction.midgard_transaction_proof_source_v1(tx)
  let tx_id = native_compact.native_tx_id_for_version(
    native_types.native_tx_version_v1,
    native_compact.encode_native_tx_body_compact(compact.body),
  )
  ledger_state.ForcedInclusionTxV1 {
    tx_id,
    submitted_source: forced_fixture.from_native_source(
      ledger_state.NativeTxProofSourceV1 {
        compact_cbor: proof_source.compact_cbor,
        witness_set_compact_cbor: proof_source.witness_set_compact_cbor,
        field_preimage_lengths_cbor: proof_source.field_preimage_lengths_cbor,
      },
    ),
    verdict,
  }
}

fn authenticated_tx_order_payload() -> ledger_state.TxOrderPayloadV1 {
  tx_order_payload_of(
    authenticated_forced_tx(rejection_reason_v1.ForcedTxValid),
  )
}

fn authenticated_tx_order_payload_with_interval(
  validity_interval_start: Int,
  validity_interval_end: Int,
) -> ledger_state.TxOrderPayloadV1 {
  tx_order_payload_of(
    authenticated_forced_tx_with_interval(
      rejection_reason_v1.ForcedTxValid,
      validity_interval_start,
      validity_interval_end,
    ),
  )
}

fn tx_order_payload_of(
  leaf: ledger_state.ForcedInclusionTxV1,
) -> ledger_state.TxOrderPayloadV1 {
  ledger_state.TxOrderPayloadV1 {
    tx_id: leaf.tx_id,
    transaction_commitment: native_compact.forced_tx_proof_commitment_v1(
      leaf.submitted_source.compact_cbor,
      leaf.submitted_source.witness_set_compact_cbor,
      leaf.submitted_source.field_preimage_lengths_cbor,
    ),
    submitted_source: leaf.submitted_source,
  }
}

fn tx_order_reference_input(
  inclusion_time: Int,
  event_asset_name: ByteArray,
) -> Input {
  tx_order_reference_input_for(
    inclusion_time,
    event_asset_name,
    authenticated_tx_order_payload(),
  )
}

fn tx_order_reference_input_for(
  inclusion_time: Int,
  event_asset_name: ByteArray,
  payload: ledger_state.TxOrderPayloadV1,
) -> Input {
  let datum: tx_order.Datum = user_events.OptimisticDatum {
    event: ledger_state.TxOrderEventV1 { id: out_ref(0), tx: payload },
    inclusion_time,
    witness: h28_a,
    refund_address: dummy_address(),
    refund_datum: NoDatum,
  }
  let datum_data: Data = datum
  Input {
    output_reference: out_ref(99),
    output: Output {
      address: dummy_address(),
      value: assets.from_asset(h28_a, event_asset_name, 1),
      datum: InlineDatum(datum_data),
      reference_script: None,
    },
  }
}

fn omitted_forced_event_is_valid(inclusion_time: Int) -> Bool {
  let event_asset_name = #"01"

  let header = base_header()
  timing_fixture.valid(
    header,
    proof.OmittedDueL1Event {
      witness: proof.OmittedDueForcedTransaction {
        event_ref_input_index: 0,
        event_asset_name,
        validity_override: rejection_reason_v1.ForcedTxValid,
        source_non_membership: empty_non_membership(
          transition_trace.ForcedTransactionsV1RootDomain,
          out_ref(0),
        ),
      },
    },
    dummy_hub_datum(),
    timing_fixture.evidence(
      header,
      [tx_order_reference_input(inclusion_time, event_asset_name)],
    ),
  )
}

/// The block-committed compact transaction for an L2 transition vector.
///
/// Fields 0 and 2 commit to `field_commitment(preimage)` — §4's flat hash over
/// the raw enveloped bytes, which is what the door checks. Hashing the bytes
/// without decoding them lets the fixture commit **any** bytes, not only
/// preimages the decoder accepts. A miscounted §5.1 header is exactly the case
/// worth committing (see the §7.3 abort-never-clamp vector below).
fn native_l2_compact_cbor(
  spend_inputs_preimage: ByteArray,
  outputs_preimage: ByteArray,
) -> ByteArray {
  native_compact.encode_native_tx_compact_v1(
    native_types.NativeTxCompact {
      body: native_types.NativeTxBodyCompact {
        spend_inputs_hash: native_tx_field_access_v1.field_commitment(
          spend_inputs_preimage,
        ),
        reference_inputs_hash: h32_b,
        outputs_hash: native_tx_field_access_v1.field_commitment(
          outputs_preimage,
        ),
        fee: 0,
        validity_interval_start: -1,
        validity_interval_end: -1,
        required_observers_hash: h32_b,
        required_signers_hash: h32_b,
        mint_hash: h32_b,
        script_integrity_hash: h32_b,
        auxiliary_data_hash: h32_b,
        network_id: 0,
      },
      witness_set_hash: blake2b_256(native_l2_witness_set_compact_cbor()),
      validity_code: 0,
    },
  )
}

fn native_l2_witness_set_compact_cbor() -> ByteArray {
  native_compact.encode_native_tx_witness_set_compact(
    native_types.NativeTxWitnessSetCompact {
      addr_tx_wits_hash: h32_a,
      script_tx_wits_hash: h32_b,
      redeemer_tx_wits_hash: h32_c,
    },
  )
}

fn native_l2_field_preimage_lengths_cbor() -> ByteArray {
  native_compact.encode_native_tx_field_preimage_lengths_v1(
    native_types.NativeTxFieldPreimageLengthsV1 {
      spend_inputs: 0,
      reference_inputs: 0,
      outputs: 0,
      required_observers: 0,
      required_signers: 0,
      mint: 0,
      address_witnesses: 0,
      script_witnesses: 0,
      redeemers: 0,
    },
  )
}

fn native_l2_tx_id(compact_cbor: ByteArray) -> ByteArray {
  let compact = native_compact.decode_native_tx_compact_v1(compact_cbor)
  native_compact.native_tx_id_for_version(
    native_types.native_tx_version_v1,
    native_compact.encode_native_tx_body_compact(compact.body),
  )
}

fn valid_against_header(
  header: ledger_state.HeaderV1,
  fault: proof.TransitionFault,
) -> Bool {
  let p = prove(header, fault)
  let a = asset_name_for(header)
  or {
    proof.validate_control_fault_proof(p, a),
    proof.validate_source_fault_proof(p, a),
    proof.validate_withdrawal_fault_proof(p, a),
    proof.validate_forced_fault_proof(p, a),
    proof.validate_duplicate_fault_proof(p, a),
  }
}

test accepts_trace_boundary_fault() {
  let opened_step = step(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_c,
    h32_b,
  )
  let trace_proof = trace_membership(opened_step)
  let header = traced_header(trace_proof.root, env.empty_merkle_tree_root)

  valid_against_header(
    header,
    proof.TraceBoundaryFault { side: proof.TraceStart, trace_proof },
  )
}

test rejects_trace_boundary_when_header_binding_is_wrong() {
  let opened_step = step(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_c,
    h32_b,
  )
  let trace_proof = trace_membership(opened_step)
  let header = traced_header(trace_proof.root, env.empty_merkle_tree_root)
  let bad_header = ledger_state.HeaderV1 { ..header, protocol_version: 99 }

  !proof.validate_control_fault_proof(
    prove(
      bad_header,
      proof.TraceBoundaryFault { side: proof.TraceStart, trace_proof },
    ),
    asset_name_for(header),
  )
}

test rejects_trace_fault_for_wrong_fraud_category_prefix() {
  let opened_step = step(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_c,
    h32_b,
  )
  let trace_proof = trace_membership(opened_step)
  let header = traced_header(trace_proof.root, env.empty_merkle_tree_root)

  !proof.validate_control_fault_proof(
    prove(
      header,
      proof.TraceBoundaryFault { side: proof.TraceStart, trace_proof },
    ),
    #"00000003" |> bytearray.concat(utils.serialise_and_hash_28(header)),
  )
}

fn two_step_trace_pair(
  first: ledger_state.TransitionStep,
  second: ledger_state.TransitionStep,
) -> (
  ByteArray,
  transition_trace.IndexedTraceProof,
  transition_trace.IndexedTraceProof,
) {
  let first_key = cbor.serialise(first.step_index)
  let second_key = cbor.serialise(second.step_index)
  let first_bytes = cbor.serialise(first)
  let second_bytes = cbor.serialise(second)
  let first_key_hash = blake2b_256(first_key)
  let second_key_hash = blake2b_256(second_key)
  let first_val_hash = blake2b_256(first_bytes)
  let second_val_hash = blake2b_256(second_bytes)
  // For step indices 0 and 1, blake2b_256(cbor(0)) starts with 0x03 and
  // blake2b_256(cbor(1)) starts with 0xee (first nibble differs, skip == 0).
  let second_proof = [
    Leaf { skip: 0, key: first_key_hash, value: first_val_hash },
  ]
  let first_proof = [
    Leaf { skip: 0, key: second_key_hash, value: second_val_hash },
  ]
  let phas_root = mpf.empty
    |> mpf.insert(first_key, first_bytes, [])
    |> mpf.insert(second_key, second_bytes, second_proof)
    |> mpf.root
  let root = transition_trace.commit_counted_root(
    transition_trace.TransitionTraceRootDomain,
    phas_root,
    2,
  )
  (
    root,
    transition_trace.RootMembershipProof {
      domain: transition_trace.TransitionTraceRootDomain,
      root,
      phas_root,
      count: 2,
      key: first.step_index,
      value: first,
      proof: first_proof,
    },
    transition_trace.RootMembershipProof {
      domain: transition_trace.TransitionTraceRootDomain,
      root,
      phas_root,
      count: 2,
      key: second.step_index,
      value: second,
      proof: second_proof,
    },
  )
}

test accepts_trace_link_fault() {
  let first = step(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_a,
    h32_b,
  )
  let second = step(
    1,
    withdrawal_event_key(1),
    ledger_state.Withdrawal,
    h32_c,
    h32_b,
  )
  let (root, lower, upper) = two_step_trace_pair(first, second)
  let adjacent = transition_trace.AdjacentTraceProof { lower, upper }
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transition_trace_root: root,
    withdrawal_count: 2,
    total_event_count: 2,
    transition_step_count: 2,
  }

  valid_against_header(header, proof.TraceLinkFault { adjacent })
}

test accepts_trace_link_fee_discontinuity_fault() {
  let first = step_with_fees(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_a,
    h32_b,
    0,
    100,
  )
  let second = step_with_fees(
    1,
    withdrawal_event_key(1),
    ledger_state.Withdrawal,
    h32_b,
    h32_c,
    101,
    101,
  )
  let (root, lower, upper) = two_step_trace_pair(first, second)
  let adjacent = transition_trace.AdjacentTraceProof { lower, upper }
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transition_trace_root: root,
    withdrawal_count: 2,
    total_event_count: 2,
    transition_step_count: 2,
  }

  valid_against_header(header, proof.TraceLinkFault { adjacent })
}

test accepts_event_to_step_mismatch_fault() {
  let event_key = withdrawal_event_key(0)
  let opened_step = step(0, event_key, ledger_state.Withdrawal, h32_a, h32_b)
  let trace_proof = trace_membership(opened_step)
  let wrong_mapping = event_to_step_membership(
    event_key,
    7,
    ledger_state.Withdrawal,
  )
  let header = traced_header(trace_proof.root, wrong_mapping.root)

  valid_against_header(
    header,
    proof.EventToStepMismatch {
      trace_proof,
      event_to_step: transition_trace.EventToStepMembership {
        membership: wrong_mapping,
      },
    },
  )
}

test accepts_source_membership_mismatch_fault() {
  let event_key = withdrawal_event_key(0)
  let opened_step = step(0, event_key, ledger_state.Withdrawal, h32_a, h32_b)
  let trace_proof = trace_membership(opened_step)
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.Withdrawal,
  )
  let header = ledger_state.HeaderV1 {
    ..traced_header(trace_proof.root, event_to_step.root),
    withdrawal_count: 0,
  }

  valid_against_header(
    header,
    proof.SourceMembershipMismatch {
      witness: proof.MappedEventMissingFromSource {
        trace_proof,
        event_to_step,
        source_non_membership: proof.WithdrawalSourceNonMembership {
          non_membership: empty_non_membership(
            transition_trace.WithdrawalsRootDomain,
            out_ref(0),
          ),
        },
      },
    },
  )
}

test accepts_l2_mapped_event_missing_from_source_fault() {
  let tx_id = h32_c
  let event_key = ledger_state.L2TransactionEventKey { tx_id }
  let opened_step = step(0, event_key, ledger_state.L2Transaction, h32_a, h32_b)
  let trace_proof = trace_membership(opened_step)
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.L2Transaction,
  )
  let header = ledger_state.HeaderV1 {
    ..traced_header(trace_proof.root, event_to_step.root),
    l2_transaction_count: 0,
  }

  valid_against_header(
    header,
    proof.SourceMembershipMismatch {
      witness: proof.MappedEventMissingFromSource {
        trace_proof,
        event_to_step,
        source_non_membership: proof.L2TransactionSourceNonMembership {
          non_membership: empty_non_membership(
            transition_trace.TransactionsV1RootDomain,
            tx_id,
          ),
        },
      },
    },
  )
}

test accepts_l2_source_event_missing_trace_fault() {
  let tx_id = h32_c
  // native_l2_compact_cbor takes §5.1 field *preimages*, not raw 32-byte
  // hashes. It does not decode them — under §4 it hashes them flat — so
  // passing h32_a/h32_b would not abort here; it would commit two
  // well-formed-looking hashes over nonsense bytes and the failure would
  // surface much later, inside the door, as a fault that fails for the wrong
  // reason. Every caller of this helper passes encode_{input,output}_preimage
  // output, and the two negative vectors that deliberately do otherwise say so.
  let spend_inputs_preimage = native_preimages.encode_input_preimage(
    [native_input(h32_a, 0)],
  )
  let outputs_preimage = native_preimages.encode_output_preimage(
    [native_output()],
  )
  let source_membership = raw_l2_source_membership(
    tx_id,
    native_l2_compact_cbor(spend_inputs_preimage, outputs_preimage),
  )
  let event_to_step_non_membership = empty_non_membership(
    transition_trace.EventToStepRootDomain,
    ledger_state.L2TransactionEventKey { tx_id },
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transactions_root: source_membership.root,
    l2_transaction_count: 1,
  }

  valid_against_header(
    header,
    proof.SourceMembershipMismatch {
      witness: proof.SourceEventMissingTrace {
        source_membership: proof.L2KeyOpening {
          tx_id: source_membership.key,
          value_hash: blake2b_256(source_membership.value),
          phas_root: source_membership.phas_root,
          proof: source_membership.proof,
        },
        event_to_step_non_membership,
      },
    },
  )
}

fn invalid_withdrawal_info() -> ledger_state.WithdrawalInfo {
  ledger_state.WithdrawalInfo {
    body: ledger_state.WithdrawalBody {
      l2_outref: out_ref(9),
      l2_owner: h28_a,
      l2_value: [],
      l1_address: dummy_address(),
      l1_datum: NoDatum,
    },
    signature: Pair(h32_a, h64_a),
    validity: ledger_state.IncorrectWithdrawalSignature,
  }
}

fn valid_withdrawal_info() -> ledger_state.WithdrawalInfo {
  ledger_state.WithdrawalInfo {
    ..invalid_withdrawal_info(),
    validity: ledger_state.WithdrawalIsValid,
  }
}

fn withdrawal_reference_input(inclusion_time: Int) -> Input {
  history.order_reference(
    h28_a,
    user_events.out_ref_to_nonce(out_ref(0)),
    order_facts.WithdrawalPayload {
      event: ledger_state.WithdrawalEvent {
        id: out_ref(0),
        info: valid_withdrawal_info(),
      },
      refund_address: dummy_address(),
      refund_datum: NoDatum,
    },
    inclusion_time,
  )
}

fn omitted_withdrawal_event_is_valid(
  header: ledger_state.HeaderV1,
  inclusion_time: Int,
  source_non_membership: transition_trace.RootNonMembershipProof<
    ledger_state.WithdrawalId,
  >,
) -> Bool {
  timing_fixture.valid(
    header,
    proof.OmittedDueL1Event {
      witness: proof.OmittedDueWithdrawal { source_non_membership },
    },
    dummy_hub_datum(),
    timing_fixture.evidence(
      header,
      [withdrawal_reference_input(inclusion_time)],
    ),
  )
}

fn out_of_window_withdrawal_is_valid(
  inclusion_time: Int,
  mutate_body: Bool,
  committed_validity: ledger_state.WithdrawalValidity,
) -> Bool {
  let committed_info = ledger_state.WithdrawalInfo {
    ..valid_withdrawal_info(),
    validity: committed_validity,
    body: if mutate_body {
      ledger_state.WithdrawalBody {
        ..valid_withdrawal_info().body,
        l2_outref: out_ref(999),
      }
    } else {
      valid_withdrawal_info().body
    },
  }
  let source_membership = withdrawal_source_membership(
    out_ref(0),
    committed_info,
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    withdrawals_root: source_membership.root,
    withdrawal_count: 1,
  }
  timing_fixture.valid(
    header,
    proof.OutOfWindowSourceEvent {
      witness: proof.OutOfWindowWithdrawal { source_membership },
    },
    dummy_hub_datum(),
    timing_fixture.evidence(
      header,
      [withdrawal_reference_input(inclusion_time)],
    ),
  )
}

test accepts_valid_withdrawal_delete_transition_fault() {
  let event_key = withdrawal_event_key(0)
  let spent_key = ledger_outref_key(out_ref(9))
  let spent_value = native_output_ledger_value(out_ref(9).output_index)
  let pre_root = mpf.root(mpf.insert(mpf.empty, spent_key, spent_value, []))
  let expected_post_root = proof.delete_root(
    pre_root,
    spent_key,
    spent_value,
    [],
    #"",
  )
  let opened_step = step(0, event_key, ledger_state.Withdrawal, pre_root, h32_b)
  let trace_proof = trace_membership(opened_step)
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.Withdrawal,
  )
  let withdrawal_membership = withdrawal_source_membership(
    out_ref(0),
    valid_withdrawal_info(),
  )
  let header = ledger_state.HeaderV1 {
    ..traced_header(trace_proof.root, event_to_step.root),
    withdrawals_root: withdrawal_membership.root,
  }

  expect expected_post_root != opened_step.post_utxos_root
  valid_against_header(
    header,
    proof.InvalidOneStepTransition {
      witness: proof.ValidWithdrawalTransition {
        trace_proof,
        event_to_step,
        source_membership: withdrawal_membership,
        spent_utxo: ledger_delete_witness(spent_key, spent_value),
      },
    },
  )
}

// ## Withdrawing the last ledger entry
//
// An honest node commits an empty ledger as `env.empty_merkle_tree_root`, not
// as the MPF library's `null_hash`. The step that withdraws the only entry is
// honest exactly when its post root is that sentinel.

fn last_entry_withdrawal_fault_is_valid(post_root: ByteArray) -> Bool {
  withdrawal_delete_fault_from_is_valid(
    mpf.root(
      mpf.insert(
        mpf.empty,
        ledger_outref_key(out_ref(9)),
        native_output_ledger_value(9),
        [],
      ),
    ),
    post_root,
    [],
    #"",
  )
}

test rejects_a_last_entry_withdrawal_that_commits_the_empty_ledger() {
  !last_entry_withdrawal_fault_is_valid(env.empty_merkle_tree_root)
}

test accepts_a_last_entry_withdrawal_that_commits_the_library_empty_root() {
  last_entry_withdrawal_fault_is_valid(null_hash)
}

// The L2 replay route folds each spent input through `apply_delete_witness`
// and, for a transaction with no outputs, convicts exactly when the folded root
// differs from the step's post root. Spending the ledger's only entry folds to
// the committed sentinel, so the route convicts a block that names the drained
// ledger `null_hash` and not the honest block.
test l2_replay_names_a_drained_ledger_by_the_committed_sentinel() {
  let key = ledger_outref_key(out_ref(9))
  let value = native_output_ledger_value(9)
  let drained = proof.apply_delete_witness(
    mpf.root(mpf.insert(mpf.empty, key, value, [])),
    ledger_delete_witness(key, value),
  )
  let convicts = fn(post_root) { drained != post_root }
  and {
    !convicts(env.empty_merkle_tree_root),
    convicts(null_hash),
  }
}

// ## A challenger cannot steer the terminal neighbour of a one-step mutation
//
// The challenger supplies the delete and insert proofs of a one-step
// transition fault. The including root authenticates the terminal neighbour
// only up to the reading the excluding root makes of it, so a proof that
// re-reads that neighbour would give a root the honest trie never has, and
// convict an honest operator whose trace step holds the true root.

// path(out_ref 9 key) = 5 a 1 3 ..., path(#"000a") = 5 e 3 c ...: the spent
// output's only neighbour sits behind a skip of one.
const withdrawal_neighbour_key = #"000a"

const neighbour_value = #"0b"

fn withdrawal_neighbour_step() -> mpf.ProofStep {
  Leaf {
    skip: 1,
    key: blake2b_256(withdrawal_neighbour_key),
    value: blake2b_256(neighbour_value),
  }
}

fn withdrawal_neighbour_only_root() -> ByteArray {
  mpf.root(mpf.insert(mpf.empty, withdrawal_neighbour_key, neighbour_value, []))
}

fn withdrawal_pre_root() -> ByteArray {
  mpf.root(
    mpf.insert(
      mpf.from_root(withdrawal_neighbour_only_root()),
      ledger_outref_key(out_ref(9)),
      native_output_ledger_value(9),
      [withdrawal_neighbour_step()],
    ),
  )
}

fn withdrawal_delete_witness(
  delete_proof: mpf.Proof,
  opening: ByteArray,
) -> proof.LedgerDeleteWitness {
  proof.LedgerDeleteWitness {
    key: ledger_outref_key(out_ref(9)),
    value: native_output_ledger_value(9),
    opening,
    delete_proof,
  }
}

fn withdrawal_delete_fault_is_valid(
  post_root: ByteArray,
  delete_proof: mpf.Proof,
  opening: ByteArray,
) -> Bool {
  withdrawal_delete_fault_from_is_valid(
    withdrawal_pre_root(),
    post_root,
    delete_proof,
    opening,
  )
}

fn withdrawal_delete_fault_from_is_valid(
  pre_root: ByteArray,
  post_root: ByteArray,
  delete_proof: mpf.Proof,
  opening: ByteArray,
) -> Bool {
  let event_key = withdrawal_event_key(0)
  let opened_step = step(
    0,
    event_key,
    ledger_state.Withdrawal,
    pre_root,
    post_root,
  )
  let trace_proof = trace_membership(opened_step)
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.Withdrawal,
  )
  let withdrawal_membership = withdrawal_source_membership(
    out_ref(0),
    valid_withdrawal_info(),
  )
  let header = ledger_state.HeaderV1 {
    ..traced_header(trace_proof.root, event_to_step.root),
    withdrawals_root: withdrawal_membership.root,
  }
  valid_against_header(
    header,
    proof.InvalidOneStepTransition {
      witness: proof.ValidWithdrawalTransition {
        trace_proof,
        event_to_step,
        source_membership: withdrawal_membership,
        spent_utxo: withdrawal_delete_witness(delete_proof, opening),
      },
    },
  )
}

test honest_withdrawal_delete_proof_resolves_to_the_honest_post_root() {
  let honest = [withdrawal_neighbour_step()]
  and {
    proof.apply_delete_witness(
      withdrawal_pre_root(),
      withdrawal_delete_witness(honest, #""),
    ) == withdrawal_neighbour_only_root(),
    !withdrawal_delete_fault_is_valid(
      withdrawal_neighbour_only_root(),
      honest,
      #"",
    ),
    withdrawal_delete_fault_is_valid(h32_b, honest, #""),
  }
}

test rejects_a_tampered_terminal_leaf_key_against_an_honest_withdrawal_step() fail {
  let neighbour_path = blake2b_256(withdrawal_neighbour_key)
  let tampered = [
    Leaf {
      skip: 1,
      key: bytearray.concat(#"7e", bytearray.drop(neighbour_path, 1)),
      value: blake2b_256(neighbour_value),
    },
  ]
  withdrawal_delete_fault_is_valid(
    withdrawal_neighbour_only_root(),
    tampered,
    #"",
  )
}

test rejects_a_terminal_fork_masquerade_against_an_honest_withdrawal_step() fail {
  let neighbour_path = blake2b_256(withdrawal_neighbour_key)
  let masquerade = [
    mpf.Fork {
      skip: 1,
      neighbor: mpf.Neighbor {
        nibble: nibble(neighbour_path, 1),
        prefix: suffix(neighbour_path, 2),
        root: blake2b_256(neighbour_value),
      },
    },
  ]
  withdrawal_delete_fault_is_valid(
    withdrawal_neighbour_only_root(),
    masquerade,
    #"",
  )
}

// The spent output's only neighbour re-read as a terminal Branch: the lone
// n4 group of the spent output's slot (10) holds the neighbour's slot (14).
// The step proves the spent output is in the pre-root, and the root it
// leaves behind is a branch with one child, which the honest trie never
// holds.
fn withdrawal_branch_masquerade() -> mpf.ProofStep {
  let spent_path = blake2b_256(ledger_outref_key(out_ref(9)))
  let neighbour_path = blake2b_256(withdrawal_neighbour_key)
  let children = opening_fixture.children(
    [
      Pair(
        nibble(neighbour_path, 1),
        combine(suffix(neighbour_path, 2), blake2b_256(neighbour_value)),
      ),
    ],
  )
  mpf.Branch {
    skip: 1,
    neighbors: opening_fixture.neighbors(children, nibble(spent_path, 1)),
  }
}

test withdrawal_branch_masquerade_proves_the_spent_output() {
  let spent_path = blake2b_256(ledger_outref_key(out_ref(9)))
  let neighbour_path = blake2b_256(withdrawal_neighbour_key)
  and {
    nibble(spent_path, 1) == 10,
    nibble(neighbour_path, 1) == 14,
    mpf.has(
      mpf.from_root(withdrawal_pre_root()),
      ledger_outref_key(out_ref(9)),
      native_output_ledger_value(9),
      [withdrawal_branch_masquerade()],
    ),
  }
}

test rejects_a_terminal_branch_masquerade_against_an_honest_withdrawal_step() fail {
  withdrawal_delete_fault_is_valid(
    withdrawal_neighbour_only_root(),
    [withdrawal_branch_masquerade()],
    #"",
  )
}

// The same step with an opening that splits the neighbour's pair (14, 15)
// into the neighbour and an empty slot.
test rejects_a_terminal_branch_masquerade_with_an_opening_against_an_honest_withdrawal_step() fail {
  let neighbour_path = blake2b_256(withdrawal_neighbour_key)
  let opening = #"01"
    |> bytearray.concat(
        combine(suffix(neighbour_path, 2), blake2b_256(neighbour_value)),
      )
    |> bytearray.concat(null_hash)
  withdrawal_delete_fault_is_valid(
    withdrawal_neighbour_only_root(),
    [withdrawal_branch_masquerade()],
    opening,
  )
}

// A pre-root whose root branch holds the spent output (slot 5) and two other
// outputs (slots 8 and 9) that share its lone n8 group. The honest delete
// keeps a two-child branch and sends the group's opening.
test honest_withdrawal_delete_opens_a_lone_neighbour_group() {
  let spent_key = ledger_outref_key(out_ref(9))
  let spent_value = native_output_ledger_value(9)
  let slot_leaf = fn(slot) {
    let key = opening_fixture.slot_key(slot)
    Pair(slot, combine(suffix(blake2b_256(key), 1), blake2b_256(key)))
  }
  let children = opening_fixture.children(
    [
      Pair(
        5,
        combine(suffix(blake2b_256(spent_key), 1), blake2b_256(spent_value)),
      ),
      slot_leaf(8),
      slot_leaf(9),
    ],
  )
  let pre_root = combine(#"", opening_fixture.merkle(children))
  let post_root = combine(
    #"",
    opening_fixture.merkle(
      opening_fixture.children([slot_leaf(8), slot_leaf(9)]),
    ),
  )
  let steps = [
    mpf.Branch { skip: 0, neighbors: opening_fixture.neighbors(children, 5) },
  ]
  let opening = opening_fixture.opening(children, 5)
  and {
    nibble(blake2b_256(spent_key), 0) == 5,
    bytearray.length(opening) == 66,
    mpf.root(mpf.delete(mpf.from_root(pre_root), spent_key, spent_value, steps)) == post_root,
    proof.apply_delete_witness(
      pre_root,
      proof.LedgerDeleteWitness {
        key: spent_key,
        value: spent_value,
        opening,
        delete_proof: steps,
      },
    ) == post_root,
    !withdrawal_delete_fault_from_is_valid(pre_root, post_root, steps, opening),
    withdrawal_delete_fault_from_is_valid(pre_root, h32_b, steps, opening),
  }
}

// Without the opening the same honest delete is refused, so the prover must
// send it.
test honest_withdrawal_delete_of_a_lone_group_needs_the_opening() fail {
  let spent_key = ledger_outref_key(out_ref(9))
  let spent_value = native_output_ledger_value(9)
  let slot_leaf = fn(slot) {
    let key = opening_fixture.slot_key(slot)
    Pair(slot, combine(suffix(blake2b_256(key), 1), blake2b_256(key)))
  }
  let children = opening_fixture.children(
    [
      Pair(
        5,
        combine(suffix(blake2b_256(spent_key), 1), blake2b_256(spent_value)),
      ),
      slot_leaf(8),
      slot_leaf(9),
    ],
  )
  let pre_root = combine(#"", opening_fixture.merkle(children))
  proof.apply_delete_witness(
    pre_root,
    proof.LedgerDeleteWitness {
      key: spent_key,
      value: spent_value,
      opening: #"",
      delete_proof: [
        mpf.Branch {
          skip: 0,
          neighbors: opening_fixture.neighbors(children, 5),
        },
      ],
    },
  ) != pre_root
}

test accepts_invalid_withdrawal_no_op_transition_fault() {
  let event_key = withdrawal_event_key(0)
  let opened_step = step(0, event_key, ledger_state.Withdrawal, h32_a, h32_b)
  let trace_proof = trace_membership(opened_step)
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.Withdrawal,
  )
  let withdrawal_membership = withdrawal_source_membership(
    out_ref(0),
    invalid_withdrawal_info(),
  )
  let header = ledger_state.HeaderV1 {
    ..traced_header(trace_proof.root, event_to_step.root),
    withdrawals_root: withdrawal_membership.root,
  }

  valid_against_header(
    header,
    proof.InvalidOneStepTransition {
      witness: proof.InvalidWithdrawalNoOpTransition {
        trace_proof,
        event_to_step,
        source_membership: withdrawal_membership,
      },
    },
  )
}

test rejects_invalid_withdrawal_no_op_when_trace_does_not_mutate_root() {
  let event_key = withdrawal_event_key(0)
  let opened_step = step(0, event_key, ledger_state.Withdrawal, h32_a, h32_a)
  let trace_proof = trace_membership(opened_step)
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.Withdrawal,
  )
  let withdrawal_membership = withdrawal_source_membership(
    out_ref(0),
    invalid_withdrawal_info(),
  )
  let header = ledger_state.HeaderV1 {
    ..traced_header(trace_proof.root, event_to_step.root),
    withdrawals_root: withdrawal_membership.root,
  }

  !valid_against_header(
    header,
    proof.InvalidOneStepTransition {
      witness: proof.InvalidWithdrawalNoOpTransition {
        trace_proof,
        event_to_step,
        source_membership: withdrawal_membership,
      },
    },
  )
}

test accepts_invalid_forced_transaction_no_op_transition_fault() {
  let event_key = ledger_state.ForcedTransactionEventKey {
    tx_order_id: out_ref(0),
  }
  let opened_step = step(
    0,
    event_key,
    ledger_state.ForcedTransaction,
    h32_a,
    h32_b,
  )
  let trace_proof = trace_membership(opened_step)
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.ForcedTransaction,
  )
  let source_membership = forced_source_membership(
    out_ref(0),
    forced_tx(verdict_plutus_failed(), #""),
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root: source_membership.root,
    transition_trace_root: trace_proof.root,
    event_to_step_root: event_to_step.root,
    forced_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }

  valid_against_header(
    header,
    proof.InvalidOneStepTransition {
      witness: proof.InvalidForcedTransactionNoOpTransition {
        trace_proof,
        event_to_step,
        source_membership,
      },
    },
  )
}

test accepts_forced_transaction_classified_as_normal_fault() {
  let event_key = ledger_state.ForcedTransactionEventKey {
    tx_order_id: out_ref(0),
  }
  let opened_step = step(0, event_key, ledger_state.L2Transaction, h32_a, h32_b)
  let trace_proof = trace_membership(opened_step)
  let source_membership = forced_source_membership(
    out_ref(0),
    forced_tx(rejection_reason_v1.ForcedTxValid, #""),
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root: source_membership.root,
    transition_trace_root: trace_proof.root,
    forced_transaction_count: 1,
    l2_transaction_count: 0,
    total_event_count: 1,
    transition_step_count: 1,
  }

  valid_against_header(
    header,
    proof.SourceMembershipMismatch {
      witness: proof.SourcePhaseMismatch {
        trace_proof,
        source_membership: proof.ForcedKeyOpening {
          tx_order_id: source_membership.key,
          value_hash: blake2b_256(cbor.serialise(source_membership.value)),
          phas_root: source_membership.phas_root,
          proof: source_membership.proof,
        },
      },
    },
  )
}

test accepts_normal_transaction_classified_as_forced_fault() {
  let event_key = ledger_state.L2TransactionEventKey { tx_id: h32_a }
  let opened_step = step(
    0,
    event_key,
    ledger_state.ForcedTransaction,
    h32_a,
    h32_b,
  )
  let trace_proof = trace_membership(opened_step)
  let source_membership = raw_l2_source_membership(h32_a, #"d87980")
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transactions_root: source_membership.root,
    transition_trace_root: trace_proof.root,
    l2_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }

  valid_against_header(
    header,
    proof.SourceMembershipMismatch {
      witness: proof.SourcePhaseMismatch {
        trace_proof,
        source_membership: proof.L2KeyOpening {
          tx_id: source_membership.key,
          value_hash: blake2b_256(source_membership.value),
          phas_root: source_membership.phas_root,
          proof: source_membership.proof,
        },
      },
    },
  )
}

test rejects_unknown_transition_step_schema_version() {
  let event_key = ledger_state.ForcedTransactionEventKey {
    tx_order_id: out_ref(0),
  }
  let opened_step = ledger_state.TransitionStep {
    ..step(0, event_key, ledger_state.ForcedTransaction, h32_a, h32_b),
    schema_version: 23,
  }
  let trace_proof = trace_membership(opened_step)
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.ForcedTransaction,
  )
  let source_membership = forced_source_membership(
    out_ref(0),
    forced_tx(verdict_plutus_failed(), #""),
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root: source_membership.root,
    transition_trace_root: trace_proof.root,
    event_to_step_root: event_to_step.root,
    forced_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }

  !valid_against_header(
    header,
    proof.InvalidOneStepTransition {
      witness: proof.InvalidForcedTransactionNoOpTransition {
        trace_proof,
        event_to_step,
        source_membership,
      },
    },
  )
}

// path(out_ref 0 key) = 6 f b 0 ..., path(#"0008") = 6 8 e 6 ... and
// path(#"0001") = 0 1 c f ...: the projected deposit lands beside #"0008" at
// the odd cursor 1, under a root that branches at nibble 0.
const deposit_near_key = #"0008"

const deposit_far_key = #"0001"

const far_value = #"0c"

fn deposit_far_step() -> mpf.ProofStep {
  Leaf {
    skip: 0,
    key: blake2b_256(deposit_far_key),
    value: blake2b_256(far_value),
  }
}

fn deposit_honest_insert_proof() -> mpf.Proof {
  [
    deposit_far_step(),
    Leaf {
      skip: 0,
      key: blake2b_256(deposit_near_key),
      value: blake2b_256(neighbour_value),
    },
  ]
}

fn deposit_pre_root() -> ByteArray {
  mpf.root(
    mpf.insert(
      mpf.insert(mpf.empty, deposit_far_key, far_value, []),
      deposit_near_key,
      neighbour_value,
      [deposit_far_step()],
    ),
  )
}

fn deposit_projected_value() -> ByteArray {
  ledger_value(out_ref(0).output_index, native_deposit_output_cbor(0))
}

fn deposit_honest_post_root() -> ByteArray {
  mpf.root(
    mpf.insert(
      mpf.from_root(deposit_pre_root()),
      ledger_outref_key(out_ref(0)),
      deposit_projected_value(),
      deposit_honest_insert_proof(),
    ),
  )
}

fn deposit_insert_witness(insert_proof: mpf.Proof) -> proof.LedgerInsertWitness {
  proof.LedgerInsertWitness {
    key: ledger_outref_key(out_ref(0)),
    value: deposit_projected_value(),
    insert_proof,
  }
}

test honest_deposit_insert_proof_resolves_to_the_honest_post_root() {
  proof.apply_insert_witness(
    deposit_pre_root(),
    deposit_insert_witness(deposit_honest_insert_proof()),
  ) == deposit_honest_post_root()
}

test rejects_an_inflated_terminal_leaf_skip_against_an_honest_deposit_step() fail {
  let inflated = [
    deposit_far_step(),
    Leaf {
      skip: 1,
      key: blake2b_256(deposit_near_key),
      value: blake2b_256(neighbour_value),
    },
  ]
  proof.apply_insert_witness(
    deposit_pre_root(),
    deposit_insert_witness(inflated),
  ) == deposit_honest_post_root()
}

// The near leaf at odd cursor 1 re-read as a branch at nibble 0 whose prefix
// is its suffix without its marker. Leaf and branch node preimages are
// disjoint, so its collapse is not the true leaf and the predecessor check
// against the true pre-root refuses it.
test rejects_a_terminal_fork_masquerade_against_an_honest_deposit_step() fail {
  let near_path = blake2b_256(deposit_near_key)
  let masquerade = [
    deposit_far_step(),
    mpf.Fork {
      skip: 0,
      neighbor: mpf.Neighbor {
        nibble: 0,
        prefix: bytearray.drop(suffix(near_path, 1), 1),
        root: blake2b_256(neighbour_value),
      },
    },
  ]
  proof.apply_insert_witness(
    deposit_pre_root(),
    deposit_insert_witness(masquerade),
  ) == deposit_honest_post_root()
}

fn common_nibbles(left: ByteArray, right: ByteArray, cursor: Int) -> Int {
  if nibble(left, cursor) == nibble(right, cursor) {
    common_nibbles(left, right, cursor + 1)
  } else {
    cursor
  }
}

// The accepted-transaction final replays an L2 transaction one ledger witness
// per step (accepted-transaction-yields: phase 1 deletes, phase 4 inserts), so
// its witness soundness is exercised here on the two library entry points those
// steps call, and end to end by the transition-trace final emulator suites.
//
// An L2 transaction spends one output of a two-output ledger. The other
// output sits in the root slot the produced output lands in, so the honest
// spend ends in a Leaf step and the produced output then forks off that
// neighbour. Reading the neighbour as the lone group of a terminal Branch
// still proves the spend, but leaves a one-child root branch; the produced
// output's insert keeps that branch, so the replayed post-root differs from
// the honest one. `steered` picks the Branch reading for the spend and the
// matching insert witness.
fn l2_spend_branch_replay(
  steered: Bool,
) -> (
  ByteArray,
  ByteArray,
  proof.LedgerDeleteWitness,
  proof.LedgerInsertWitness,
) {
  let spent_input = native_input(h32_a, 0)
  let spent_key = native_components.encode_midgard_tx_input(spent_input)
  let spent_value = native_output_ledger_value(spent_input.output_index)
  let produced_output = native_output()
  let produced_value = ledger_value(
    0,
    native_components.encode_midgard_tx_output(produced_output),
  )
  let spend_inputs_preimage = native_preimages.encode_input_preimage(
    [spent_input],
  )
  let outputs_preimage = native_preimages.encode_output_preimage(
    [produced_output],
  )
  let compact_cbor = native_l2_compact_cbor(
    spend_inputs_preimage,
    outputs_preimage,
  )
  let tx_id = native_l2_tx_id(compact_cbor)
  let produced_key = native_components.encode_midgard_tx_input(
    native_input(tx_id, 0),
  )
  let spent_path = blake2b_256(spent_key)
  let produced_path = blake2b_256(produced_key)
  let slot = nibble(produced_path, 0)
  expect nibble(spent_path, 0) != slot
  let neighbour_key = opening_fixture.slot_key(slot)
  let neighbour_path = blake2b_256(neighbour_key)
  let neighbour_value_hash = blake2b_256(neighbour_key)
  let neighbour_child = combine(suffix(neighbour_path, 1), neighbour_value_hash)
  let pre_root = combine(
    #"",
    opening_fixture.merkle(
      opening_fixture.children(
        [
          Pair(
            nibble(spent_path, 0),
            combine(suffix(spent_path, 1), blake2b_256(spent_value)),
          ),
          Pair(slot, neighbour_child),
        ],
      ),
    ),
  )
  let shared = common_nibbles(neighbour_path, produced_path, 0)
  let neighbour_leaf = fn(skip) {
    Leaf { skip, key: neighbour_path, value: neighbour_value_hash }
  }
  let honest_post_root = mpf.root(
    mpf.insert(
      mpf.insert(mpf.empty, neighbour_key, neighbour_key, []),
      produced_key,
      produced_value,
      [neighbour_leaf(shared)],
    ),
  )
  let lone_neighbour = opening_fixture.children([Pair(slot, neighbour_child)])
  let (delete_proof, insert_proof) = if steered {
    (
      [
        mpf.Branch {
          skip: 0,
          neighbors: opening_fixture.neighbors(
            lone_neighbour,
            nibble(spent_path, 0),
          ),
        },
      ],
      [
        mpf.Branch {
          skip: 0,
          neighbors: opening_fixture.neighbors(lone_neighbour, slot),
        },
        neighbour_leaf(shared - 1),
      ],
    )
  } else {
    ([neighbour_leaf(0)], [neighbour_leaf(shared)])
  }
  (
    pre_root,
    honest_post_root,
    proof.LedgerDeleteWitness {
      key: spent_key,
      value: spent_value,
      opening: #"",
      delete_proof,
    },
    proof.LedgerInsertWitness {
      key: produced_key,
      value: produced_value,
      insert_proof,
    },
  )
}

fn replayed(steered: Bool) -> ByteArray {
  let (pre_root, _, spent, produced) = l2_spend_branch_replay(steered)
  proof.apply_insert_witness(
    proof.apply_delete_witness(pre_root, spent),
    produced,
  )
}

test honest_l2_spend_of_a_one_neighbour_ledger_replays_to_the_honest_post_root() {
  let (_, honest_post_root, _, _) = l2_spend_branch_replay(False)
  replayed(False) == honest_post_root
}

test l2_spend_branch_masquerade_proves_the_spent_output() {
  let (pre_root, _, spent, _) = l2_spend_branch_replay(True)
  mpf.has(mpf.from_root(pre_root), spent.key, spent.value, spent.delete_proof)
}

test rejects_a_terminal_branch_masquerade_against_an_honest_l2_spend() fail {
  let (_, honest_post_root, _, _) = l2_spend_branch_replay(False)
  replayed(True) != honest_post_root
}

test accepts_duplicate_trace_event_fault() {
  let event_key = withdrawal_event_key(0)
  let left_step = step(0, event_key, ledger_state.Withdrawal, h32_a, h32_b)
  let right_step = step(1, event_key, ledger_state.Withdrawal, h32_b, h32_c)
  let (root, left_trace, right_trace) = two_step_trace_pair(
    left_step,
    right_step,
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transition_trace_root: root,
    withdrawal_count: 2,
    total_event_count: 2,
    transition_step_count: 2,
  }

  valid_against_header(
    header,
    proof.DuplicateTraceEvent { left_trace, right_trace },
  )
}

test accepts_count_fault() {
  let proof_root = empty_root_count_proof(
    transition_trace.TransitionTraceRootDomain,
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transition_step_count: 1,
  }

  valid_against_header(
    header,
    proof.CountFault {
      witness: proof.TransitionTraceRootCountMismatch { proof: proof_root },
    },
  )
}

test rejects_count_fault_when_transition_step_count_matches_committed_root() {
  let header = base_header()
  !valid_against_header(
    header,
    proof.CountFault {
      witness: proof.TransitionTraceRootCountMismatch {
        proof: empty_root_count_proof(
          transition_trace.TransitionTraceRootDomain,
        ),
      },
    },
  )
}

test accepts_header_total_count_mismatch() {
  let header = ledger_state.HeaderV1 { ..base_header(), total_event_count: 1 }
  valid_against_header(
    header,
    proof.CountFault { witness: proof.HeaderTotalCountMismatch },
  )
}

test rejects_header_total_count_mismatch_when_counts_match() {
  let header = base_header()
  !valid_against_header(
    header,
    proof.CountFault { witness: proof.HeaderTotalCountMismatch },
  )
}

test accepts_header_transition_step_count_mismatch() {
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transition_step_count: 1,
  }
  valid_against_header(
    header,
    proof.CountFault { witness: proof.HeaderTransitionStepCountMismatch },
  )
}

test rejects_header_transition_step_count_mismatch_when_counts_match() {
  let header = base_header()
  !valid_against_header(
    header,
    proof.CountFault { witness: proof.HeaderTransitionStepCountMismatch },
  )
}

test accepts_withdrawals_source_root_count_mismatch() {
  let header = ledger_state.HeaderV1 { ..base_header(), withdrawal_count: 1 }
  valid_against_header(
    header,
    proof.CountFault {
      witness: proof.SourceRootCountMismatch {
        proof: empty_root_count_proof(transition_trace.WithdrawalsRootDomain),
      },
    },
  )
}

test rejects_withdrawals_source_root_count_mismatch_when_count_matches() {
  let header = base_header()
  !valid_against_header(
    header,
    proof.CountFault {
      witness: proof.SourceRootCountMismatch {
        proof: empty_root_count_proof(transition_trace.WithdrawalsRootDomain),
      },
    },
  )
}

test accepts_event_to_step_root_count_mismatch() {
  let header = ledger_state.HeaderV1 { ..base_header(), total_event_count: 1 }
  valid_against_header(
    header,
    proof.CountFault {
      witness: proof.EventToStepRootCountMismatch {
        proof: empty_root_count_proof(transition_trace.EventToStepRootDomain),
      },
    },
  )
}

test rejects_event_to_step_root_count_mismatch_when_count_matches() {
  let header = base_header()
  !valid_against_header(
    header,
    proof.CountFault {
      witness: proof.EventToStepRootCountMismatch {
        proof: empty_root_count_proof(transition_trace.EventToStepRootDomain),
      },
    },
  )
}

test accepts_omitted_due_deposit_fault() {
  let deposit_info = sample_deposit_info(0)
  let reference_input = history.order_reference(
    h28_a,
    user_events.out_ref_to_nonce(out_ref(0)),
    order_facts.DepositPayload {
      event: ledger_state.DepositEvent { id: out_ref(0), info: deposit_info },
    },
    15,
  )
  let header = base_header()

  timing_fixture.valid(
    header,
    proof.OmittedDueL1Event {
      witness: proof.OmittedDueDeposit {
        source_non_membership: empty_non_membership(
          transition_trace.DepositsRootDomain,
          out_ref(0),
        ),
      },
    },
    dummy_hub_datum(),
    timing_fixture.evidence(header, [reference_input]),
  )
}

test accepts_omitted_withdrawal_at_authenticated_end_time_boundary() {
  let header = base_header()
  omitted_withdrawal_event_is_valid(
    header,
    header.end_time,
    empty_non_membership(transition_trace.WithdrawalsRootDomain, out_ref(0)),
  )
}

test rejects_omitted_withdrawal_at_excluded_start_time_boundary() {
  let header = base_header()
  !omitted_withdrawal_event_is_valid(
    header,
    header.start_time,
    empty_non_membership(transition_trace.WithdrawalsRootDomain, out_ref(0)),
  )
}

test rejects_omitted_withdrawal_published_after_challenged_block() {
  let header = base_header()
  !omitted_withdrawal_event_is_valid(
    header,
    header.end_time + 1,
    empty_non_membership(transition_trace.WithdrawalsRootDomain, out_ref(0)),
  )
}

test rejects_omitted_withdrawal_already_committed_in_source_root() {
  let source_membership = withdrawal_source_membership(
    out_ref(0),
    valid_withdrawal_info(),
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    withdrawals_root: source_membership.root,
    withdrawal_count: 1,
  }
  !omitted_withdrawal_event_is_valid(
    header,
    header.end_time,
    empty_non_membership(transition_trace.WithdrawalsRootDomain, out_ref(0)),
  )
}

test accepts_omitted_forced_order_at_authenticated_end_time_boundary() {
  omitted_forced_event_is_valid(base_header().end_time)
}

test rejects_omitted_forced_order_at_excluded_start_time_boundary() {
  !omitted_forced_event_is_valid(base_header().start_time)
}

test rejects_omitted_forced_order_published_after_challenged_block() {
  !omitted_forced_event_is_valid(base_header().end_time + 1)
}

test accepts_late_forced_order_as_out_of_window_source_event() {
  let event_asset_name = #"01"

  let source_membership = forced_source_membership(
    out_ref(0),
    authenticated_forced_tx(rejection_reason_v1.ForcedTxValid),
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root: source_membership.root,
    forced_transaction_count: 1,
  }
  timing_fixture.valid(
    header,
    proof.OutOfWindowSourceEvent {
      witness: proof.OutOfWindowForcedTransaction {
        event_ref_input_index: 0,
        event_asset_name,
        validity_override: rejection_reason_v1.ForcedTxValid,
        source_membership,
      },
    },
    dummy_hub_datum(),
    timing_fixture.evidence(
      header,
      [tx_order_reference_input(header.end_time + 1, event_asset_name)],
    ),
  )
}

// The early side of the forced due rule `start_time < inclusion_time <=
// end_time`: an order at or before `start_time` is out of window, one
// millisecond after it is due.
test accepts_forced_order_at_start_time_as_out_of_window_source_event() {
  included_interval_forced_order_is_out_of_window(
    -1,
    -1,
    slot_domain_header().start_time,
  )
}

test accepts_forced_order_before_start_time_as_out_of_window_source_event() {
  included_interval_forced_order_is_out_of_window(
    -1,
    -1,
    slot_domain_header().start_time - 1,
  )
}

test rejects_forced_order_just_after_start_time_as_out_of_window_source_event() {
  !included_interval_forced_order_is_out_of_window(
    -1,
    -1,
    slot_domain_header().start_time + 1,
  )
}

// Forced-order due-ness in the real time domains: header event times are
// POSIX milliseconds, native validity scalars are slots, and `block_slot` is
// the slot the validation machine checks the interval against. Due-ness is the
// inclusion window alone; the interval decides only the machine verdict, so an
// order whose interval excludes `block_slot` is still due, and the honest
// block includes it with a `ValidityIntervalExcludesBlockSlot` verdict.
const slot_domain_block_slot: Int = 70_000_000

fn slot_domain_header() -> ledger_state.HeaderV1 {
  ledger_state.HeaderV1 {
    ..base_header(),
    start_time: 1_700_000_000_000,
    end_time: 1_700_000_020_000,
    block_slot: slot_domain_block_slot,
  }
}

/// `OmittedDueForcedTransaction` against an empty forced root, for an order
/// with the given interval and inclusion time.
fn omitted_interval_forced_order_is_valid(
  validity_interval_start: Int,
  validity_interval_end: Int,
  inclusion_time: Int,
) -> Bool {
  let header = slot_domain_header()
  timing_fixture.valid(
    header,
    proof.OmittedDueL1Event {
      witness: proof.OmittedDueForcedTransaction {
        event_ref_input_index: 0,
        event_asset_name: #"01",
        validity_override: rejection_reason_v1.ForcedTxValid,
        source_non_membership: empty_non_membership(
          transition_trace.ForcedTransactionsV1RootDomain,
          out_ref(0),
        ),
      },
    },
    dummy_hub_datum(),
    timing_fixture.evidence(
      header,
      [
        tx_order_reference_input_for(
          inclusion_time,
          #"01",
          authenticated_tx_order_payload_with_interval(
            validity_interval_start,
            validity_interval_end,
          ),
        ),
      ],
    ),
  )
}

/// `OutOfWindowForcedTransaction` against a block that includes the order with
/// the given interval and inclusion time.
fn included_interval_forced_order_is_out_of_window(
  validity_interval_start: Int,
  validity_interval_end: Int,
  inclusion_time: Int,
) -> Bool {
  let source_membership = forced_source_membership(
    out_ref(0),
    authenticated_forced_tx_with_interval(
      rejection_reason_v1.ForcedTxValid,
      validity_interval_start,
      validity_interval_end,
    ),
  )
  let header = ledger_state.HeaderV1 {
    ..slot_domain_header(),
    forced_transactions_root: source_membership.root,
    forced_transaction_count: 1,
  }
  timing_fixture.valid(
    header,
    proof.OutOfWindowSourceEvent {
      witness: proof.OutOfWindowForcedTransaction {
        event_ref_input_index: 0,
        event_asset_name: #"01",
        validity_override: rejection_reason_v1.ForcedTxValid,
        source_membership,
      },
    },
    dummy_hub_datum(),
    timing_fixture.evidence(
      header,
      [
        tx_order_reference_input_for(
          inclusion_time,
          #"01",
          authenticated_tx_order_payload_with_interval(
            validity_interval_start,
            validity_interval_end,
          ),
        ),
      ],
    ),
  )
}

/// Both polarities for one interval: inside the inclusion window the order is
/// due (omission convicts, inclusion does not); one millisecond past the window
/// it is not (inclusion convicts, omission does not).
fn interval_forced_order_due_by_inclusion_time_only(
  validity_interval_start: Int,
  validity_interval_end: Int,
) -> Bool {
  let header = slot_domain_header()
  let inside = header.end_time
  let after = header.end_time + 1
  and {
    omitted_interval_forced_order_is_valid(
      validity_interval_start,
      validity_interval_end,
      inside,
    ),
    !included_interval_forced_order_is_out_of_window(
      validity_interval_start,
      validity_interval_end,
      inside,
    ),
    !omitted_interval_forced_order_is_valid(
      validity_interval_start,
      validity_interval_end,
      after,
    ),
    included_interval_forced_order_is_out_of_window(
      validity_interval_start,
      validity_interval_end,
      after,
    ),
  }
}

test forced_order_with_bounded_interval_containing_block_slot_is_due_by_inclusion_time() {
  interval_forced_order_due_by_inclusion_time_only(
    slot_domain_block_slot - 100,
    slot_domain_block_slot + 100,
  )
}

test forced_order_with_bounded_interval_ending_before_block_slot_is_due_by_inclusion_time() {
  interval_forced_order_due_by_inclusion_time_only(
    slot_domain_block_slot - 200,
    slot_domain_block_slot - 100,
  )
}

test forced_order_with_bounded_interval_starting_after_block_slot_is_due_by_inclusion_time() {
  interval_forced_order_due_by_inclusion_time_only(
    slot_domain_block_slot + 100,
    slot_domain_block_slot + 200,
  )
}

test forced_order_with_open_start_interval_is_due_by_inclusion_time() {
  interval_forced_order_due_by_inclusion_time_only(
    -1,
    slot_domain_block_slot - 100,
  )
}

test forced_order_with_open_end_interval_is_due_by_inclusion_time() {
  interval_forced_order_due_by_inclusion_time_only(
    slot_domain_block_slot + 100,
    -1,
  )
}

test forced_order_with_unbounded_interval_is_due_by_inclusion_time() {
  interval_forced_order_due_by_inclusion_time_only(-1, -1)
}

// No case for a bound below -1: the order mint decodes the submitted body and
// refuses one (`docs/spec/midgard-tx.md` §2.1), so no such order exists
// for these proofs to read. `tx_order_mint_refuses_a_submitted_start_below_the_sentinel`
// in `user-events/tx-order-v1.test.ak` pins that.

test forced_order_with_inverted_interval_is_due_by_inclusion_time() {
  interval_forced_order_due_by_inclusion_time_only(
    slot_domain_block_slot + 100,
    slot_domain_block_slot - 100,
  )
}

fn late_rejected_forced_source_is_valid(
  mutate_witness: Bool,
  mutate_reason: Bool,
) -> Bool {
  let original = authenticated_forced_tx(verdict_plutus_failed())
  let source_membership = forced_source_membership(
    out_ref(0),
    ledger_state.ForcedInclusionTxV1 {
      ..original,
      submitted_source: ledger_state.ForcedTxProofSourceV1 {
        ..original.submitted_source,
        witness_set_compact_cbor: if mutate_witness {
          #"80"
        } else {
          original.submitted_source.witness_set_compact_cbor
        },
      },
    },
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root: source_membership.root,
    forced_transaction_count: 1,
  }
  timing_fixture.valid(
    header,
    proof.OutOfWindowSourceEvent {
      witness: proof.OutOfWindowForcedTransaction {
        event_ref_input_index: 0,
        event_asset_name: #"01",
        validity_override: if mutate_reason {
          rejection_reason_v1.ForcedTxInvalid {
            reason: rejection_reason_v1.PlutusExecutionFailed {
              purpose_kind: 0,
              purpose_index: 1,
            },
          }
        } else {
          verdict_plutus_failed()
        },
        source_membership,
      },
    },
    dummy_hub_datum(),
    timing_fixture.evidence(
      header,
      [tx_order_reference_input(header.end_time + 1, #"01")],
    ),
  )
}

test accepts_late_rejected_forced_order_from_submitted_valid_bytes() {
  late_rejected_forced_source_is_valid(False, False)
}

test rejects_late_rejected_forced_order_with_changed_witness_source() {
  !late_rejected_forced_source_is_valid(True, False)
}

test rejects_late_rejected_forced_order_with_changed_verdict() {
  !late_rejected_forced_source_is_valid(False, True)
}

test accepts_late_withdrawal_as_out_of_window_source_event() {
  out_of_window_withdrawal_is_valid(
    base_header().end_time + 1,
    False,
    ledger_state.IncorrectWithdrawalSignature,
  )
}

test rejects_in_window_withdrawal_as_out_of_window_source_event() {
  !out_of_window_withdrawal_is_valid(
    base_header().end_time,
    False,
    ledger_state.IncorrectWithdrawalSignature,
  )
}

test rejects_out_of_window_withdrawal_with_mismatched_submitted_body() {
  !out_of_window_withdrawal_is_valid(
    base_header().end_time + 1,
    True,
    ledger_state.WithdrawalIsValid,
  )
}

test accepts_out_of_window_deposit_fault() {
  let deposit_info = sample_deposit_info(0)
  let source_membership = deposit_source_membership(out_ref(0), deposit_info)
  let reference_input = history.order_reference(
    h28_a,
    user_events.out_ref_to_nonce(out_ref(0)),
    order_facts.DepositPayload {
      event: ledger_state.DepositEvent { id: out_ref(0), info: deposit_info },
    },
    30,
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    deposits_root: source_membership.root,
    deposit_count: 1,
  }

  timing_fixture.valid(
    header,
    proof.OutOfWindowSourceEvent {
      witness: proof.OutOfWindowDeposit { source_membership },
    },
    dummy_hub_datum(),
    timing_fixture.evidence(header, [reference_input]),
  )
}

// Accepted forced transaction: the streamed accepted-transaction final replays
// it as it replays an L2 transaction. Its leaf is opened over raw bytes under
// the forced-transactions root and must carry `ForcedTxValid`.

fn raw_forced_source_membership(
  tx_order_id: ledger_state.TxOrderId,
  leaf: ledger_state.ForcedInclusionTxV1,
) -> transition_trace.RootMembershipProof<ByteArray, ByteArray> {
  let key_bytes = cbor.serialise(tx_order_id)
  let value_bytes = cbor.serialise(leaf)
  let phas_root = mpf.root(mpf.insert(mpf.empty, key_bytes, value_bytes, []))
  transition_trace.RootMembershipProof {
    domain: transition_trace.ForcedTransactionsV1RootDomain,
    root: transition_trace.commit_counted_root(
      transition_trace.ForcedTransactionsV1RootDomain,
      phas_root,
      1,
    ),
    phas_root,
    count: 1,
    key: key_bytes,
    value: value_bytes,
    proof: [],
  }
}

fn forced_valid_binding(
  event_key: ledger_state.EventKey,
  phase: ledger_state.TransitionPhase,
  source: transition_trace.RootMembershipProof<ByteArray, ByteArray>,
  forced_transactions_root: ByteArray,
) -> Bool {
  let trace_proof = trace_membership(step(0, event_key, phase, h32_a, h32_b))
  let event_to_step = event_to_step_membership(event_key, 0, phase)
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root,
    transition_trace_root: trace_proof.root,
    event_to_step_root: event_to_step.root,
    forced_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }
  proof.validate_forced_valid_one_step_binding(
    header,
    trace_proof,
    event_to_step,
    source,
  )
}

fn forced_valid_source() -> transition_trace.RootMembershipProof<
  ByteArray,
  ByteArray,
> {
  raw_forced_source_membership(
    out_ref(0),
    authenticated_forced_tx(rejection_reason_v1.ForcedTxValid),
  )
}

fn forced_event_key(ix: Int) -> ledger_state.EventKey {
  ledger_state.ForcedTransactionEventKey { tx_order_id: out_ref(ix) }
}

test forced_valid_binding_opens_the_committed_leaf() {
  let source = forced_valid_source()
  forced_valid_binding(
    forced_event_key(0),
    ledger_state.ForcedTransaction,
    source,
    source.root,
  )
}

test forced_valid_binding_refuses_another_order() {
  let source = forced_valid_source()
  !forced_valid_binding(
    forced_event_key(1),
    ledger_state.ForcedTransaction,
    source,
    source.root,
  )
}

test forced_valid_binding_refuses_the_l2_phase() {
  let source = forced_valid_source()
  !forced_valid_binding(
    forced_event_key(0),
    ledger_state.L2Transaction,
    source,
    source.root,
  )
}

test forced_valid_binding_refuses_an_uncommitted_leaf() {
  !forced_valid_binding(
    forced_event_key(0),
    ledger_state.ForcedTransaction,
    forced_valid_source(),
    h32_c,
  )
}

test forced_valid_binding_refuses_a_transactions_root_leaf() {
  let source = raw_l2_source_membership(h32_a, #"d87980")
  !forced_valid_binding(
    forced_event_key(0),
    ledger_state.ForcedTransaction,
    transition_trace.RootMembershipProof {
      ..source,
      key: cbor.serialise(out_ref(0)),
    },
    source.root,
  )
}

test forced_valid_binding_refuses_an_l2_event_key() fail {
  let source = forced_valid_source()
  forced_valid_binding(
    ledger_state.L2TransactionEventKey { tx_id: h32_a },
    ledger_state.ForcedTransaction,
    source,
    source.root,
  )
}

test accepted_forced_leaf_opens_a_valid_leaf() {
  let leaf = authenticated_forced_tx(rejection_reason_v1.ForcedTxValid)
  proof.accepted_forced_leaf(cbor.serialise(leaf)) == leaf
}

test accepted_forced_leaf_refuses_an_invalid_verdict() fail {
  proof.accepted_forced_leaf(
    cbor.serialise(authenticated_forced_tx(verdict_plutus_failed())),
  ).tx_id != #""
}

test accepted_forced_leaf_refuses_a_fee_verdict() fail {
  proof.accepted_forced_leaf(
    cbor.serialise(
      authenticated_forced_tx(
        rejection_reason_v1.ForcedTxInvalid {
          reason: rejection_reason_v1.FeeBelowMinimum,
        },
      ),
    ),
  ).tx_id != #""
}

test accepted_forced_leaf_refuses_non_canonical_bytes() fail {
  let bytes = cbor.serialise(
    authenticated_forced_tx(rejection_reason_v1.ForcedTxValid),
  )
  let definite = bytearray.concat(
    #"d87983",
    builtin.slice_bytearray(3, builtin.length_of_bytearray(bytes) - 4, bytes),
  )
  proof.accepted_forced_leaf(definite).tx_id != #""
}

// The definite spelling decodes to the leaf, so the refusal above is the
// exact-bytes check, not the decoder.
test accepted_forced_leaf_non_canonical_bytes_decode_to_the_leaf() {
  let leaf = authenticated_forced_tx(rejection_reason_v1.ForcedTxValid)
  let bytes = cbor.serialise(leaf)
  let definite = bytearray.concat(
    #"d87983",
    builtin.slice_bytearray(3, builtin.length_of_bytearray(bytes) - 4, bytes),
  )
  let leaf_data: Data = leaf
  cbor_deserialise.deserialise(definite) == Some(leaf_data)
}

// The L2 binding is unchanged: it opens the transactions root under an
// L2TransactionEventKey only.
test l2_binding_opens_the_committed_source() {
  let source = raw_l2_source_membership(h32_a, #"d87980")
  let event_key = ledger_state.L2TransactionEventKey { tx_id: h32_a }
  let trace_proof = trace_membership(
    step(0, event_key, ledger_state.L2Transaction, h32_a, h32_b),
  )
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.L2Transaction,
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transactions_root: source.root,
    transition_trace_root: trace_proof.root,
    event_to_step_root: event_to_step.root,
    l2_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }
  proof.validate_l2_one_step_binding(header, trace_proof, event_to_step, source)
}

test l2_binding_refuses_a_forced_event_key() fail {
  let source = forced_valid_source()
  let event_key = forced_event_key(0)
  let trace_proof = trace_membership(
    step(0, event_key, ledger_state.ForcedTransaction, h32_a, h32_b),
  )
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.ForcedTransaction,
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transactions_root: source.root,
    transition_trace_root: trace_proof.root,
    event_to_step_root: event_to_step.root,
    l2_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }
  proof.validate_l2_one_step_binding(header, trace_proof, event_to_step, source)
}

// An honest block commits each transaction's leaf verdict and no
// validation-trace descriptor: its validation-trace pair is the empty tree
// with count zero, whatever transactions it carries.

fn honest_empty_trace_root_header() -> ledger_state.HeaderV1 {
  let forced = forced_source_membership(
    out_ref(0),
    authenticated_forced_tx(rejection_reason_v1.ForcedTxValid),
  )
  let l2 = raw_l2_source_membership(h32_a, #"d87980")
  ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root: forced.root,
    transactions_root: l2.root,
    transition_trace_root: h32_c,
    event_to_step_root: h32_b,
    forced_transaction_count: 1,
    l2_transaction_count: 1,
    total_event_count: 2,
    transition_step_count: 2,
  }
}

test honest_empty_trace_root_block_is_committable() {
  ledger_state.header_v1_is_valid(honest_empty_trace_root_header())
}

/// A source-membership claim that the committed `source` has no validation
/// run under the header's empty validation-trace pair, spelled as the wire
/// data a prover would publish (witness constructor 3).
fn missing_run_claim(source: proof.SourceKeyOpening) -> Bool {
  let header = honest_empty_trace_root_header()
  let header_data: Data = header
  let source_data: Data = source
  let empty_proof: Data = builtin.list_data([])
  let claim = builtin.constr_data(
    0,
    [
      builtin.b_data(utils.serialise_and_hash_28(header_data)),
      header_data,
      builtin.constr_data(
        3,
        [
          builtin.constr_data(
            3,
            [
              source_data,
              builtin.b_data(env.empty_merkle_tree_root),
              empty_proof,
            ],
          ),
        ],
      ),
    ],
  )
  expect fault_proof: proof.TransitionFaultProof = claim
  proof.validate_source_fault_proof(fault_proof, asset_name_for(header))
}

test honest_empty_trace_root_block_is_not_convicted_of_a_missing_l2_run() fail {
  let l2 = raw_l2_source_membership(h32_a, #"d87980")
  missing_run_claim(
    proof.L2KeyOpening {
      tx_id: h32_a,
      value_hash: blake2b_256(l2.value),
      phas_root: l2.phas_root,
      proof: [],
    },
  )
}

test honest_empty_trace_root_block_is_not_convicted_of_a_missing_forced_run() fail {
  let forced = forced_source_membership(
    out_ref(0),
    authenticated_forced_tx(rejection_reason_v1.ForcedTxValid),
  )
  missing_run_claim(
    proof.ForcedKeyOpening {
      tx_order_id: forced.key,
      value_hash: blake2b_256(cbor.serialise(forced.value)),
      phas_root: forced.phas_root,
      proof: [],
    },
  )
}

// ============================================================================
// Operator L2 fee-accounting fraud proofs (TraceStart, TraceEnd, TraceLink,
// No-op invalid steps, and StepFeeFault).
// ============================================================================

fn step_with_fees(
  ix: Int,
  event_key: ledger_state.EventKey,
  phase: ledger_state.TransitionPhase,
  pre: ByteArray,
  post: ByteArray,
  pre_fees_collected: Int,
  post_fees_collected: Int,
) -> ledger_state.TransitionStep {
  ledger_state.TransitionStep {
    schema_version: 1,
    step_index: ix,
    event_key,
    phase,
    pre_utxos_root: pre,
    post_utxos_root: post,
    pre_fees_collected,
    post_fees_collected,
  }
}

fn native_l2_compact_cbor_with_fee(fee: Int) -> ByteArray {
  native_compact.encode_native_tx_compact_v1(
    native_types.NativeTxCompact {
      body: native_types.NativeTxBodyCompact {
        spend_inputs_hash: h32_b,
        reference_inputs_hash: h32_b,
        outputs_hash: h32_b,
        fee,
        validity_interval_start: -1,
        validity_interval_end: -1,
        required_observers_hash: h32_b,
        required_signers_hash: h32_b,
        mint_hash: h32_b,
        script_integrity_hash: h32_b,
        auxiliary_data_hash: h32_b,
        network_id: 0,
      },
      witness_set_hash: blake2b_256(native_l2_witness_set_compact_cbor()),
      validity_code: 0,
    },
  )
}

test accepts_trace_start_nonzero_pre_fees_fault() {
  let bad_step = step_with_fees(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_a,
    h32_b,
    1,
    1,
  )
  let ok_step = step_with_fees(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_a,
    h32_b,
    0,
    0,
  )
  let bad_proof = trace_membership(bad_step)
  let ok_proof = trace_membership(ok_step)
  and {
    proof.validate_control_fault_proof(
      prove(
        traced_header(bad_proof.root, env.empty_merkle_tree_root),
        proof.TraceBoundaryFault {
          side: proof.TraceStart,
          trace_proof: bad_proof,
        },
      ),
      asset_name_for(traced_header(bad_proof.root, env.empty_merkle_tree_root)),
    ),
    !proof.validate_control_fault_proof(
      prove(
        traced_header(ok_proof.root, env.empty_merkle_tree_root),
        proof.TraceBoundaryFault {
          side: proof.TraceStart,
          trace_proof: ok_proof,
        },
      ),
      asset_name_for(traced_header(ok_proof.root, env.empty_merkle_tree_root)),
    ),
  }
}

test accepts_trace_end_fee_mismatch_fault() {
  let step0 = step_with_fees(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_a,
    h32_b,
    0,
    250_000,
  )
  let trace_proof = trace_membership(step0)
  let bad_header = ledger_state.HeaderV1 {
    ..traced_header(trace_proof.root, env.empty_merkle_tree_root),
    total_fees: 250_001,
  }
  let ok_header = ledger_state.HeaderV1 {
    ..traced_header(trace_proof.root, env.empty_merkle_tree_root),
    total_fees: 250_000,
  }
  and {
    proof.validate_control_fault_proof(
      prove(
        bad_header,
        proof.TraceBoundaryFault { side: proof.TraceEnd, trace_proof },
      ),
      asset_name_for(bad_header),
    ),
    !proof.validate_control_fault_proof(
      prove(
        ok_header,
        proof.TraceBoundaryFault { side: proof.TraceEnd, trace_proof },
      ),
      asset_name_for(ok_header),
    ),
  }
}

test accepts_step_fee_fault_on_non_fee_step_delta() {
  let bad_w_step = step_with_fees(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_a,
    h32_b,
    100,
    101,
  )
  let bad_d_step = step_with_fees(
    0,
    ledger_state.DepositEventKey { deposit_id: out_ref(0) },
    ledger_state.Deposit,
    h32_a,
    h32_b,
    100,
    99,
  )
  let ok_w_step = step_with_fees(
    0,
    withdrawal_event_key(0),
    ledger_state.Withdrawal,
    h32_a,
    h32_b,
    100,
    100,
  )
  let l2_fee_step = step_with_fees(
    0,
    ledger_state.L2TransactionEventKey { tx_id: h32_a },
    ledger_state.L2Transaction,
    h32_a,
    h32_b,
    0,
    180_000,
  )
  let bad_w_trace = trace_membership(bad_w_step)
  let bad_d_trace = trace_membership(bad_d_step)
  let ok_w_trace = trace_membership(ok_w_step)
  let l2_trace = trace_membership(l2_fee_step)
  let bad_w_header = traced_header(bad_w_trace.root, env.empty_merkle_tree_root)
  let bad_d_header = traced_header(bad_d_trace.root, env.empty_merkle_tree_root)
  let ok_w_header = traced_header(ok_w_trace.root, env.empty_merkle_tree_root)
  let l2_header = traced_header(l2_trace.root, env.empty_merkle_tree_root)
  and {
    proof.validate_forced_fault_proof(
      prove(
        bad_w_header,
        proof.StepFeeFault {
          witness: proof.NonFeeStepFeeDelta { trace_proof: bad_w_trace },
        },
      ),
      asset_name_for(bad_w_header),
    ),
    proof.validate_forced_fault_proof(
      prove(
        bad_d_header,
        proof.StepFeeFault {
          witness: proof.NonFeeStepFeeDelta { trace_proof: bad_d_trace },
        },
      ),
      asset_name_for(bad_d_header),
    ),
    !proof.validate_forced_fault_proof(
      prove(
        ok_w_header,
        proof.StepFeeFault {
          witness: proof.NonFeeStepFeeDelta { trace_proof: ok_w_trace },
        },
      ),
      asset_name_for(ok_w_header),
    ),
    // False-conviction protection: NonFeeStepFeeDelta refuses L2Transaction steps.
    !proof.validate_forced_fault_proof(
      prove(
        l2_header,
        proof.StepFeeFault {
          witness: proof.NonFeeStepFeeDelta { trace_proof: l2_trace },
        },
      ),
      asset_name_for(l2_header),
    ),
  }
}

fn typed_l2_source_membership(
  tx_id: ByteArray,
  compact_cbor: ByteArray,
) -> transition_trace.RootMembershipProof<
  ByteArray,
  ledger_state.L2TransactionSourceV1,
> {
  let source = ledger_state.L2TransactionSourceV1 {
    tx_id,
    source: ledger_state.NativeTxProofSourceV1 {
      compact_cbor,
      witness_set_compact_cbor: native_l2_witness_set_compact_cbor(),
      field_preimage_lengths_cbor: native_l2_field_preimage_lengths_cbor(),
    },
  }
  let phas_root = mpf.root(
    mpf.insert(mpf.empty, tx_id, cbor.serialise(source), []),
  )
  transition_trace.RootMembershipProof {
    domain: transition_trace.TransactionsV1RootDomain,
    root: transition_trace.commit_counted_root(
      transition_trace.TransactionsV1RootDomain,
      phas_root,
      1,
    ),
    phas_root,
    count: 1,
    key: tx_id,
    value: source,
    proof: [],
  }
}

test accepts_step_fee_fault_on_accepted_l2_tx_fee_mismatch() {
  let compact_cbor = native_l2_compact_cbor_with_fee(180_000)
  let tx_id = native_l2_tx_id(compact_cbor)
  let source = typed_l2_source_membership(tx_id, compact_cbor)
  let event_key = ledger_state.L2TransactionEventKey { tx_id }
  let over_trace = trace_membership(
    step_with_fees(
      0,
      event_key,
      ledger_state.L2Transaction,
      h32_a,
      h32_b,
      10_000,
      190_001,
    ),
  )
  let under_trace = trace_membership(
    step_with_fees(
      0,
      event_key,
      ledger_state.L2Transaction,
      h32_a,
      h32_b,
      10_000,
      189_999,
    ),
  )
  let ok_trace = trace_membership(
    step_with_fees(
      0,
      event_key,
      ledger_state.L2Transaction,
      h32_a,
      h32_b,
      10_000,
      190_000,
    ),
  )
  let over_header = ledger_state.HeaderV1 {
    ..base_header(),
    transactions_root: source.root,
    transition_trace_root: over_trace.root,
    l2_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
    total_fees: 190_001,
  }
  let under_header = ledger_state.HeaderV1 {
    ..over_header,
    transition_trace_root: under_trace.root,
    total_fees: 189_999,
  }
  let ok_header = ledger_state.HeaderV1 {
    ..over_header,
    transition_trace_root: ok_trace.root,
    total_fees: 190_000,
  }
  and {
    proof.validate_forced_fault_proof(
      prove(
        over_header,
        proof.StepFeeFault {
          witness: proof.AcceptedL2TxFeeFault {
            trace_proof: over_trace,
            source_membership: source,
          },
        },
      ),
      asset_name_for(over_header),
    ),
    proof.validate_forced_fault_proof(
      prove(
        under_header,
        proof.StepFeeFault {
          witness: proof.AcceptedL2TxFeeFault {
            trace_proof: under_trace,
            source_membership: source,
          },
        },
      ),
      asset_name_for(under_header),
    ),
    !proof.validate_forced_fault_proof(
      prove(
        ok_header,
        proof.StepFeeFault {
          witness: proof.AcceptedL2TxFeeFault {
            trace_proof: ok_trace,
            source_membership: source,
          },
        },
      ),
      asset_name_for(ok_header),
    ),
  }
}

test accepted_l2_tx_fee_fault_rejects_invalid_validity_code_leaf() fail {
  let invalid_compact_cbor = native_compact.encode_native_tx_compact_v1(
    native_types.NativeTxCompact {
      body: native_types.NativeTxBodyCompact {
        spend_inputs_hash: h32_b,
        reference_inputs_hash: h32_b,
        outputs_hash: h32_b,
        fee: 180_000,
        validity_interval_start: -1,
        validity_interval_end: -1,
        required_observers_hash: h32_b,
        required_signers_hash: h32_b,
        mint_hash: h32_b,
        script_integrity_hash: h32_b,
        auxiliary_data_hash: h32_b,
        network_id: 0,
      },
      witness_set_hash: blake2b_256(native_l2_witness_set_compact_cbor()),
      validity_code: 1,
    },
  )
  let tx_id = native_l2_tx_id(invalid_compact_cbor)
  let source = typed_l2_source_membership(tx_id, invalid_compact_cbor)
  let event_key = ledger_state.L2TransactionEventKey { tx_id }
  let step_trace = trace_membership(
    step_with_fees(0, event_key, ledger_state.L2Transaction, h32_a, h32_a, 0, 0),
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    transactions_root: source.root,
    transition_trace_root: step_trace.root,
    l2_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }
  proof.validate_forced_fault_proof(
    prove(
      header,
      proof.StepFeeFault {
        witness: proof.AcceptedL2TxFeeFault {
          trace_proof: step_trace,
          source_membership: source,
        },
      },
    ),
    asset_name_for(header),
  )
}

test accepts_step_fee_fault_on_accepted_forced_tx_fee_inflation() {
  let empty = empty_native_transaction()
  let fee_tx = native_types.MidgardTransaction {
    ..empty,
    body: native_types.MidgardTransactionBody { ..empty.body, fee: 200_000 },
  }
  let leaf = authenticated_forced_tx_of(
    fee_tx,
    rejection_reason_v1.ForcedTxValid,
  )
  let source = forced_source_membership(out_ref(0), leaf)
  let event_key = forced_event_key(0)
  let bad_trace = trace_membership(
    step_with_fees(
      0,
      event_key,
      ledger_state.ForcedTransaction,
      h32_a,
      h32_b,
      50_000,
      250_001,
    ),
  )
  let ok_trace = trace_membership(
    step_with_fees(
      0,
      event_key,
      ledger_state.ForcedTransaction,
      h32_a,
      h32_b,
      50_000,
      250_000,
    ),
  )
  let bad_header = ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root: source.root,
    transition_trace_root: bad_trace.root,
    forced_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
    total_fees: 250_001,
  }
  let ok_header = ledger_state.HeaderV1 {
    ..bad_header,
    transition_trace_root: ok_trace.root,
    total_fees: 250_000,
  }
  and {
    proof.validate_forced_fault_proof(
      prove(
        bad_header,
        proof.StepFeeFault {
          witness: proof.AcceptedForcedTxFeeFault {
            trace_proof: bad_trace,
            source_membership: source,
          },
        },
      ),
      asset_name_for(bad_header),
    ),
    !proof.validate_forced_fault_proof(
      prove(
        ok_header,
        proof.StepFeeFault {
          witness: proof.AcceptedForcedTxFeeFault {
            trace_proof: ok_trace,
            source_membership: source,
          },
        },
      ),
      asset_name_for(ok_header),
    ),
  }
}

test accepted_forced_tx_fee_fault_rejects_invalid_forced_leaf() fail {
  let empty = empty_native_transaction()
  let fee_tx = native_types.MidgardTransaction {
    ..empty,
    body: native_types.MidgardTransactionBody { ..empty.body, fee: 200_000 },
  }
  let leaf = authenticated_forced_tx_of(fee_tx, verdict_plutus_failed())
  let source = forced_source_membership(out_ref(0), leaf)
  let event_key = forced_event_key(0)
  let ok_trace = trace_membership(
    step_with_fees(
      0,
      event_key,
      ledger_state.ForcedTransaction,
      h32_a,
      h32_a,
      0,
      0,
    ),
  )
  let header = ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root: source.root,
    transition_trace_root: ok_trace.root,
    forced_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }
  proof.validate_forced_fault_proof(
    prove(
      header,
      proof.StepFeeFault {
        witness: proof.AcceptedForcedTxFeeFault {
          trace_proof: ok_trace,
          source_membership: source,
        },
      },
    ),
    asset_name_for(header),
  )
}

test accepts_invalid_forced_noop_fee_change_fault() {
  let leaf = authenticated_forced_tx(verdict_plutus_failed())
  let source = forced_source_membership(out_ref(0), leaf)
  let event_key = forced_event_key(0)
  let event_to_step = event_to_step_membership(
    event_key,
    0,
    ledger_state.ForcedTransaction,
  )
  // UTxO root stays identical, but fee counter was inflated on a rejected forced tx.
  let bad_trace = trace_membership(
    step_with_fees(
      0,
      event_key,
      ledger_state.ForcedTransaction,
      h32_a,
      h32_a,
      0,
      100,
    ),
  )
  let ok_trace = trace_membership(
    step_with_fees(
      0,
      event_key,
      ledger_state.ForcedTransaction,
      h32_a,
      h32_a,
      0,
      0,
    ),
  )
  let bad_header = ledger_state.HeaderV1 {
    ..base_header(),
    forced_transactions_root: source.root,
    transition_trace_root: bad_trace.root,
    event_to_step_root: event_to_step.root,
    forced_transaction_count: 1,
    total_event_count: 1,
    transition_step_count: 1,
  }
  let ok_header = ledger_state.HeaderV1 {
    ..bad_header,
    transition_trace_root: ok_trace.root,
  }
  and {
    proof.validate_forced_fault_proof(
      prove(
        bad_header,
        proof.InvalidOneStepTransition {
          witness: proof.InvalidForcedTransactionNoOpTransition {
            trace_proof: bad_trace,
            event_to_step,
            source_membership: source,
          },
        },
      ),
      asset_name_for(bad_header),
    ),
    !proof.validate_forced_fault_proof(
      prove(
        ok_header,
        proof.InvalidOneStepTransition {
          witness: proof.InvalidForcedTransactionNoOpTransition {
            trace_proof: ok_trace,
            event_to_step,
            source_membership: source,
          },
        },
      ),
      asset_name_for(ok_header),
    ),
  }
}
