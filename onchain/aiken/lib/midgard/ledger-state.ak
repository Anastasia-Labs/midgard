//// Midgard's ledger state types are described in the specification (§ 1).
//// Midgard uses two distinct data representations for ledger state:
////
////   - The *full* representation contains complete data structures.
////     It is stored offchain and only small parts of it may be occasionally
////     submitted onchain during fraud-proof verification.
////     The full representation sometimes includes fields that are compact
////     representations of its other variable-sized fields.
////   - The *compact* representation is a fixed-sized data structure derived from
////     the full representation by abbreviating all variable-sized fields.
////     Other than in fraud-proof scripts, all onchain scripts must use the
////     compact representation.
////
//// The compact transaction format these types commit to is specified in
//// `docs/spec/midgard-tx.md`.

use aiken/builtin
use aiken/crypto.{Signature, VerificationKey, VerificationKeyHash}
use aiken/primitive/bytearray
use cardano/address.{Address}
use cardano/transaction.{Datum as CardanoDatum, OutputReference}
use env
use midgard/common/types.{H28, H32, MerkleRoot, PosixTime, ValuePairs}
use midgard/rejection_reason_v1.{OperatorVerdictV1}
use midgard/validation_trace_v1

// # Ledger state types

// ## Block

/// Midgard block header hash.
/// Compact representation.
pub type HeaderHash =
  H28<HeaderV1>

pub type MidgardLedgerRoot =
  MerkleRoot<OutputReference, ByteArray>

/// Canonical proof-complete Midgard V1 block header.
/// Compact representation.
pub type HeaderV1 {
  prev_utxos_root: MidgardLedgerRoot,
  utxos_root: MidgardLedgerRoot,
  withdrawals_root: WithdrawalsRoot,
  forced_transactions_root: ForcedTransactionsRoot,
  transactions_root: MidgardTxsRoot,
  deposits_root: DepositsRoot,
  transition_trace_root: TransitionTraceRoot,
  event_to_step_root: EventToStepRoot,
  validation_traces_root: ValidationTracesRoot,
  withdrawal_count: Int,
  forced_transaction_count: Int,
  l2_transaction_count: Int,
  deposit_count: Int,
  total_event_count: Int,
  transition_step_count: Int,
  validation_trace_count: Int,
  start_time: PosixTime,
  end_time: PosixTime,
  block_slot: Int,
  expected_network_id: Int,
  min_fee_a: Int,
  min_fee_b: Int,
  prev_header_hash: HeaderHash,
  operator_vkey: VerificationKeyHash,
  protocol_version: Int,
}

// ## Confirmed state

/// Midgard confirmed state.
/// Compact representation.
pub type ConfirmedState {
  header_hash: HeaderHash,
  prev_header_hash: HeaderHash,
  utxo_root: MidgardLedgerRoot,
  start_time: PosixTime,
  end_time: PosixTime,
  protocol_version: Int,
}

pub const genesis_header_hash: HeaderHash =
  #"00000000000000000000000000000000000000000000000000000000"

pub const genesis_utxo_root: MidgardLedgerRoot = env.empty_merkle_tree_root

pub const genesis_protocol_version: Int = 0

pub const protocol_version_v1: Int = 1

/// Construct the sole authenticated state-queue genesis sentinel. Protocol
/// version zero identifies only this exact all-genesis state; it is not an
/// ordinary block-header version.
pub fn genesis_confirmed_state_v1(genesis_time: Int) -> Option<ConfirmedState> {
  if genesis_time < 0 {
    None
  } else {
    Some(
      ConfirmedState {
        header_hash: genesis_header_hash,
        prev_header_hash: genesis_header_hash,
        utxo_root: genesis_utxo_root,
        start_time: genesis_time,
        end_time: genesis_time,
        protocol_version: genesis_protocol_version,
      },
    )
  }
}

/// Authenticate either the exact genesis sentinel or an ordinary confirmed V1
/// state and return the protocol version required for its next ordinary
/// header. The sentinel's zero cannot leak into any committed header.
pub fn confirmed_state_next_header_protocol_version_v1(
  confirmed_state: ConfirmedState,
) -> Option<Int> {
  let
      ConfirmedState {
        header_hash,
        prev_header_hash,
        utxo_root,
        start_time,
        end_time,
        protocol_version,
      }
    = confirmed_state
  let is_genesis = and {
    protocol_version == genesis_protocol_version,
    header_hash == genesis_header_hash,
    prev_header_hash == genesis_header_hash,
    utxo_root == genesis_utxo_root,
    start_time >= 0,
    start_time == end_time,
  }
  if is_genesis {
    Some(protocol_version_v1)
  } else if and {
    protocol_version == protocol_version_v1,
    header_hash != genesis_header_hash,
    start_time >= 0,
    start_time <= end_time,
  } {
    Some(protocol_version_v1)
  } else {
    None
  }
}

/// Seven-day maturity for the canonical V1 deployment.
pub const block_maturity_duration_v1: Int = env.block_maturity_duration_v1

pub const transition_step_schema_version_v1: Int = 1

// Immutable canonical V1 consensus bounds. These are deployment identity, not
// operator-configurable tuning knobs.
pub const max_withdrawal_count_v1: Int = 10_000

pub const max_forced_transaction_count_v1: Int = 10_000

pub const max_l2_transaction_count_v1: Int = 10_000

pub const max_deposit_count_v1: Int = 10_000

fn root_matches_count_v1(root: ByteArray, count: Int) -> Bool {
  if count == 0 {
    root == env.empty_merkle_tree_root
  } else {
    and {
      count > 0,
      root != env.empty_merkle_tree_root,
      bytearray.length(root) == 32,
    }
  }
}

fn header_validation_context_scalars_v1_are_valid(header: HeaderV1) -> Bool {
  and {
    header.expected_network_id == 0 || header.expected_network_id == 1,
    header.min_fee_a >= 0,
    header.min_fee_b >= 0,
  }
}

pub fn header_v1_is_valid(header: HeaderV1) -> Bool {
  and {
    header.protocol_version == protocol_version_v1,
    header_validation_context_scalars_v1_are_valid(header),
    root_matches_count_v1(header.withdrawals_root, header.withdrawal_count),
    root_matches_count_v1(header.transactions_root, header.l2_transaction_count),
    root_matches_count_v1(header.deposits_root, header.deposit_count),
    header.withdrawal_count >= 0,
    header.withdrawal_count <= max_withdrawal_count_v1,
    header.forced_transaction_count >= 0,
    header.forced_transaction_count <= max_forced_transaction_count_v1,
    header.l2_transaction_count >= 0,
    header.l2_transaction_count <= max_l2_transaction_count_v1,
    header.deposit_count >= 0,
    header.deposit_count <= max_deposit_count_v1,
    header.total_event_count == header.withdrawal_count + header.forced_transaction_count + header.l2_transaction_count + header.deposit_count,
    header.transition_step_count == header.total_event_count,
    root_matches_count_v1(
      header.forced_transactions_root,
      header.forced_transaction_count,
    ),
    root_matches_count_v1(
      header.transition_trace_root,
      header.total_event_count,
    ),
    root_matches_count_v1(header.event_to_step_root, header.total_event_count),
    // A block commits each transaction's leaf verdict and no validation-trace
    // descriptor, so the pair is pinned to the empty tree.
    header.validation_traces_root == env.empty_merkle_tree_root,
    header.validation_trace_count == 0,
  }
}

// ## User events

pub fn unsafe_event_to_key_value_pair(
  event_datum_data: Data,
) -> Pair<Data, Data> {
  expect [id_data, info_data, ..] = builtin.unconstr_fields(event_datum_data)
  Pair(id_data, info_data)
}

// ### Deposit event

pub type DepositsRoot =
  MerkleRoot<DepositId, DepositInfo>

pub type DepositId =
  OutputReference

pub type DepositInfo {
  l2_address: Address,
  l2_network_id: Int,
  l2_datum: Option<Data>,
}

pub type DepositEvent {
  id: DepositId,
  info: DepositInfo,
}

// ### Withdrawal event

pub type WithdrawalsRoot =
  MerkleRoot<WithdrawalId, WithdrawalInfo>

pub type WithdrawalId =
  OutputReference

pub type WithdrawalBody {
  l2_outref: OutputReference,
  l2_owner: VerificationKeyHash,
  l2_value: MidgardValue,
  l1_address: Address,
  l1_datum: CardanoDatum,
}

pub type WithdrawalSignature =
  Pair<VerificationKey, Signature>

pub type WithdrawalValidity {
  WithdrawalIsValid
  NonExistentWithdrawalUtxo
  SpentWithdrawalUtxo { l2_tx_id: MidgardTxId }
  IncorrectWithdrawalOwner
  IncorrectWithdrawalValue
  IncorrectWithdrawalSignature
  TooManyTokensInWithdrawal
  UnpayableWithdrawalValue
}

pub type WithdrawalInfo {
  body: WithdrawalBody,
  signature: WithdrawalSignature,
  validity: WithdrawalValidity,
}

pub type WithdrawalEvent {
  id: WithdrawalId,
  info: WithdrawalInfo,
}

// ### Transaction order event

pub type TxOrderId =
  OutputReference

pub type NativeTxProofSourceV1 {
  compact_cbor: ByteArray,
  witness_set_compact_cbor: ByteArray,
  field_preimage_lengths_cbor: ByteArray,
}

pub type ForcedTxProofSourceV1 {
  compact_cbor: ByteArray,
  witness_set_compact_cbor: ByteArray,
  field_preimage_lengths_cbor: ByteArray,
}

/// The L1 forced-inclusion order's payload.
///
/// It names no per-item publication receipt. Under `docs/spec/midgard-tx.md`
/// §4 a field commitment is a flat hash, so there is no per-item Merkle opening
/// to check against one, and `verify_order_material`'s all-empty clause refuses
/// a payload that declares counted roots in place of flat commitments.
///
/// Availability is not in this datum either: see "What "available" means
/// here" on `midgard/user_events/tx_order_v1.verify_order_material`.
pub type TxOrderPayloadV1 {
  tx_id: ByteArray,
  transaction_commitment: ByteArray,
  submitted_source: ForcedTxProofSourceV1,
}

pub type TxOrderEventV1 {
  id: TxOrderId,
  tx: TxOrderPayloadV1,
}

pub type ForcedTransactionsRoot =
  MerkleRoot<TxOrderId, ForcedInclusionTxV1>

// ## Transaction

/// The hash of the compact transaction body.
pub type MidgardTxId =
  H32<ByteArray>

pub type MidgardTxsRoot =
  MerkleRoot<MidgardTxId, ByteArray>

/// The committed source of an L2 transaction, as the block's `transactions_root`
/// carries it.
///
/// **No `transaction_commitment`.** Under `docs/spec/midgard-tx.md` §4 the
/// transition-trace family authenticates the compact bytes against the tx-id
/// anchor through the §8.8 door, and `validation_claim_v1` anchors on the
/// derivation directly: `native_tx_proof_commitment_v1(source)` against the
/// machine state's `transaction_commitment`, once per claim. A carried copy
/// every reader has to re-derive before trusting is not a commitment — it is 32
/// bytes of serialized weight on every leaf of the transactions root, re-hashed
/// by every watcher replaying the block, and one more place for a producer to
/// write something a consumer must remember to check.
///
/// This holds for the **committed source leaf only**: `TxOrderPayloadV1`
/// carries a `transaction_commitment`, because the L1 forced-order path names
/// an order by the proof-source triple it was finalized against.
pub type L2TransactionSourceV1 {
  tx_id: ByteArray,
  source: NativeTxProofSourceV1,
}

/// The forced-inclusion twin of `L2TransactionSourceV1`, carrying the
/// operator's recorded verdict. It carries no `transaction_commitment`, for the
/// same reason — see that type.
///
/// `verdict` names a rejection's reason (and the reason's subject coordinates)
/// from the fully enumerated `RejectionReasonV1`, making the forced leaf the
/// per-tx rejection commitment the fault-proof threads bind to.
pub type ForcedInclusionTxV1 {
  tx_id: ByteArray,
  submitted_source: ForcedTxProofSourceV1,
  verdict: OperatorVerdictV1,
}

pub type TransitionPhase {
  Withdrawal
  ForcedTransaction
  L2Transaction
  Deposit
}

pub type EventKey {
  WithdrawalEventKey { withdrawal_id: WithdrawalId }
  ForcedTransactionEventKey { tx_order_id: TxOrderId }
  L2TransactionEventKey { tx_id: MidgardTxId }
  DepositEventKey { deposit_id: DepositId }
}

pub type EventToStepValue {
  step_index: Int,
  phase: TransitionPhase,
}

pub type EventToStepRoot =
  MerkleRoot<EventKey, EventToStepValue>

pub type TransitionStep {
  schema_version: Int,
  step_index: Int,
  event_key: EventKey,
  phase: TransitionPhase,
  pre_utxos_root: MidgardLedgerRoot,
  post_utxos_root: MidgardLedgerRoot,
}

pub fn transition_step_v1_is_valid(step: TransitionStep) -> Bool {
  step.schema_version == transition_step_schema_version_v1
}

pub type TransitionTraceRoot =
  MerkleRoot<Int, TransitionStep>

pub type ValidationTracesRoot =
  MerkleRoot<EventKey, validation_trace_v1.ValidationTraceDescriptorV1>

pub type MidgardValue =
  ValuePairs
