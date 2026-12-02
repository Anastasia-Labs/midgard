//// The producer half of the §8 field-preimage carriage ladder
//// (`docs/spec/midgard-tx.md` §8.4-§8.7); `native_tx_field_access_v1` is the
//// consumer half. This module owns the deterministic §8.4 split rule, which
//// makes independent publishers byte-compatible, and the §8.6 certification
//// predicate that `validators/field-preimage-certificate.ak` wraps.
////
//// Positional identity stays internal (§4): the tx-id is re-derived from the
//// committed CBOR and the field hash is read from it, never accepted from a
//// caller.
////
//// Deliberate copies of door logic, each pinned by test:
////   * `field_commitment_at` (door: `field_commitment_at`), pinned by
////     `certification_binds_each_field_to_its_positional_commitment`.
////   * `raw_chunk_bytes` (door: `raw_carriage_bytes`), pinned by
////     `field_preimage_certificate_handler_mint_rejects_a_negative_chunk_index`.
////   * `chunk_shape_matches` (door: `chunk_lengths_match`); both lean on the
////     same caller guards, pinned by `certification_rejects_a_lopsided_split`.
////   * `chunk_slice` (door: its own slicing helper), pinned by
////     `split_agrees_with_an_independent_derivation`.

use aiken/builtin
use aiken/collection/list
use aiken/crypto.{VerificationKeyHash, blake2b_256}
use aiken/primitive/bytearray
use cardano/transaction.{InlineDatum, Input}
use midgard/fraud_proofs/native_tx/compact.{
  decode_native_tx_witness_set_compact, validation_source_kind_v1,
  verify_tx_compact_cbor_v1,
}
use midgard/fraud_proofs/native_tx/types.{
  NativeTxBodyCompact, NativeTxWitnessSetCompact, TxCompactView,
}
use midgard/native_tx_field_access_v1.{
  FieldPreimageCertificateV1, chunk_bytes_k, expected_chunk_count,
  field_commitment, field_count, max_transaction_aggregate_field_bytes,
}

// ---------------------------------------------------------------------------
// Wire types
// ---------------------------------------------------------------------------

/// The §8.6 certification redeemer. Constructor order is frozen consensus wire
/// format — `Certify` is Constr 0, `Retire` 1 — because an off-chain minter
/// emits these tags and the compiled policy branches on them.
///
/// `Certify` carries no identity: publication and certification are
/// permissionless (§8.7), so the policy checks content and never who supplied
/// it. What it carries is the committed structures the field hash is extracted
/// from, and the positional order of the raw chunks (§8.6: "order is supplied
/// by the redeemer's reference-input indices and verified in one shot").
pub type FieldPreimageCertificateMintRedeemerV1 {
  Certify {
    source_kind: Int,
    /// The disputed L2 transaction's compact CBOR. The tx-id is re-derived
    /// from this, never taken from the redeemer.
    compact_cbor: ByteArray,
    /// Its witness-set compact CBOR, checked against the compact structure's
    /// committed `witness_set_hash`.
    witness_set_compact_cbor: ByteArray,
    /// All-chunks-positional: element `k` is the reference-input index of
    /// chunk `k` (at most `max_tier3_chunk_count` under §8.3).
    chunk_ref_input_indices: List<Int>,
    /// Index of the transaction output carrying the new certificate.
    output_index: Int,
  }
  /// Burn. Cleanup is owner-discretionary (§8.7); the spend handler is what
  /// checks the owner's signature, so this branch only has to refuse to let a
  /// burn redeemer mint anything.
  Retire
}

// ---------------------------------------------------------------------------
// §8.4 the deterministic split rule
// ---------------------------------------------------------------------------

/// The only slice in this module. `bytearray.slice` clamps out-of-range
/// arguments — the §7.3 abort-never-clamp hazard — so the bound is checked
/// first and the read fails closed.
fn chunk_slice(bytes: ByteArray, offset: Int, length: Int) -> ByteArray {
  expect offset >= 0
  expect length > 0
  expect offset + length <= bytearray.length(bytes)
  bytearray.slice(bytes, offset, offset + length - 1)
}

/// §8.4's deterministic split: chunk `j` = bytes `[j·K, (j+1)·K)`, ragged last
/// chunk, minimum-necessary chunks.
///
/// Reproducible from the bytes alone — no length table, no publisher state, no
/// transaction context. That is the whole basis of §8.7's content addressing
/// and of healing: an unrelated party who obtains the same preimage produces
/// the same chunks, so re-publishing after a yank produces carriage that the
/// existing certificate still describes.
///
/// Defined for any preimage from one byte up to the §5.4 aggregate cap; the
/// tier-3 lower bound (`total_length > K`) is a *certificate* rule, not a
/// splitting rule, and is enforced where certificates are made and consumed.
pub fn split_field_preimage(preimage: ByteArray) -> List<ByteArray> {
  let total_length = bytearray.length(preimage)
  expect total_length > 0
  expect total_length <= max_transaction_aggregate_field_bytes
  split_from(preimage, 0, total_length)
}

fn split_from(
  preimage: ByteArray,
  offset: Int,
  total_length: Int,
) -> List<ByteArray> {
  let remaining = total_length - offset
  if remaining <= chunk_bytes_k {
    [chunk_slice(preimage, offset, remaining)]
  } else {
    [
      chunk_slice(preimage, offset, chunk_bytes_k),
      ..split_from(preimage, offset + chunk_bytes_k, total_length)
    ]
  }
}

/// The digest vector a certificate carries for `preimage`: `blake2b_256` of
/// each §8.4 chunk, in order.
pub fn field_preimage_chunk_digests(preimage: ByteArray) -> List<ByteArray> {
  list.map(split_field_preimage(preimage), blake2b_256)
}

/// The certificate a publisher of `preimage` should build — the producer twin
/// of `verify_field_preimage_certificate_v1`, derived from the bytes and the
/// `(tx_id, field_index)` binding alone.
///
/// `total_length > K` is the §8.4 tier boundary, enforced here as well as at
/// consumption so that a certificate for a preimage that fits tier 1 or tier 2
/// cannot be brought into existence at all. The tiering is a partition, not a
/// preference.
pub fn field_preimage_certificate_v1(
  owner: VerificationKeyHash,
  tx_id: ByteArray,
  field_index: Int,
  preimage: ByteArray,
) -> FieldPreimageCertificateV1 {
  let total_length = bytearray.length(preimage)
  expect total_length > chunk_bytes_k
  expect bytearray.length(owner) == 28
  // §8.6 datum bounds; field_count comes from the door's single definition.
  expect field_index >= 0
  expect field_index < field_count
  expect bytearray.length(tx_id) == 32
  FieldPreimageCertificateV1 {
    owner,
    tx_id,
    field_index,
    field_hash: field_commitment(preimage),
    total_length,
    chunk_digests: field_preimage_chunk_digests(preimage),
  }
}

// ---------------------------------------------------------------------------
// §2.5 positional hash extraction (internal by design — see the module note)
// ---------------------------------------------------------------------------

/// §2.5's field-index table, over structures the tx-id has just been re-derived
/// from. Private for the same reason the door's copy is: an expected hash may
/// only come from a committed structure in view (§4), and keeping the table
/// behind the predicate is how that is enforced rather than merely documented.
///
/// §2.4's transposition is live here — wire position 6 is *script* witnesses
/// and 7 is *address* witnesses, the opposite of the record declaration order —
/// so this module's test file drives 6 and 7 against each other in both
/// directions rather than trusting the reading:
/// `certification_rejects_the_address_preimage_under_field_six` and
/// `certification_rejects_the_script_preimage_under_field_seven`. A table that
/// transposed only one of the pair fails the first; one that transposed both
/// fails the second.
fn field_commitment_at(
  body: NativeTxBodyCompact,
  witness_set: NativeTxWitnessSetCompact,
  field_index: Int,
) -> ByteArray {
  when field_index is {
    0 -> body.spend_inputs_hash
    1 -> body.reference_inputs_hash
    2 -> body.outputs_hash
    3 -> body.required_observers_hash
    4 -> body.required_signers_hash
    5 -> body.mint_hash
    6 -> witness_set.script_tx_wits_hash
    7 -> witness_set.addr_tx_wits_hash
    8 -> witness_set.redeemer_tx_wits_hash
    _ -> fail @"field index outside 0..8"
  }
}

// ---------------------------------------------------------------------------
// §8.6 certification
// ---------------------------------------------------------------------------

/// §8.5: raw carriage is unauthenticated data published as a nothing-but-bytes
/// inline datum. Nothing here trusts provenance — the bytes are verified by
/// hash below, so wrong bytes simply fail and a chunk UTxO may sit at any
/// address, under any key, published by anyone.
pub fn raw_chunk_bytes(reference_inputs: List<Input>, index: Int) -> ByteArray {
  expect Some(input) = list.at(reference_inputs, index)
  expect InlineDatum(datum) = input.output.datum
  builtin.un_b_data(datum)
}

/// Everything §8.6 requires of a certificate before a token may exist for it.
///
/// The tx-id binding is checked before any carriage byte is looked at. The
/// witness set is required for every field, so there is one code path. The
/// chunks' shape, digests and concatenation are each required: the shape makes
/// them the §8.4 split, the digests serve single-chunk reads, and the
/// concatenation ties them to the committed field hash.
pub fn verify_field_preimage_certificate_v1(
  source_kind: Int,
  certificate: FieldPreimageCertificateV1,
  compact_cbor: ByteArray,
  witness_set_compact_cbor: ByteArray,
  chunks: List<ByteArray>,
) -> Bool {
  let FieldPreimageCertificateV1 { owner, tx_id, field_index, .. } = certificate
  let total_length = certificate.total_length
  let chunk_digests = certificate.chunk_digests
  let certified_field_hash = certificate.field_hash
  // The minter sets the min-Ada reclaim authority (§8.6) and nothing checks who
  // that is, but it has to be a spendable key hash or the output is dead.
  expect bytearray.length(owner) == 28

  // The binding (§8.6): the tx-id is re-derived, never accepted.
  // Not compact.verify_native_tx_proof_source_v1: that would add an unused
  // field_preimage_lengths_cbor to the frozen §8.6 redeemer.
  let verified = verify_tx_compact_cbor_v1(
    validation_source_kind_v1(source_kind),
    tx_id,
    compact_cbor,
  )
  let TxCompactView { body, witness_set_hash, .. } = verified.tx_compact
  expect blake2b_256(witness_set_compact_cbor) == witness_set_hash
  let witness_set = decode_native_tx_witness_set_compact(
    witness_set_compact_cbor,
  )
  let expected_hash = field_commitment_at(body, witness_set, field_index)
  // The chunk concatenation below is checked against this same hash.
  expect certified_field_hash == expected_hash

  // §8.4's tier boundary, enforced at both ends of the ladder.
  expect total_length > chunk_bytes_k
  expect total_length <= max_transaction_aggregate_field_bytes
  let chunk_count = list.length(chunk_digests)
  expect chunk_count == expected_chunk_count(total_length)
  expect list.length(chunks) == chunk_count
  expect chunk_shape_matches(chunks, total_length)
  expect list.map(chunks, blake2b_256) == chunk_digests

  field_commitment(concat_chunks(chunks)) == expected_hash
}

/// The §8.4 shape: every chunk but the last is exactly `K`, the last takes the
/// remainder. The caller's `total_length > K`, chunk-count and list-length
/// guards make the empty case unreachable and put the last remainder in (0, K].
fn chunk_shape_matches(chunks: List<ByteArray>, remaining: Int) -> Bool {
  when chunks is {
    [] -> False
    [last] -> bytearray.length(last) == remaining
    [chunk, ..rest] -> and {
        bytearray.length(chunk) == chunk_bytes_k,
        chunk_shape_matches(rest, remaining - chunk_bytes_k),
      }
  }
}

fn concat_chunks(chunks: List<ByteArray>) -> ByteArray {
  list.foldl(chunks, #"", fn(chunk, joined) { bytearray.concat(joined, chunk) })
}
