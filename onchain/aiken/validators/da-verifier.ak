use aiken/builtin
use aiken/collection/list
use aiken/crypto.{VerificationKeyHash, blake2b_256, verify_ed25519_signature}
use aiken/primitive/bytearray
use cardano/address.{Credential, Script}
use cardano/assets.{PolicyId}
use cardano/transaction.{
  InlineDatum, Input, Output, OutputReference, Transaction, placeholder,
}
use midgard/availability_challenge as availability
use midgard/common/utils
use midgard/da_attestation_types.{
  DaParamsDatum, da_params_asset_name, signature_byte_count,
  signature_witness_byte_count, verification_key_byte_count,
}
use midgard/da_bond_pool
use midgard/da_params.{get_da_params}
use midgard/da_verifier.{
  CommitteeContinuation, CommitteeDaProof, DaVerifierRedeemer,
  celestia_commitment_is_valid,
}

fn bytearray_slice(bytes: ByteArray, offset: Int, byte_count: Int) -> ByteArray {
  builtin.slice_bytearray(offset, byte_count, bytes)
}

/// Verify strictly-ascending indexed 65-byte Ed25519 witnesses over `message`
/// against the packed 32-byte committee verification keys.
///
/// Neither the witness count nor the signer index is bounded here: the
/// Plutus `verifyEd25519Signature` builtin accepts only a 32-byte key and a
/// 64-byte signature. A signer index at or past the committee size slices
/// fewer than 32 key bytes, and a trailing witness shorter than 65 bytes
/// slices fewer than 64 signature bytes, so either is refused by the
/// `expect verify_ed25519_signature(..)` below.
fn verify_strictly_ascending_signatures(
  signatures: ByteArray,
  message: ByteArray,
  committee_signers: ByteArray,
  min_signer_index: Int,
  signature_cursor: Int,
  signatures_len: Int,
) -> Bool {
  if signature_cursor == signatures_len {
    True
  } else {
    let signer_index = bytearray.at(signatures, signature_cursor)
    expect signer_index >= min_signer_index
    let verification_key = bytearray_slice(
      committee_signers,
      signer_index * verification_key_byte_count,
      verification_key_byte_count,
    )
    let signature = bytearray_slice(
      signatures,
      signature_cursor + 1,
      signature_byte_count,
    )
    expect verify_ed25519_signature(verification_key, message, signature)
    verify_strictly_ascending_signatures(
      signatures,
      message,
      committee_signers,
      signer_index + 1,
      signature_cursor + signature_witness_byte_count,
      signatures_len,
    )
  }
}

fn validate_bonded_da_pool_reference(
  reference_inputs: List<Input>,
  da_bond_pool_policy_id: PolicyId,
  pool_ref_input_index: Int,
  availability_parameters: availability.ParametersV1,
) -> Bool {
  let (pool_datum, pool_lovelace) = da_bond_pool.get_authentic_pool(
    reference_inputs,
    da_bond_pool_policy_id,
    pool_ref_input_index,
  )
  expect pool_datum == da_bond_pool.Bonded
  let backing = da_bond_pool.lovelace_backing(
    pool_lovelace,
    availability_parameters,
  )
  backing >= availability_parameters.da_bond_lovelace
}

fn verify_attestation(
  commitment: availability.CommitmentV1,
  expected_hash: ByteArray,
  signatures: ByteArray,
  params: DaParamsDatum,
  parameters: availability.ParametersV1,
) -> Bool {
  expect availability.commitment_is_canonical_v1(commitment, parameters)
  expect availability.commitment_hash_v1(commitment) == expected_hash
  let size = bytearray.length(signatures)
  expect size >= params.da_threshold * signature_witness_byte_count
  verify_strictly_ascending_signatures(
    signatures,
    availability.attestation_message_v1(commitment),
    params.committee,
    0,
    0,
    size,
  )
}

/// Single-transaction committee DA verifier (`committee-v1`).
/// Invoked as a withdraw-zero credential by `state_queue_yields.commit`.
/// Verifies canonical `CommitmentV1`, pins `commitment_hash_v1(commitment)` to
/// `redeemer.da_commitment`, verifies `>= da_threshold` strictly-ascending
/// packed 65-byte Ed25519 committee witnesses against governed `DaParamsDatum`,
/// and checks that the pooled DA bond is `Bonded` with at least `da_bond_lovelace`
/// backing.
validator committee(
  da_params_policy_id: PolicyId,
  hub_oracle_policy_id: PolicyId,
  da_bond_pool_policy_id: PolicyId,
  availability_parameters: availability.ParametersV1,
) {
  withdraw(
    proofs: List<DaVerifierRedeemer>,
    _credential: Credential,
    tx: Transaction,
  ) {
    expect [first, ..rest] = proofs
    expect
        CommitteeDaProof {
          availability_commitment: base,
          da_params_ref_input_index,
          pool_ref_input_index,
          signatures,
        }: CommitteeDaProof
      = first.proof
    expect base.deployment_identity == hub_oracle_policy_id
    expect base.header_hash == first.header_hash
    let params = get_da_params(
      tx.reference_inputs,
      da_params_policy_id,
      da_params_ref_input_index,
    )
    expect
      verify_attestation(
        base,
        first.da_commitment,
        signatures,
        params,
        availability_parameters,
      )
    validate_bonded_da_pool_reference(
      tx.reference_inputs,
      da_bond_pool_policy_id,
      pool_ref_input_index,
      availability_parameters,
    ) && list.all(
      rest,
      fn(entry) {
        expect child: CommitteeContinuation = entry.proof
        let commitment = availability.CommitmentV1 {
          ..base,
          header_hash: entry.header_hash,
          payload_byte_length: child.payload_byte_length,
          tranche_descriptors: child.tranche_descriptors,
        }
        verify_attestation(
          commitment,
          entry.da_commitment,
          child.signatures,
          params,
          availability_parameters,
        )
      },
    )
  }

  else(_) {
    fail
  }
}

/// Phase-1 Celestia DA verifier (`celestia-v1`).
/// Invoked as a withdraw-zero credential by `state_queue_yields.commit`.
/// Verifies 28-byte header hash, 40-byte `celestia_height (8B BE > 0) ||
/// share_commitment (32B)`, and that `celestia_authority` signed the commit
/// transaction (`tx.extra_signatories`). Phase-2 Blobstream/ZK verification
/// replaces this validator at deployment parameterization time with zero
/// state-queue changes.
validator celestia(celestia_authority: VerificationKeyHash) {
  withdraw(
    proofs: List<DaVerifierRedeemer>,
    _credential: Credential,
    tx: Transaction,
  ) {
    and {
      proofs != [],
      celestia_authority |> utils.has_signed(tx.extra_signatories),
      list.all(
        proofs,
        fn(redeemer) {
          bytearray.length(redeemer.header_hash) == 28 && celestia_commitment_is_valid(
            redeemer.da_commitment,
          )
        },
      ),
    }
  }

  else(_) {
    fail
  }
}

const test_cred =
  Script(#"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")

const sample_celestia_authority: VerificationKeyHash =
  #"cccccccccccccccccccccccccccccccccccccccccccccccccccccccc"

const other_celestia_authority: VerificationKeyHash =
  #"dddddddddddddddddddddddddddddddddddddddddddddddddddddddd"

fn celestia_tx_with_signers(
  extra_signatories: List<VerificationKeyHash>,
) -> Transaction {
  Transaction { ..placeholder, extra_signatories }
}

test celestia_verifier_accepts_valid_40b_commitment_signed_by_authority() {
  let empty_proof: Data = 0
  celestia.withdraw(
    sample_celestia_authority,
    [
      DaVerifierRedeemer {
        header_hash: #"11111111111111111111111111111111111111111111111111111111",
        da_commitment: #"0000000000000042bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
        proof: empty_proof,
      },
    ],
    test_cred,
    celestia_tx_with_signers([sample_celestia_authority]),
  )
}

test celestia_verifier_rejects_missing_authority_signer() {
  let empty_proof: Data = 0
  !celestia.withdraw(
    sample_celestia_authority,
    [
      DaVerifierRedeemer {
        header_hash: #"11111111111111111111111111111111111111111111111111111111",
        da_commitment: #"0000000000000042bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
        proof: empty_proof,
      },
    ],
    test_cred,
    placeholder,
  )
}

test celestia_verifier_rejects_wrong_authority_signer() {
  let empty_proof: Data = 0
  !celestia.withdraw(
    sample_celestia_authority,
    [
      DaVerifierRedeemer {
        header_hash: #"11111111111111111111111111111111111111111111111111111111",
        da_commitment: #"0000000000000042bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
        proof: empty_proof,
      },
    ],
    test_cred,
    celestia_tx_with_signers([other_celestia_authority]),
  )
}

test celestia_verifier_rejects_zero_height() {
  let empty_proof: Data = 0
  !celestia.withdraw(
    sample_celestia_authority,
    [
      DaVerifierRedeemer {
        header_hash: #"11111111111111111111111111111111111111111111111111111111",
        da_commitment: #"0000000000000000bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
        proof: empty_proof,
      },
    ],
    test_cred,
    celestia_tx_with_signers([sample_celestia_authority]),
  )
}

test celestia_verifier_rejects_short_commitment() {
  let empty_proof: Data = 0
  !celestia.withdraw(
    sample_celestia_authority,
    [
      DaVerifierRedeemer {
        header_hash: #"11111111111111111111111111111111111111111111111111111111",
        da_commitment: #"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
        proof: empty_proof,
      },
    ],
    test_cred,
    celestia_tx_with_signers([sample_celestia_authority]),
  )
}

test celestia_verifier_rejects_short_header_hash() {
  let empty_proof: Data = 0
  !celestia.withdraw(
    sample_celestia_authority,
    [
      DaVerifierRedeemer {
        header_hash: #"1111",
        da_commitment: #"0000000000000042bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
        proof: empty_proof,
      },
    ],
    test_cred,
    celestia_tx_with_signers([sample_celestia_authority]),
  )
}

const sample_ref: OutputReference =
  OutputReference {
    transaction_id: #"1234567890abcdef1234567890abcdef1234567890abcdef1234567890abcdef",
    output_index: 0,
  }

const sample_pool_policy: PolicyId =
  #"99999999999999999999999999999999999999999999999999999999"

fn sample_availability_params() -> availability.ParametersV1 {
  availability.ParametersV1 {
    response_geometry: availability.ResponseGeometryV1 {
      chunk_byte_length: 14_020,
      tranche_byte_length: 4_194_304,
      max_tranche_count: 16,
    },
    da_bond_lovelace: 100_000_000,
    challenger_bond_lovelace: 20_000_000_000,
    max_open_fee_lovelace: 1_500_000,
    max_publication_fee_lovelace: 1_500_000,
    max_settlement_fee_lovelace: 1_500_000,
    max_close_fee_lovelace: 1_500_000,
    max_timeout_fee_lovelace: 1_500_000,
    da_slash_penalty_lovelace: 25_000_000,
    da_bond_min_top_up_lovelace: 1_000_000,
    da_bond_pool_floor_lovelace: 5_000_000,
    challenge_record_lovelace: 27_000_000,
  }
}

// ---------------------------------------------------------------------------
// End-to-end `committee.withdraw` tests with real Ed25519 signatures
// ---------------------------------------------------------------------------

const sample_hub_policy: PolicyId =
  #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const sample_da_params_policy: PolicyId =
  #"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

const sample_header_hash: ByteArray =
  #"11111111111111111111111111111111111111111111111111111111"

// Three packed 32-byte Ed25519 verification keys (indices 0, 1, 2).
const sample_committee_keys: ByteArray =
  #"01c2cd431122d3fa696df45787cbe77304ef151820d4d01c30d03ac395fbf26603d7e0bc988c3790065da28bcf04a134559192f945aa8471751081b22fe81ce303f92b343957cd2d0185b176e0074a1b8e0bf8b383801cb5b22d71ad5f5a456a"

// Individual 65-byte witnesses (1B index || 64B Ed25519 signature over
// `availability.attestation_message_v1(sample_committee_commitment())`).
const sample_sig_0: ByteArray =
  #"00be0f31a7d3e0360413f38c7ad77294d36f34ab81cb61984e32ff74d025c7f22d5508eeabd5803831e936b31c3be37ae7512573c995b36e028a2cf9e9cda33b04"

const sample_sig_1: ByteArray =
  #"011c3eae5eb8ccad86c62dd419115e2c481545f14d3fe13de190a5a62533b23ae889deea891c5c7a0b22a859115f53b253d4f4fd7007ccf43ab679c94fcfacd30d"

const sample_sig_2: ByteArray =
  #"023c8e3098ec9c8825879081600ee17458bedfc5773696b8879f77dc8ff64b552b27cb00c2d5a956edb6be0a5c8c0f1403d6b01dff26849f7bc68575c819b67f0e"

fn sample_committee_availability_params() -> availability.ParametersV1 {
  availability.ParametersV1 {
    ..sample_availability_params(),
    response_geometry: availability.ResponseGeometryV1 {
      chunk_byte_length: 4_096,
      tranche_byte_length: 4 * 1024 * 1024,
      max_tranche_count: 16,
    },
    max_open_fee_lovelace: 1,
    max_publication_fee_lovelace: 1,
    max_settlement_fee_lovelace: 1,
    max_close_fee_lovelace: 1,
    max_timeout_fee_lovelace: 1,
  }
}

fn sample_committee_commitment() -> availability.CommitmentV1 {
  availability.CommitmentV1 {
    version: availability.commitment_version_v1,
    deployment_identity: sample_hub_policy,
    header_hash: sample_header_hash,
    payload_byte_length: 1,
    response_geometry: sample_committee_availability_params().response_geometry,
    tranche_descriptors: [
      availability.TrancheDescriptorV1 {
        tranche_index: 0,
        start_offset: 0,
        byte_length: 1,
        chunk_count: 1,
        chunk_commitment: #"acacacacacacacacacacacacacacacacacacacacacacacacacacacacacacacac",
        terminal_accumulator: #"abababababababababababababababababababababababababababababababab",
      },
    ],
  }
}

fn sample_da_params_input(threshold: Int) -> Input {
  let datum = DaParamsDatum {
    owners: [],
    update_threshold: 0,
    committee: sample_committee_keys,
    committee_signers_hash: blake2b_256(sample_committee_keys),
    da_threshold: threshold,
  }
  Input {
    output_reference: OutputReference { ..sample_ref, output_index: 0 },
    output: Output {
      address: address.from_script(sample_da_params_policy),
      value: assets.from_lovelace(2_000_000)
        |> assets.add(sample_da_params_policy, da_params_asset_name, 1),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn sample_pool_ref_input(
  datum: da_bond_pool.DaBondPoolDatum,
  lovelace: Int,
) -> Input {
  Input {
    output_reference: OutputReference { ..sample_ref, output_index: 1 },
    output: Output {
      address: address.from_script(sample_pool_policy),
      value: assets.from_lovelace(lovelace)
        |> assets.add(
            sample_pool_policy,
            da_bond_pool.da_bond_pool_asset_name,
            1,
          ),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn run_committee_withdraw(
  commitment: availability.CommitmentV1,
  da_commitment: ByteArray,
  signatures: ByteArray,
  threshold: Int,
  pool_datum: da_bond_pool.DaBondPoolDatum,
  pool_lovelace: Int,
) -> Bool {
  let proof: Data = CommitteeDaProof {
    availability_commitment: commitment,
    da_params_ref_input_index: 0,
    pool_ref_input_index: 1,
    signatures,
  }
  let redeemer = DaVerifierRedeemer {
    header_hash: sample_header_hash,
    da_commitment,
    proof,
  }
  let tx = Transaction {
    ..placeholder,
    reference_inputs: [
      sample_da_params_input(threshold),
      sample_pool_ref_input(pool_datum, pool_lovelace),
    ],
  }
  committee.withdraw(
    sample_da_params_policy,
    sample_hub_policy,
    sample_pool_policy,
    sample_committee_availability_params(),
    [redeemer],
    test_cred,
    tx,
  )
}

test committee_verifier_accepts_valid_quorum_of_two() {
  let commitment = sample_committee_commitment()
  let commitment_hash = availability.commitment_hash_v1(commitment)
  and {
    run_committee_withdraw(
      commitment,
      commitment_hash,
      bytearray.concat(sample_sig_0, sample_sig_1),
      2,
      da_bond_pool.Bonded,
      105_000_000,
    ),
    run_committee_withdraw(
      commitment,
      commitment_hash,
      bytearray.concat(sample_sig_0, sample_sig_2),
      2,
      da_bond_pool.Bonded,
      105_000_000,
    ),
  }
}

test committee_verifier_rejects_below_threshold() fail {
  let commitment = sample_committee_commitment()
  run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    sample_sig_0,
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

test committee_verifier_rejects_duplicate_signer_index() fail {
  let commitment = sample_committee_commitment()
  run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    bytearray.concat(sample_sig_0, sample_sig_0),
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

test committee_verifier_rejects_descending_signer_order() fail {
  let commitment = sample_committee_commitment()
  run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    bytearray.concat(sample_sig_1, sample_sig_0),
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

test committee_verifier_rejects_mismatched_da_commitment() fail {
  let commitment = sample_committee_commitment()
  run_committee_withdraw(
    commitment,
    #"0000000000000000000000000000000000000000000000000000000000000000",
    bytearray.concat(sample_sig_0, sample_sig_1),
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

test committee_verifier_rejects_wrong_deployment_identity() fail {
  let wrong_commitment = availability.CommitmentV1 {
    ..sample_committee_commitment(),
    deployment_identity: sample_da_params_policy,
  }
  run_committee_withdraw(
    wrong_commitment,
    availability.commitment_hash_v1(wrong_commitment),
    bytearray.concat(sample_sig_0, sample_sig_1),
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

test committee_verifier_rejects_withdrawing_bond_pool() fail {
  let commitment = sample_committee_commitment()
  run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    bytearray.concat(sample_sig_0, sample_sig_1),
    2,
    da_bond_pool.Withdrawing { unlock_at: 999_999 },
    105_000_000,
  )
}

test committee_verifier_rejects_underfunded_bond_pool() {
  let commitment = sample_committee_commitment()
  !run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    bytearray.concat(sample_sig_0, sample_sig_1),
    2,
    da_bond_pool.Bonded,
    104_999_999,
  )
}

test committee_verifier_rejects_forged_ed25519_signature() fail {
  let commitment = sample_committee_commitment()
  let forged_sig_1 = bytearray.concat(bytearray.take(sample_sig_1, 64), #"00")
  run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    bytearray.concat(sample_sig_0, forged_sig_1),
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

test committee_verifier_rejects_mismatched_header_hash() fail {
  let wrong_header_commitment = availability.CommitmentV1 {
    ..sample_committee_commitment(),
    header_hash: #"2222222222222222222222222222222222222222222222222222222222222222",
  }
  run_committee_withdraw(
    wrong_header_commitment,
    availability.commitment_hash_v1(wrong_header_commitment),
    bytearray.concat(sample_sig_0, sample_sig_1),
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

test committee_verifier_rejects_empty_signatures() fail {
  let commitment = sample_committee_commitment()
  run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    #"",
    1,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

/// Control: `committee_verifier_accepts_valid_quorum_of_two`. A valid first
/// witness then a second cut to 64 bytes: the length clears the threshold,
/// and the second signature slice is 63 bytes, which
/// `verify_ed25519_signature` refuses (it takes only 64-byte signatures).
test committee_verifier_rejects_truncated_signatures() fail {
  let commitment = sample_committee_commitment()
  run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    bytearray.concat(sample_sig_0, bytearray.take(sample_sig_1, 64)),
    1,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

/// Control: `committee_verifier_accepts_valid_quorum_of_two`. Two valid
/// witnesses and one stray signer byte: the empty signature slice after it
/// is refused by `verify_ed25519_signature`.
test committee_verifier_rejects_a_trailing_partial_witness() fail {
  let commitment = sample_committee_commitment()
  run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    bytearray.concat(bytearray.concat(sample_sig_0, sample_sig_1), #"02"),
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

/// Control: the `sample_sig_0 ++ sample_sig_2` case of
/// `committee_verifier_accepts_valid_quorum_of_two`; this witness set differs
/// from it only in the last index byte, 2 (the highest valid index) raised to
/// 3 (the committee size). Signer index 3 of a three-key committee slices an
/// empty verification key, which `verify_ed25519_signature` refuses (it takes
/// only 32-byte keys). No signature exists for a key that is not in the
/// committee, so the refused witness carries key 2's own signature.
test committee_verifier_rejects_out_of_range_signer_index() fail {
  let commitment = sample_committee_commitment()
  let out_of_range_sig = bytearray.concat(
    #"03",
    bytearray.drop(sample_sig_2, 1),
  )
  run_committee_withdraw(
    commitment,
    availability.commitment_hash_v1(commitment),
    bytearray.concat(sample_sig_0, out_of_range_sig),
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}

/// Control: `committee_verifier_accepts_valid_quorum_of_two`. A committee
/// whose packed keys end in a partial key: signing as the index of that
/// partial key slices 5 key bytes, refused by `verify_ed25519_signature`.
test committee_verifier_rejects_a_partial_committee_key() fail {
  let commitment = sample_committee_commitment()
  let partial_committee = bytearray.concat(
    bytearray.take(sample_committee_keys, 64),
    bytearray.take(bytearray.drop(sample_committee_keys, 64), 5),
  )
  let proof: Data = CommitteeDaProof {
    availability_commitment: commitment,
    da_params_ref_input_index: 0,
    pool_ref_input_index: 1,
    signatures: bytearray.concat(sample_sig_0, sample_sig_2),
  }
  let datum = DaParamsDatum {
    owners: [],
    update_threshold: 0,
    committee: partial_committee,
    committee_signers_hash: blake2b_256(partial_committee),
    da_threshold: 2,
  }
  let da_params_input = sample_da_params_input(2)
  let tx = Transaction {
    ..placeholder,
    reference_inputs: [
      Input {
        ..da_params_input,
        output: Output { ..da_params_input.output, datum: InlineDatum(datum) },
      },
      sample_pool_ref_input(da_bond_pool.Bonded, 105_000_000),
    ],
  }
  committee.withdraw(
    sample_da_params_policy,
    sample_hub_policy,
    sample_pool_policy,
    sample_committee_availability_params(),
    [
      DaVerifierRedeemer {
        header_hash: sample_header_hash,
        da_commitment: availability.commitment_hash_v1(commitment),
        proof,
      },
    ],
    test_cred,
    tx,
  )
}

test committee_verifier_rejects_non_canonical_commitment() fail {
  let non_canonical = availability.CommitmentV1 {
    ..sample_committee_commitment(),
    payload_byte_length: 0,
  }
  run_committee_withdraw(
    non_canonical,
    availability.commitment_hash_v1(non_canonical),
    bytearray.concat(sample_sig_0, sample_sig_1),
    2,
    da_bond_pool.Bonded,
    105_000_000,
  )
}
