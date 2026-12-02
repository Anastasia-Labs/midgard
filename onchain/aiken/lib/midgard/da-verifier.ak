use aiken/builtin
use aiken/collection/list
use aiken/crypto.{ScriptHash}
use aiken/primitive/bytearray
use cardano/address.{Credential, Script}
use cardano/assets.{Lovelace}
use cardano/transaction.{Redeemer, ScriptPurpose, Withdraw}
use midgard/availability_challenge as availability
use midgard/common/utils
use midgard/ledger_state.{HeaderHash}

/// Shared withdraw-zero redeemer envelope verified by `state_queue_yields.commit`.
/// Every DA backend supplies its own `da_verifier` script parameterized into
/// `state_queue_yields.commit`. The commit yield pins `header_hash` and
/// `da_commitment` to the newly appended `StateQueueNode`, keeping the validator
/// parameter DAG strictly acyclic while letting each DA scheme carry arbitrary
/// proof material in `proof`.
pub type DaVerifierRedeemer {
  header_hash: HeaderHash,
  da_commitment: ByteArray,
  proof: Data,
}

/// Proof payload carried inside `DaVerifierRedeemer.proof` for the bonded DA
/// committee scheme (`committee-v1`).
pub type CommitteeDaProof {
  availability_commitment: availability.CommitmentV1,
  da_params_ref_input_index: Int,
  pool_ref_input_index: Int,
  /// Packed `1-byte signer_index || 64-byte Ed25519 signature` witnesses in
  /// strictly ascending signer-index order over `attestation_message_v1`.
  signatures: ByteArray,
}

/// Canonical byte length of a Celestia DA commitment:
/// `celestia_height (8B big-endian unsigned) || share_commitment (32B)`.
pub const celestia_commitment_byte_length: Int = 40

/// Phase-1 structural predicate for a Celestia DA commitment:
/// 40 bytes total with a strictly positive 8-byte big-endian block height.
pub fn celestia_commitment_is_valid(da_commitment: ByteArray) -> Bool {
  if bytearray.length(da_commitment) != celestia_commitment_byte_length {
    False
  } else {
    let height = builtin.bytearray_to_integer(
      True,
      builtin.slice_bytearray(0, 8, da_commitment),
    )
    height > 0
  }
}

/// Fail-closed withdraw-zero handshake from `state_queue_yields.commit` to the
/// deployment-parameterized `da_verifier` rewarding validator.
///
/// Enforces:
/// 1. `Pair(Script(da_verifier_script_hash), 0)` is present in `tx.withdrawals`.
/// 2. The unique `Withdraw(Script(da_verifier_script_hash))` redeemer decodes
///    as `DaVerifierRedeemer`.
/// 3. Both `header_hash` and `da_commitment` match the committed block node.
pub fn require_da_verifier_withdraw(
  withdrawals: Pairs<Credential, Lovelace>,
  redeemers: Pairs<ScriptPurpose, Redeemer>,
  da_verifier_script_hash: ScriptHash,
  expected_header_hash: HeaderHash,
  expected_da_commitment: ByteArray,
) -> Bool {
  expect [Pair(_, amount)] = withdrawals
    |> list.filter(
        fn(entry) {
          when entry.1st is {
            Script(candidate_hash) -> candidate_hash == da_verifier_script_hash
            _ -> False
          }
        },
      )
  expect amount == 0
  let redeemer_data = utils.get_unique_withdraw_redeemer(
    redeemers,
    da_verifier_script_hash,
  )
  expect
      DaVerifierRedeemer { header_hash, da_commitment, .. }: DaVerifierRedeemer
    = redeemer_data
  and {
    header_hash == expected_header_hash,
    da_commitment == expected_da_commitment,
  }
}

const sample_verifier_hash: ScriptHash =
  #"abababababababababababababababababababababababababababab"

const sample_other_hash: ScriptHash =
  #"cdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcd"

const sample_header_hash: HeaderHash =
  #"11111111111111111111111111111111111111111111111111111111"

const sample_commitment: ByteArray =
  #"0000000000000001aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

fn sample_redeemer(
  header_hash: HeaderHash,
  da_commitment: ByteArray,
) -> Redeemer {
  let empty_proof: Data = 0
  let r: Data = DaVerifierRedeemer {
    header_hash,
    da_commitment,
    proof: empty_proof,
  }
  r
}

test da_verifier_withdraw_accepts_exact_binding() {
  require_da_verifier_withdraw(
    [Pair(Script(sample_verifier_hash), 0)],
    [
      Pair(
        Withdraw(Script(sample_verifier_hash)),
        sample_redeemer(sample_header_hash, sample_commitment),
      ),
    ],
    sample_verifier_hash,
    sample_header_hash,
    sample_commitment,
  )
}

test da_verifier_withdraw_rejects_script_substitution() fail {
  require_da_verifier_withdraw(
    [Pair(Script(sample_other_hash), 0)],
    [
      Pair(
        Withdraw(Script(sample_other_hash)),
        sample_redeemer(sample_header_hash, sample_commitment),
      ),
    ],
    sample_verifier_hash,
    sample_header_hash,
    sample_commitment,
  )
}

test da_verifier_withdraw_rejects_nonzero_withdrawal() fail {
  require_da_verifier_withdraw(
    [Pair(Script(sample_verifier_hash), 1)],
    [
      Pair(
        Withdraw(Script(sample_verifier_hash)),
        sample_redeemer(sample_header_hash, sample_commitment),
      ),
    ],
    sample_verifier_hash,
    sample_header_hash,
    sample_commitment,
  )
}

test da_verifier_withdraw_rejects_header_mismatch() {
  !require_da_verifier_withdraw(
    [Pair(Script(sample_verifier_hash), 0)],
    [
      Pair(
        Withdraw(Script(sample_verifier_hash)),
        sample_redeemer(
          #"22222222222222222222222222222222222222222222222222222222",
          sample_commitment,
        ),
      ),
    ],
    sample_verifier_hash,
    sample_header_hash,
    sample_commitment,
  )
}

test da_verifier_withdraw_rejects_commitment_mismatch() {
  !require_da_verifier_withdraw(
    [Pair(Script(sample_verifier_hash), 0)],
    [
      Pair(
        Withdraw(Script(sample_verifier_hash)),
        sample_redeemer(
          sample_header_hash,
          #"0000000000000002aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
        ),
      ),
    ],
    sample_verifier_hash,
    sample_header_hash,
    sample_commitment,
  )
}

test celestia_commitment_accepts_40b_positive_height() {
  celestia_commitment_is_valid(sample_commitment)
}

test celestia_commitment_rejects_zero_height() {
  !celestia_commitment_is_valid(
    #"0000000000000000aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
  )
}

test celestia_commitment_rejects_wrong_length() {
  !celestia_commitment_is_valid(#"0000000000000001")
}
