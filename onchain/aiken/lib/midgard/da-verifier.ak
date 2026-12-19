use aiken/builtin
use aiken/collection/pairs
use aiken/crypto.{ScriptHash}
use aiken/primitive/bytearray
use cardano/address.{Credential, Script}
use cardano/assets.{Lovelace}
use cardano/transaction.{Redeemer, ScriptPurpose, Withdraw}
use midgard/availability_challenge as availability
use midgard/common/utils
use midgard/ledger_state.{HeaderHash}

/// One entry of the ordered withdraw-zero redeemer verified by `state_queue_yields.commit`.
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

/// After the first proof, the deployment, geometry and reference inputs
/// are shared. Each header still signs its own full CommitmentV1.
pub type CommitteeContinuation {
  payload_byte_length: Int,
  tranche_descriptors: List<availability.TrancheDescriptorV1>,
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

/// Read the ordered per-node proofs from the deployment's unique zero
/// withdrawal. The queue checks each header and commitment while walking
/// the new outputs. The verifier authenticates the backend-specific proofs.
pub fn require_da_verifier_withdraw(
  withdrawals: Pairs<Credential, Lovelace>,
  redeemers: Pairs<ScriptPurpose, Redeemer>,
  da_verifier_script_hash: ScriptHash,
) -> List<DaVerifierRedeemer> {
  expect
    pairs.get_first(withdrawals, Script(da_verifier_script_hash)) == Some(0)
  expect proofs: List<DaVerifierRedeemer> = utils.get_unique_withdraw_redeemer(
    redeemers,
    da_verifier_script_hash,
  )
  proofs
}

const sample_verifier_hash: ScriptHash =
  #"abababababababababababababababababababababababababababab"

const sample_other_hash: ScriptHash =
  #"cdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcd"

const sample_header_hash: HeaderHash =
  #"11111111111111111111111111111111111111111111111111111111"

const sample_commitment: ByteArray =
  #"0000000000000001aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

fn sample_withdrawal(credential: Credential, amount: Int) -> Bool {
  let entry = DaVerifierRedeemer {
    header_hash: sample_header_hash,
    da_commitment: sample_commitment,
    proof: 0,
  }
  let redeemer: Data = [entry]
  require_da_verifier_withdraw(
    [Pair(credential, amount)],
    [Pair(Withdraw(credential), redeemer)],
    sample_verifier_hash,
  ) == [entry]
}

test da_verifier_withdraw_accepts_exact_binding() {
  sample_withdrawal(Script(sample_verifier_hash), 0)
}

test da_verifier_withdraw_rejects_script_substitution() fail {
  sample_withdrawal(Script(sample_other_hash), 0)
}

test da_verifier_withdraw_rejects_nonzero_withdrawal() fail {
  sample_withdrawal(Script(sample_verifier_hash), 1)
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
