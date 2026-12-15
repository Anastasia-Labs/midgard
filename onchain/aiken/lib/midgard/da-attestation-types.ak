use aiken/crypto.{VerificationKeyHash}
use cardano/assets.{AssetName}

pub const da_params_asset_name: AssetName = "MIDGARD_DA_PARAMS"

pub const verification_key_byte_count: Int = 32

pub const signature_byte_count: Int = 64

pub const signature_witness_byte_count: Int = 65

pub const max_indexed_signer_count: Int = 256

pub type DaParamsDatum {
  /// Sorted verification keys, packed as 32-byte chunks. Governance owners
  /// remain key hashes because updates use transaction extra signatories.
  committee: ByteArray,
  /// Hash of `committee`, validated by the DA params governor.
  committee_signers_hash: ByteArray,
  da_threshold: Int,
  owners: List<VerificationKeyHash>,
  update_threshold: Int,
}
