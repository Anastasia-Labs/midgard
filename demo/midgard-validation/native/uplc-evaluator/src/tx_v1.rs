//! Canonical Midgard V1 transaction & forced-transaction CBOR codec,
//! consensus bounds, field commitments, and script-integrity hash computation.

use std::sync::{Arc, OnceLock};

use ahash::AHashSet;

use crate::cbor::{
    cbor_head_len, decode_field_preimage, read_array_header, read_bytes, read_int, read_map_header,
    read_uint, skip_cbor_item, validate_canonical_plutus_data, write_cbor_array_header,
    write_cbor_bytes, write_cbor_int, write_cbor_map_header, write_cbor_uint,
    write_plutus_data_bytes, CborError,
};
use crate::hash::{blake2b_224, blake2b_256, blake2b_256_parts, EMPTY_NULL_ROOT};
use crate::native_script::{
    decode_versioned_script, parse_versioned_script_envelope, ScriptLanguage, VersionedScript,
    VersionedScriptError,
};
use crate::plutus_decode::{classify_stored_plutus_script, PlutusDecodeOutcome};
use crate::reject::{RejectCode, RejectSubject};

pub const MIDGARD_NATIVE_TX_VERSION: u64 = 1;
pub const MIDGARD_NATIVE_NETWORK_ID_NONE: u64 = 255;
pub const MIDGARD_POSIX_TIME_NONE: i128 = -1;

pub const MAX_TRANSACTION_AGGREGATE_FIELD_BYTES: usize = 32_768;
pub const MAX_TX_CANONICAL_CBOR_BYTES: usize = 295_041;
pub const MAX_LEDGER_OUTPUT_PREIMAGE_BYTES: usize = 16_384;
pub const MAX_OUTPUT_VALUE_CBOR_BYTES: usize = 5_000;
pub const MAX_COLLECTION_ITEM_COUNT: usize = 16_384;
pub const MAX_DISTINCT_ASSET_COUNT: usize = 16_384;
pub const DEFAULT_COINS_PER_UTXO_BYTE: u64 = 4_310;
pub const MIN_ADA_OUTPUT_OVERHEAD_BYTES: u64 = 160;
pub const MAX_TX_EXECUTION_MEM: u64 = 16_500_000;
pub const MAX_TX_EXECUTION_CPU: u64 = 10_000_000_000;

pub const MIDGARD_PROTECTED_ADDRESS_HEADER_MASK: u8 = 0x08;

/// Midgard redeemer wire tags (`MIDGARD_REDEEMER_PURPOSE_TAGS`).
pub const REDEEMER_TAG_SPEND: u8 = 0;
pub const REDEEMER_TAG_MINT: u8 = 1;
pub const REDEEMER_TAG_REWARD: u8 = 3;
pub const REDEEMER_TAG_RECEIVING: u8 = 6;

/// Exact 350-entry PV11 PlutusV3 canonical cost model view from
/// `demo/midgard-core/src/codec/script-language-views.ts`.
pub const PLUTUS_V3_CANONICAL_COST_MODEL_VIEW: [i64; 350] = [
    100788, 420, 1, 1, 1000, 173, 0, 1, 1000, 59957, 4, 1, 11183, 32, 201305, 8356, 4, 16000, 100,
    16000, 100, 16000, 100, 16000, 100, 16000, 100, 16000, 100, 100, 100, 16000, 100, 94375, 32,
    132994, 32, 61462, 4, 72010, 178, 0, 1, 22151, 32, 91189, 769, 4, 2, 85848, 123203, 7305, -900,
    1716, 960, 57, 85848, 0, 1, 1, 1000, 42921, 4, 2, 30623, 28755, 75, 1, 898148, 27279, 1, 51775,
    558, 1, 39184, 1000, 60594, 1, 141895, 32, 83150, 32, 15299, 32, 76049, 1, 13169, 4, 22100, 10,
    28999, 74, 1, 28999, 74, 1, 43285, 552, 1, 44749, 541, 1, 33852, 32, 68246, 32, 72362, 32,
    7243, 32, 7391, 32, 11546, 32, 85848, 123203, 7305, -900, 1716, 960, 57, 85848, 0, 1, 90434,
    519, 0, 1, 74433, 32, 85848, 123203, 7305, -900, 1716, 960, 57, 85848, 0, 1, 1, 85848, 123203,
    7305, -900, 1716, 960, 57, 85848, 0, 1, 955506, 213312, 0, 2, 270652, 22588, 4, 1457325, 64566,
    4, 20467, 1, 4, 0, 141992, 32, 100788, 420, 1, 1, 81663, 32, 59498, 32, 20142, 32, 24588, 32,
    20744, 32, 25933, 32, 24623, 32, 43053543, 10, 53384111, 14333, 10, 43574283, 26308, 10, 16000,
    100, 16000, 100, 962335, 18, 2780678, 6, 442008, 1, 52538055, 3756, 18, 267929, 18, 76433006,
    8868, 18, 52948122, 18, 1995836, 36, 3227919, 12, 901022, 1, 166917843, 4307, 36, 284546, 36,
    158221314, 26549, 36, 74698472, 36, 333849714, 1, 254006273, 72, 2174038, 72, 2261318, 64571,
    4, 207616, 8310, 4, 1293828, 28716, 63, 0, 1, 1006041, 43623, 251, 0, 1, 100181, 726, 719, 0,
    1, 100181, 726, 719, 0, 1, 100181, 726, 719, 0, 1, 107878, 680, 0, 1, 95336, 1, 281145, 18848,
    0, 1, 180194, 159, 1, 1, 158519, 8942, 0, 1, 159378, 8813, 0, 1, 107490, 3298, 1, 106057, 655,
    1, 1964219, 24520, 3, 607153, 231697, 53144, 0, 1, 116711, 1957, 4, 231883, 10, 1000, 24838, 7,
    1, 232010, 32, 321837444, 25087669, 18, 617887431, 67302824, 36, 356924, 18413, 45, 21, 219951,
    9444, 1, 1000, 172116, 183150, 6, 24, 21, 213283, 618401, 1998, 28258, 1, 1000, 38159, 2, 22,
    1000, 95933, 1, 1, 11, 1000, 277577, 12, 21,
];

fn canonical_cost_model_cbor() -> &'static [u8] {
    static CBOR: OnceLock<Vec<u8>> = OnceLock::new();
    CBOR.get_or_init(|| {
        let mut out = Vec::with_capacity(2048);
        write_cbor_array_header(&mut out, PLUTUS_V3_CANONICAL_COST_MODEL_VIEW.len());
        for &val in &PLUTUS_V3_CANONICAL_COST_MODEL_VIEW {
            write_cbor_int(&mut out, val as i128);
        }
        out
    })
}

/// Computes `computeScriptIntegrityHashForLanguages` identically to
/// `demo/midgard-core/src/codec/script-language-views.ts`.
pub fn compute_script_integrity_hash(
    redeemer_tx_wits_hash: &[u8; 32],
    has_plutus_v3: bool,
    has_midgard_v1: bool,
) -> [u8; 32] {
    if !has_plutus_v3 && !has_midgard_v1 {
        return EMPTY_NULL_ROOT;
    }
    let cm = canonical_cost_model_cbor();
    let map_len = (has_plutus_v3 as usize) + (has_midgard_v1 as usize);
    let mut buf = Vec::with_capacity(40 + map_len * (cm.len() + 2));
    buf.push(0x82); // array(2)
    write_cbor_bytes(&mut buf, redeemer_tx_wits_hash);
    write_cbor_map_header(&mut buf, map_len);
    // Language tags sorted ascending: PlutusV3 = 2, MidgardV1 = 0x80 (128).
    if has_plutus_v3 {
        write_cbor_uint(&mut buf, 2);
        buf.extend_from_slice(cm);
    }
    if has_midgard_v1 {
        write_cbor_uint(&mut buf, 0x80);
        buf.extend_from_slice(cm);
    }
    blake2b_256(&buf)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourceKind {
    Normal,
    Forced,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CredentialKind {
    PubKey,
    Script,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Credential {
    pub kind: CredentialKind,
    pub hash: [u8; 28],
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DecodedAddress {
    pub protected: bool,
    pub network_id: u8,
    pub payment: Credential,
    pub stake: Option<Credential>,
}

pub fn decode_midgard_address(bytes: &[u8]) -> Result<DecodedAddress, CborError> {
    if bytes.len() != 57 && bytes.len() != 29 {
        return Err(CborError::new(format!(
            "Midgard address must be 29 or 57 bytes, got {}",
            bytes.len()
        )));
    }
    let header = bytes[0];
    let protected = (header & MIDGARD_PROTECTED_ADDRESS_HEADER_MASK) != 0;
    let unprotected = header & !MIDGARD_PROTECTED_ADDRESS_HEADER_MASK;
    let addr_type = unprotected >> 4;
    let network_id = unprotected & 0x0f;

    let is_base = addr_type <= 3;
    let is_enterprise = addr_type == 6 || addr_type == 7;
    if !is_base && !is_enterprise {
        return Err(CborError::new(format!(
            "Unsupported Midgard address family {addr_type}"
        )));
    }
    if is_base && bytes.len() != 57 {
        return Err(CborError::new("Base Midgard address must be 57 bytes"));
    }
    if is_enterprise && bytes.len() != 29 {
        return Err(CborError::new(
            "Enterprise Midgard address must be 29 bytes",
        ));
    }

    let payment_kind = if addr_type == 1 || addr_type == 3 || addr_type == 7 {
        CredentialKind::Script
    } else {
        CredentialKind::PubKey
    };
    let mut payment_hash = [0u8; 28];
    payment_hash.copy_from_slice(&bytes[1..29]);

    let stake = if is_base {
        let stake_kind = if addr_type == 2 || addr_type == 3 {
            CredentialKind::Script
        } else {
            CredentialKind::PubKey
        };
        let mut stake_hash = [0u8; 28];
        stake_hash.copy_from_slice(&bytes[29..57]);
        Some(Credential {
            kind: stake_kind,
            hash: stake_hash,
        })
    } else {
        None
    };

    Ok(DecodedAddress {
        protected,
        network_id,
        payment: Credential {
            kind: payment_kind,
            hash: payment_hash,
        },
        stake,
    })
}

/// Multi-asset policy entry inside a `MidgardValue`, preserving canonical
/// plain-byte-sorted policy and asset-name order.
#[derive(Debug, Clone)]
pub struct ValuePolicyAssets<'a> {
    pub policy_id: [u8; 28],
    pub assets: Vec<(&'a [u8], u64)>,
}

#[derive(Debug, Clone)]
pub struct MidgardValue<'a> {
    pub lovelace: u64,
    pub policies: Vec<ValuePolicyAssets<'a>>,
}

impl MidgardValue<'_> {
    pub fn asset_count(&self) -> usize {
        self.policies.iter().map(|p| p.assets.len()).sum()
    }

    /// Exact byte length of `value` as a Cardano output carries it
    /// (`midgardCardanoValueCborLength` in `demo/midgard-core/src/codec/value.ts`).
    pub fn cardano_cbor_length(&self) -> usize {
        let coin_len = cbor_head_len(self.lovelace);
        if self.policies.is_empty() {
            return coin_len;
        }
        let mut len = cbor_head_len(2) + coin_len + cbor_head_len(self.policies.len() as u64);
        for policy in &self.policies {
            // policy_id is always 28 bytes (head len = 2)
            len += 2 + 28 + cbor_head_len(policy.assets.len() as u64);
            for (name, qty) in &policy.assets {
                len += cbor_head_len(name.len() as u64) + name.len() + cbor_head_len(*qty);
            }
        }
        len
    }
}

pub fn decode_midgard_value_at(
    bytes: &[u8],
    offset: usize,
) -> Result<(MidgardValue<'_>, usize), CborError> {
    let (arr_len, next) = read_array_header(bytes, offset, "value")?;
    if arr_len != 2 {
        return Err(CborError::new("Midgard value must be [coin, assets]"));
    }
    let (coin, next) = read_uint(bytes, next, "value.coin")?;
    let (policy_count, mut cursor) = read_map_header(bytes, next, "value.assets")?;
    if policy_count > bytes.len().saturating_sub(cursor) {
        return Err(CborError::new("value.assets policy count exceeds bytes"));
    }
    let mut policies = Vec::with_capacity(policy_count);
    let mut prev_policy: Option<[u8; 28]> = None;

    for _ in 0..policy_count {
        let (policy_slice, next) = read_bytes(bytes, cursor, "value.policy_id")?;
        cursor = next;
        let policy_id: [u8; 28] = policy_slice
            .try_into()
            .map_err(|_| CborError::new("Value policy id must be 28 bytes"))?;
        if let Some(prev) = prev_policy {
            if prev >= policy_id {
                return Err(CborError::new(
                    "Value policies must be strictly sorted by raw bytes",
                ));
            }
        }
        prev_policy = Some(policy_id);

        let (asset_count, next) = read_map_header(bytes, cursor, "value.assets.policy")?;
        cursor = next;
        if asset_count == 0 {
            return Err(CborError::new("Value policy asset map cannot be empty"));
        }
        if asset_count > bytes.len().saturating_sub(cursor) {
            return Err(CborError::new("value asset count exceeds bytes"));
        }
        let mut assets = Vec::with_capacity(asset_count);
        let mut prev_name: Option<&[u8]> = None;
        for _ in 0..asset_count {
            let (name_slice, next) = read_bytes(bytes, cursor, "value.asset_name")?;
            cursor = next;
            if name_slice.len() > 32 {
                return Err(CborError::new("Value asset name exceeds 32 bytes"));
            }
            if let Some(prev) = prev_name {
                if prev >= name_slice {
                    return Err(CborError::new(
                        "Value asset names must be strictly sorted by raw bytes",
                    ));
                }
            }
            prev_name = Some(name_slice);
            let (qty, next) = read_uint(bytes, cursor, "value.quantity")?;
            cursor = next;
            if qty == 0 {
                return Err(CborError::new("Value asset quantity cannot be zero"));
            }
            assets.push((name_slice, qty));
        }
        policies.push(ValuePolicyAssets { policy_id, assets });
    }

    Ok((
        MidgardValue {
            lovelace: coin,
            policies,
        },
        cursor,
    ))
}

/// Borrows its variable-length parts from the CBOR it was decoded from.
#[derive(Debug, Clone)]
pub struct DecodedOutput<'a> {
    pub raw_cbor: &'a [u8],
    pub address: DecodedAddress,
    pub value: MidgardValue<'a>,
    pub inline_datum_cbor: Option<&'a [u8]>,
    pub script_ref: Option<VersionedScript<'a>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ForcedOutputFaultClass {
    InvalidOutput,
    ReferenceScriptMalformed,
    ReferenceScriptNodeLimit,
    ReferenceScriptDepthLimit,
    PlutusScriptUndecodable { refusal_class: u8 },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ForcedOutputFault {
    pub item_index: usize,
    pub class: ForcedOutputFaultClass,
}

impl ForcedOutputFault {
    pub fn to_rejection(&self, tx_id: [u8; 32]) -> crate::reject::Rejection {
        let index = self.item_index as u64;
        let (code, subject, label) = match self.class {
            ForcedOutputFaultClass::InvalidOutput => (
                RejectCode::InvalidOutput,
                RejectSubject::OutputNonCanonical { index },
                "invalidOutput",
            ),
            ForcedOutputFaultClass::ReferenceScriptMalformed => (
                RejectCode::InvalidFieldType,
                RejectSubject::OutputReferenceScriptMalformed { index },
                "referenceScriptMalformed",
            ),
            ForcedOutputFaultClass::ReferenceScriptNodeLimit => (
                RejectCode::NativeScriptNodeCount,
                RejectSubject::OutputReferenceScriptNodeLimit { index },
                "referenceScriptNodeLimit",
            ),
            ForcedOutputFaultClass::ReferenceScriptDepthLimit => (
                RejectCode::NativeScriptDepth,
                RejectSubject::OutputReferenceScriptDepthLimit { index },
                "referenceScriptDepthLimit",
            ),
            ForcedOutputFaultClass::PlutusScriptUndecodable { refusal_class } => (
                RejectCode::ScriptProgramEncoding,
                RejectSubject::PlutusScriptUndecodable {
                    item_kind: 1,
                    index,
                    refusal_class: refusal_class as u64,
                },
                "plutusScriptUndecodable",
            ),
        };
        crate::reject::Rejection::new(
            tx_id,
            code,
            Some(format!("output[{index}] is faulty: {label}")),
            crate::reject::ConsensusPhase::ScriptSources,
            Some(subject),
        )
    }
}

/// Decodes a canonical Midgard transaction output CBOR.
/// Also classifies exact forced-output faults when decoding fails.
pub fn decode_midgard_tx_output(bytes: &[u8]) -> Result<DecodedOutput<'_>, ForcedOutputFaultClass> {
    let (map_len, mut cursor) =
        read_map_header(bytes, 0, "output").map_err(|_| ForcedOutputFaultClass::InvalidOutput)?;
    let mut address: Option<DecodedAddress> = None;
    let mut value: Option<MidgardValue<'_>> = None;
    let mut inline_datum_cbor: Option<&[u8]> = None;
    let mut script_ref_span: Option<(usize, usize)> = None;
    let mut prev_key: Option<u64> = None;

    for _ in 0..map_len {
        let (key, next) = read_uint(bytes, cursor, "output.key")
            .map_err(|_| ForcedOutputFaultClass::InvalidOutput)?;
        cursor = next;
        if let Some(pk) = prev_key {
            if key <= pk {
                return Err(ForcedOutputFaultClass::InvalidOutput);
            }
        }
        prev_key = Some(key);
        match key {
            0 => {
                let (addr_slice, next) = read_bytes(bytes, cursor, "output.address")
                    .map_err(|_| ForcedOutputFaultClass::InvalidOutput)?;
                cursor = next;
                address = Some(
                    decode_midgard_address(addr_slice)
                        .map_err(|_| ForcedOutputFaultClass::InvalidOutput)?,
                );
            }
            1 => {
                let (val, next) = decode_midgard_value_at(bytes, cursor)
                    .map_err(|_| ForcedOutputFaultClass::InvalidOutput)?;
                cursor = next;
                value = Some(val);
            }
            2 => {
                let (datum_slice, next) = read_bytes(bytes, cursor, "output.datum")
                    .map_err(|_| ForcedOutputFaultClass::InvalidOutput)?;
                cursor = next;
                validate_canonical_plutus_data(datum_slice)
                    .map_err(|_| ForcedOutputFaultClass::InvalidOutput)?;
                inline_datum_cbor = Some(datum_slice);
            }
            3 => {
                // Note: in `ledger-output-proof`, an invalid key-3 script ref
                // (even if not a well-formed CBOR item, or bad header, or bad native script)
                // is checked AFTER keys 0/1/2 and total framing. We inspect key 3 carefully.
                if let Ok((start, end)) = skip_cbor_item(bytes, cursor) {
                    cursor = end;
                    script_ref_span = Some((start, end));
                } else {
                    // Key 3 is the last possible key in the map; if it fails CBOR skip,
                    // determine whether key 3 itself is malformed reference script vs invalid output.
                    return Err(ForcedOutputFaultClass::InvalidOutput);
                }
            }
            _ => return Err(ForcedOutputFaultClass::InvalidOutput),
        }
    }

    if cursor != bytes.len() {
        return Err(ForcedOutputFaultClass::InvalidOutput);
    }
    let address = address.ok_or(ForcedOutputFaultClass::InvalidOutput)?;
    let value = value.ok_or(ForcedOutputFaultClass::InvalidOutput)?;

    let script_ref = if let Some((start, end)) = script_ref_span {
        let raw_script = &bytes[start..end];
        let decoded = decode_versioned_script(raw_script).map_err(|e| match e {
            VersionedScriptError::HeaderMalformed => ForcedOutputFaultClass::InvalidOutput,
            VersionedScriptError::NativeMalformed => {
                ForcedOutputFaultClass::ReferenceScriptMalformed
            }
            VersionedScriptError::NativeNodeLimit => {
                ForcedOutputFaultClass::ReferenceScriptNodeLimit
            }
            VersionedScriptError::NativeDepthLimit => {
                ForcedOutputFaultClass::ReferenceScriptDepthLimit
            }
        })?;
        Some(decoded)
    } else {
        None
    };

    Ok(DecodedOutput {
        raw_cbor: bytes,
        address,
        value,
        inline_datum_cbor,
        script_ref,
    })
}

/// Classifies one output item for forced-tx deferred fault handling, matching
/// `classifyMidgardForcedTxOutputItem` in `codec.locate-forced-tx-item-fault.ts`.
pub fn classify_forced_output_item(item_index: usize, bytes: &[u8]) -> Option<ForcedOutputFault> {
    match decode_midgard_tx_output(bytes) {
        Err(class) => Some(ForcedOutputFault { item_index, class }),
        Ok(decoded) => {
            if let Some(script_ref) = &decoded.script_ref {
                if script_ref.language != ScriptLanguage::NativeCardano {
                    if let PlutusDecodeOutcome::Refused { class, .. } =
                        classify_stored_plutus_script(
                            script_ref.language as u8,
                            script_ref.script_bytes,
                        )
                    {
                        return Some(ForcedOutputFault {
                            item_index,
                            class: ForcedOutputFaultClass::PlutusScriptUndecodable {
                                refusal_class: class,
                            },
                        });
                    }
                }
            }
            None
        }
    }
}

/// Encodes a canonical §5.3 38-byte outref: `82 58 20 <tx_id:32> 19 <idx_be16:2>`.
#[inline]
pub fn encode_outref_38(tx_id: &[u8; 32], output_index: u16) -> [u8; 38] {
    let mut out = [0u8; 38];
    out[0] = 0x82;
    out[1] = 0x58;
    out[2] = 0x20;
    out[3..35].copy_from_slice(tx_id);
    out[35] = 0x19;
    let idx = output_index.to_be_bytes();
    out[36] = idx[0];
    out[37] = idx[1];
    out
}

/// Validates and parses a §5.3 38-byte outref item.
#[inline]
pub fn decode_outref_38(item: &[u8]) -> Result<([u8; 38], [u8; 32], u16), CborError> {
    if item.len() != 38 || item[0] != 0x82 || item[1] != 0x58 || item[2] != 0x20 || item[35] != 0x19
    {
        return Err(CborError::new(
            "§5.3 spend/reference input item is malformed",
        ));
    }
    let mut raw = [0u8; 38];
    raw.copy_from_slice(item);
    let mut tx_id = [0u8; 32];
    tx_id.copy_from_slice(&item[3..35]);
    let index = u16::from_be_bytes([item[36], item[37]]);
    Ok((raw, tx_id, index))
}

/// Raw canonical V1 transaction envelope slices (zero-copy over input `tx_cbor`).
pub struct RawEnvelope<'a> {
    #[allow(dead_code)]
    pub source_kind: SourceKind,
    pub validity: Option<u64>, // Some(0 = TxIsValid | 1 = TxIsInvalid) for Normal; None for Forced
    pub fields: [&'a [u8]; 9], // §2.5 order: 0 spend, 1 ref, 2 outputs, 3 observers, 4 signers, 5 mint, 6 scripts, 7 addrs, 8 redeemers
    pub fee: u64,
    pub validity_interval_start: Option<u64>,
    pub validity_interval_end: Option<u64>,
    pub script_integrity_hash: [u8; 32],
    pub auxiliary_data_hash: [u8; 32],
    pub network_id_raw: u64, // 0, 1, or 255
    pub tx_id: [u8; 32],
    pub field_hashes: [[u8; 32]; 9],
    pub witness_set_compact_cbor: Vec<u8>,
    pub compact_cbor: Vec<u8>,
}

impl<'a> RawEnvelope<'a> {
    pub fn network_id(&self) -> Option<u64> {
        if self.network_id_raw == MIDGARD_NATIVE_NETWORK_ID_NONE {
            None
        } else {
            Some(self.network_id_raw)
        }
    }

    /// Encodes `L2TransactionSourceV1` (Plutus Data Constr 0 [tx_id, Constr 0 [compact, ws_compact, field_lengths]])
    /// matching `encodeValidatedTransactionRootValue` in `block-replay.encoding.ts` bit-for-bit.
    pub fn encode_l2_source_value(&self) -> Vec<u8> {
        let mut lengths_cbor = Vec::with_capacity(28);
        write_cbor_array_header(&mut lengths_cbor, 9);
        for field in &self.fields {
            write_cbor_uint(&mut lengths_cbor, field.len() as u64);
        }
        let mut out = Vec::with_capacity(
            64 + self.compact_cbor.len() + self.witness_set_compact_cbor.len() + lengths_cbor.len(),
        );
        // Constr 0 [ tx_id, Constr 0 [ compact_cbor, witness_set_compact_cbor, field_lengths_cbor ] ]
        out.extend_from_slice(&[0xd8, 0x79, 0x9f]);
        write_plutus_data_bytes(&mut out, &self.tx_id);
        out.extend_from_slice(&[0xd8, 0x79, 0x9f]);
        write_plutus_data_bytes(&mut out, &self.compact_cbor);
        write_plutus_data_bytes(&mut out, &self.witness_set_compact_cbor);
        write_plutus_data_bytes(&mut out, &lengths_cbor);
        out.extend_from_slice(&[0xff, 0xff]);
        out
    }
}

fn read_validity_bound(
    bytes: &[u8],
    offset: usize,
    label: &str,
) -> Result<(Option<u64>, usize), CborError> {
    let (val, next) = read_int(bytes, offset, label)?;
    if val == MIDGARD_POSIX_TIME_NONE {
        Ok((None, next))
    } else if val >= 0 {
        Ok((Some(val as u64), next))
    } else {
        Err(CborError::new(format!(
            "{label} must be -1 or a nonnegative slot"
        )))
    }
}

fn read_hash32(bytes: &[u8], offset: usize, label: &str) -> Result<([u8; 32], usize), CborError> {
    let (slice, next) = read_bytes(bytes, offset, label)?;
    let arr: [u8; 32] = slice
        .try_into()
        .map_err(|_| CborError::new(format!("{label} must be 32 bytes")))?;
    Ok((arr, next))
}

/// Decodes the outer canonical envelope `[1, body(12), ws(3), validity?]` and
/// derives all 9 field hashes, `compact_cbor`, `witness_set_compact_cbor`, and `tx_id`.
/// Inner field byte strings remain unparsed here (matching `decodeMidgard*CanonicalEnvelopeForFaultEvidence`).
pub fn decode_raw_envelope(
    tx_cbor: &[u8],
    source_kind: SourceKind,
) -> Result<RawEnvelope<'_>, CborError> {
    let expected_top = match source_kind {
        SourceKind::Normal => 4,
        SourceKind::Forced => 3,
    };
    let (top_len, mut cursor) = read_array_header(tx_cbor, 0, "transaction")?;
    if top_len != expected_top {
        return Err(CborError::new(format!(
            "transaction must have {expected_top} elements, got {top_len}"
        )));
    }
    let (version, next) = read_uint(tx_cbor, cursor, "transaction.version")?;
    if version != MIDGARD_NATIVE_TX_VERSION {
        return Err(CborError::new(format!(
            "transaction.version must equal 1, got {version}"
        )));
    }
    cursor = next;

    // Body: 12-element array
    let (body_len, next) = read_array_header(tx_cbor, cursor, "transaction.body")?;
    if body_len != 12 {
        return Err(CborError::new(format!(
            "transaction.body must have 12 elements, got {body_len}"
        )));
    }
    cursor = next;

    let (spend_inputs, next) = read_bytes(tx_cbor, cursor, "body[0]")?;
    let (ref_inputs, next) = read_bytes(tx_cbor, next, "body[1]")?;
    let (outputs, next) = read_bytes(tx_cbor, next, "body[2]")?;
    let (fee, next) = read_uint(tx_cbor, next, "body[3]")?;
    let (val_start, next) = read_validity_bound(tx_cbor, next, "body[4]")?;
    let (val_end, next) = read_validity_bound(tx_cbor, next, "body[5]")?;
    let (req_observers, next) = read_bytes(tx_cbor, next, "body[6]")?;
    let (req_signers, next) = read_bytes(tx_cbor, next, "body[7]")?;
    let (mint, next) = read_bytes(tx_cbor, next, "body[8]")?;
    let (script_integrity_hash, next) = read_hash32(tx_cbor, next, "body[9]")?;
    let (auxiliary_data_hash, next) = read_hash32(tx_cbor, next, "body[10]")?;
    let (network_id_raw, next) = read_uint(tx_cbor, next, "body[11]")?;
    if network_id_raw != 0
        && network_id_raw != 1
        && network_id_raw != MIDGARD_NATIVE_NETWORK_ID_NONE
    {
        return Err(CborError::new(format!(
            "body[11] network_id must be 0, 1, or 255, got {network_id_raw}"
        )));
    }
    cursor = next;

    // Witness set: 3-element array [addr_tx_wits, script_tx_wits, redeemer_tx_wits]
    let (ws_len, next) = read_array_header(tx_cbor, cursor, "transaction.witness_set")?;
    if ws_len != 3 {
        return Err(CborError::new(format!(
            "transaction.witness_set must have 3 elements, got {ws_len}"
        )));
    }
    let (addr_wits, next) = read_bytes(tx_cbor, next, "ws[0]")?;
    let (script_wits, next) = read_bytes(tx_cbor, next, "ws[1]")?;
    let (redeemer_wits, next) = read_bytes(tx_cbor, next, "ws[2]")?;
    cursor = next;

    let validity = if source_kind == SourceKind::Normal {
        let (v, next) = read_uint(tx_cbor, cursor, "transaction.validity")?;
        if v != 0 && v != 1 {
            return Err(CborError::new(format!(
                "Unsupported transaction validity code {v}"
            )));
        }
        cursor = next;
        Some(v)
    } else {
        None
    };

    if cursor != tx_cbor.len() {
        return Err(CborError::new("Trailing bytes after transaction CBOR"));
    }

    // §2.5 field order: 0 spend, 1 ref, 2 outputs, 3 observers, 4 signers, 5 mint, 6 scripts, 7 addrs, 8 redeemers
    let fields = [
        spend_inputs,
        ref_inputs,
        outputs,
        req_observers,
        req_signers,
        mint,
        script_wits,
        addr_wits,
        redeemer_wits,
    ];
    let field_hashes = [
        blake2b_256(fields[0]),
        blake2b_256(fields[1]),
        blake2b_256(fields[2]),
        blake2b_256(fields[3]),
        blake2b_256(fields[4]),
        blake2b_256(fields[5]),
        blake2b_256(fields[6]),
        blake2b_256(fields[7]),
        blake2b_256(fields[8]),
    ];

    // Compact witness set CBOR: [addr_hash, script_hash, redeemer_hash]
    let mut witness_set_compact_cbor = Vec::with_capacity(1 + 3 * 34);
    witness_set_compact_cbor.push(0x83);
    write_cbor_bytes(&mut witness_set_compact_cbor, &field_hashes[7]);
    write_cbor_bytes(&mut witness_set_compact_cbor, &field_hashes[6]);
    write_cbor_bytes(&mut witness_set_compact_cbor, &field_hashes[8]);
    let ws_hash = blake2b_256(&witness_set_compact_cbor);

    // Compact body CBOR: 12-element array
    let mut body_compact_cbor = Vec::with_capacity(1 + 8 * 34 + 32);
    body_compact_cbor.push(0x8c);
    write_cbor_bytes(&mut body_compact_cbor, &field_hashes[0]);
    write_cbor_bytes(&mut body_compact_cbor, &field_hashes[1]);
    write_cbor_bytes(&mut body_compact_cbor, &field_hashes[2]);
    write_cbor_uint(&mut body_compact_cbor, fee);
    match val_start {
        None => write_cbor_int(&mut body_compact_cbor, -1),
        Some(s) => write_cbor_uint(&mut body_compact_cbor, s),
    }
    match val_end {
        None => write_cbor_int(&mut body_compact_cbor, -1),
        Some(e) => write_cbor_uint(&mut body_compact_cbor, e),
    }
    write_cbor_bytes(&mut body_compact_cbor, &field_hashes[3]);
    write_cbor_bytes(&mut body_compact_cbor, &field_hashes[4]);
    write_cbor_bytes(&mut body_compact_cbor, &field_hashes[5]);
    write_cbor_bytes(&mut body_compact_cbor, &script_integrity_hash);
    write_cbor_bytes(&mut body_compact_cbor, &auxiliary_data_hash);
    write_cbor_uint(&mut body_compact_cbor, network_id_raw);

    let tx_id = blake2b_256_parts(&[b"MidgardNativeTxBodyV1", &[0x01], &body_compact_cbor]);

    // Compact tx CBOR
    let mut compact_cbor = Vec::with_capacity(2 + body_compact_cbor.len() + 35);
    compact_cbor.push(if source_kind == SourceKind::Normal {
        0x84
    } else {
        0x83
    });
    compact_cbor.push(0x01);
    compact_cbor.extend_from_slice(&body_compact_cbor);
    write_cbor_bytes(&mut compact_cbor, &ws_hash);
    if let Some(v) = validity {
        write_cbor_uint(&mut compact_cbor, v);
    }

    Ok(RawEnvelope {
        source_kind,
        validity,
        fields,
        fee,
        validity_interval_start: val_start,
        validity_interval_end: val_end,
        script_integrity_hash,
        auxiliary_data_hash,
        network_id_raw,
        tx_id,
        field_hashes,
        witness_set_compact_cbor,
        compact_cbor,
    })
}

/// Lightweight CBOR-only extraction of spend out-refs, reference out-refs, and
/// output count from a canonical Midgard V1 transaction without hashing,
/// Ed25519 verification, or witness/output decoding.
pub fn extract_tx_outrefs(
    tx_cbor: &[u8],
    source_kind: SourceKind,
) -> Result<(Vec<[u8; 38]>, Vec<[u8; 38]>, u32), CborError> {
    let expected_top = match source_kind {
        SourceKind::Normal => 4,
        SourceKind::Forced => 3,
    };
    let (top_len, cursor) = read_array_header(tx_cbor, 0, "transaction")?;
    if top_len != expected_top {
        return Err(CborError::new(format!(
            "transaction must have {expected_top} elements, got {top_len}"
        )));
    }
    let (version, cursor) = read_uint(tx_cbor, cursor, "transaction.version")?;
    if version != MIDGARD_NATIVE_TX_VERSION {
        return Err(CborError::new(format!(
            "transaction.version must equal 1, got {version}"
        )));
    }
    let (body_len, cursor) = read_array_header(tx_cbor, cursor, "transaction.body")?;
    if body_len != 12 {
        return Err(CborError::new(format!(
            "transaction.body must have 12 elements, got {body_len}"
        )));
    }
    let (spend_bytes, cursor) = read_bytes(tx_cbor, cursor, "body[0]")?;
    let (ref_bytes, cursor) = read_bytes(tx_cbor, cursor, "body[1]")?;
    let (outputs_bytes, _) = read_bytes(tx_cbor, cursor, "body[2]")?;

    let spend_items = decode_field_preimage(spend_bytes)?;
    let mut spend_outrefs = Vec::with_capacity(spend_items.len());
    for item in spend_items {
        let (raw, _, _) = decode_outref_38(item)?;
        spend_outrefs.push(raw);
    }

    let ref_items = decode_field_preimage(ref_bytes)?;
    let mut ref_outrefs = Vec::with_capacity(ref_items.len());
    for item in ref_items {
        let (raw, _, _) = decode_outref_38(item)?;
        ref_outrefs.push(raw);
    }

    let output_items = decode_field_preimage(outputs_bytes)?;
    let output_count = u32::try_from(output_items.len())
        .map_err(|_| CborError::new("output count exceeds u32"))?;

    Ok((spend_outrefs, ref_outrefs, output_count))
}

pub struct CanonicalFieldCheckOutcome {
    /// `Some((field_index, item_index, is_oversized_output))` when CanonicalDecode refuses an item.
    pub fault: Option<(usize, usize, bool)>,
    /// Precomputed `blake2b_224(vkey)` hashes for field-7 items visited during the order walk.
    pub vkey_hashes: Vec<[u8; 28]>,
}

/// Checks field-0, field-1, and field-7 canonical item order, followed by the
/// field-2 canonical output width bound, matching `canonicalItemRefusal`,
/// `canonicalFieldOrderFaultInPreimages`, and `oversizedOutputIndexInPreimage`.
pub fn check_canonical_field_order_and_output_bound(
    parsed_fields: &[Result<Vec<&[u8]>, CborError>; 9],
) -> CanonicalFieldCheckOutcome {
    const FIXED_WIDTHS: [Option<usize>; 9] = [
        Some(38),
        Some(38),
        None,
        Some(28),
        Some(28),
        None,
        None,
        Some(101),
        None,
    ];

    let mut vkey_hashes: Vec<[u8; 28]> = Vec::new();

    'order_walk: for (field_index, field_res) in parsed_fields.iter().enumerate() {
        let Ok(items) = field_res else {
            break 'order_walk;
        };
        if field_index == 7 {
            vkey_hashes.reserve(items.len());
        }
        for (item_index, item) in items.iter().enumerate() {
            if let Some(fixed) = FIXED_WIDTHS[field_index] {
                if item.len() != fixed {
                    break 'order_walk;
                }
            }
            if field_index == 5 && item.is_empty() {
                break 'order_walk;
            }
            if field_index == 2 && item.len() > MAX_LEDGER_OUTPUT_PREIMAGE_BYTES {
                break 'order_walk;
            }
            if field_index == 7 {
                let cur_hash = blake2b_224(&item[3..35]);
                if item_index > 0 {
                    let prev = items[item_index - 1];
                    let prev_hash = vkey_hashes[item_index - 1];
                    let ord = prev_hash.cmp(&cur_hash).then_with(|| prev.cmp(item));
                    if ord != std::cmp::Ordering::Less {
                        return CanonicalFieldCheckOutcome {
                            fault: Some((field_index, item_index, false)),
                            vkey_hashes,
                        };
                    }
                }
                vkey_hashes.push(cur_hash);
            } else if item_index > 0 && (field_index == 0 || field_index == 1) {
                if items[item_index - 1] > *item {
                    return CanonicalFieldCheckOutcome {
                        fault: Some((field_index, item_index, false)),
                        vkey_hashes,
                    };
                }
            }
        }
    }

    // Always check oversized output in field 2 (`oversizedOutputIndexInPreimage`),
    // even when the order walk broke early on a width or preimage-decode fault.
    if let Ok(outputs) = &parsed_fields[2] {
        for (idx, output) in outputs.iter().enumerate() {
            if output.len() > MAX_LEDGER_OUTPUT_PREIMAGE_BYTES {
                return CanonicalFieldCheckOutcome {
                    fault: Some((2, idx, true)),
                    vkey_hashes,
                };
            }
        }
    }

    CanonicalFieldCheckOutcome {
        fault: None,
        vkey_hashes,
    }
}

#[derive(Debug, Clone)]
pub struct VKeyWitness {
    pub index: usize,
    pub key_hash: [u8; 28],
    pub vkey: [u8; 32],
    pub signature: [u8; 64],
}

#[derive(Debug, Clone)]
pub struct MintAsset<'a> {
    pub policy_id: [u8; 28],
    pub asset_name: &'a [u8],
    pub quantity: i128,
}

#[derive(Debug, Clone)]
pub struct LedgerRedeemer<'a> {
    pub tag: u8,
    pub index: u64,
    pub data_cbor: &'a [u8],
    pub mem: u64,
    pub steps: u64,
}

#[derive(Debug, Clone)]
pub struct ScriptWitness<'a> {
    pub index: usize,
    pub language: ScriptLanguage,
    pub script_bytes: &'a [u8],
    pub hash: [u8; 28],
    pub native_script: Option<crate::native_script::NativeScript>,
    /// True only for the malformed-native-witness raw projection case.
    pub malformed_native: bool,
}

#[derive(Debug, Clone)]
pub struct DecodedLedgerTx<'a> {
    #[allow(dead_code)]
    pub source_kind: SourceKind,
    pub tx_id: [u8; 32],
    #[allow(dead_code)]
    pub validity: Option<u64>,
    pub fee: u64,
    pub network_id: Option<u64>,
    pub validity_interval_start: Option<u64>,
    pub validity_interval_end: Option<u64>,
    pub script_integrity_hash: [u8; 32],
    #[allow(dead_code)]
    pub auxiliary_data_hash: [u8; 32],
    pub spend_inputs: Vec<[u8; 38]>,
    pub reference_inputs: Vec<[u8; 38]>,
    pub outputs: Vec<Arc<DecodedOutput<'a>>>,
    pub required_signers: Vec<[u8; 28]>,
    pub required_observers: Vec<[u8; 28]>,
    pub mint_assets: Vec<MintAsset<'a>>,
    pub mint_policies: Vec<[u8; 28]>,
    pub vkey_witnesses: Vec<VKeyWitness>,
    pub witness_key_hashes: Vec<[u8; 28]>,
    pub witness_key_set: AHashSet<[u8; 28]>,
    pub script_witnesses: Vec<ScriptWitness<'a>>,
    pub redeemers: Vec<LedgerRedeemer<'a>>,
    pub redeemer_witness_hash: [u8; 32],
    pub requires_plutus_evaluation: bool,
    pub held_output_fault: Option<ForcedOutputFault>,
}

pub fn decode_vkey_witness_item(
    item: &[u8],
    index: usize,
    precomputed_key_hash: Option<[u8; 28]>,
) -> Result<VKeyWitness, CborError> {
    if item.len() != 101
        || item[0] != 0x82
        || item[1] != 0x58
        || item[2] != 0x20
        || item[35] != 0x58
        || item[36] != 0x40
    {
        return Err(CborError::new("§5.3 address witness item is malformed"));
    }
    let mut vkey = [0u8; 32];
    vkey.copy_from_slice(&item[3..35]);
    let mut signature = [0u8; 64];
    signature.copy_from_slice(&item[37..101]);
    let key_hash = precomputed_key_hash.unwrap_or_else(|| blake2b_224(&vkey));
    Ok(VKeyWitness {
        index,
        key_hash,
        vkey,
        signature,
    })
}

pub fn decode_mint_field<'a>(
    items: &[&'a [u8]],
) -> Result<(Vec<MintAsset<'a>>, Vec<[u8; 28]>), CborError> {
    let mut assets = Vec::new();
    let mut policies = Vec::with_capacity(items.len());
    let mut prev_policy: Option<[u8; 28]> = None;

    for item in items {
        if item.first().copied() != Some(0x82) {
            return Err(CborError::new("§5.6 mint policy item must start with 0x82"));
        }
        let (policy_slice, next) = read_bytes(item, 1, "mint.policy_id")?;
        let policy_id: [u8; 28] = policy_slice
            .try_into()
            .map_err(|_| CborError::new("§5.6 mint policy id must be 28 bytes"))?;
        if let Some(prev) = prev_policy {
            if prev >= policy_id {
                return Err(CborError::new(
                    "§5.6 mint policy ids out of order or duplicate",
                ));
            }
        }
        prev_policy = Some(policy_id);
        policies.push(policy_id);

        let (asset_count, mut cursor) = read_map_header(item, next, "mint.assets")?;
        if asset_count == 0 {
            return Err(CborError::new("§5.6 mint policy item has zero assets"));
        }
        let mut prev_name: Option<&[u8]> = None;
        for _ in 0..asset_count {
            let (name_slice, next) = read_bytes(item, cursor, "mint.asset_name")?;
            if name_slice.len() > 32 {
                return Err(CborError::new("§5.6 mint asset name exceeds 32 bytes"));
            }
            if let Some(prev) = prev_name {
                if prev >= name_slice {
                    return Err(CborError::new(
                        "§5.6 mint asset names out of order or duplicate",
                    ));
                }
            }
            prev_name = Some(name_slice);
            let (qty, next) = read_int(item, next, "mint.quantity")?;
            if qty == 0 {
                return Err(CborError::new("§5.6 mint quantity must be non-zero"));
            }
            assets.push(MintAsset {
                policy_id,
                asset_name: name_slice,
                quantity: qty,
            });
            cursor = next;
        }
        if cursor != item.len() {
            return Err(CborError::new("§5.6 mint policy item has trailing bytes"));
        }
    }
    Ok((assets, policies))
}

pub fn decode_redeemer_item(
    item: &[u8],
    require_canonical_data: bool,
) -> Result<LedgerRedeemer<'_>, CborError> {
    if item.first().copied() != Some(0x84) {
        return Err(CborError::new("§5.3 redeemer item must start with 0x84"));
    }
    let (purpose_tag, next) = read_uint(item, 1, "redeemer.purpose_tag")?;
    if !matches!(purpose_tag, 0 | 1 | 3 | 6) {
        return Err(CborError::new(format!(
            "Unsupported redeemer tag {purpose_tag}"
        )));
    }
    let (index, next) = read_uint(item, next, "redeemer.index")?;
    let (data_slice, next) = read_bytes(item, next, "redeemer.data")?;
    if item.get(next).copied() != Some(0x82) {
        return Err(CborError::new(
            "§5.3 redeemer ex_units must start with 0x82",
        ));
    }
    let (mem, next) = read_uint(item, next + 1, "redeemer.ex_memory")?;
    let (steps, next) = read_uint(item, next, "redeemer.ex_steps")?;
    if next != item.len() {
        return Err(CborError::new("§5.3 redeemer item has trailing bytes"));
    }
    if require_canonical_data {
        validate_canonical_plutus_data(data_slice)?;
    }
    Ok(LedgerRedeemer {
        tag: purpose_tag as u8,
        index,
        data_cbor: data_slice,
        mem,
        steps,
    })
}

pub fn decode_observer_item(item: &[u8]) -> Result<[u8; 28], CborError> {
    if item.len() == 28 {
        let mut out = [0u8; 28];
        out.copy_from_slice(item);
        return Ok(out);
    }
    if item.len() == 32 && item[0] == 0x82 && item[1] == 0x01 && item[2] == 0x58 && item[3] == 28 {
        let mut out = [0u8; 28];
        out.copy_from_slice(&item[4..32]);
        return Ok(out);
    }
    Err(CborError::new(
        "required observer credential must be a 28-byte script hash or [1, h'<28B>']",
    ))
}

/// Checks `validateMidgardConsensusTx` bounds in the EXACT order of
/// `demo/midgard-core/src/consensus-validation.validate-midgard-consensus-tx.ts`.
pub fn check_consensus_limits(
    envelope: &RawEnvelope<'_>,
    tx_cbor_len: usize,
    decoded: &DecodedLedgerTx<'_>,
) -> Option<(RejectCode, String)> {
    if tx_cbor_len > MAX_TX_CANONICAL_CBOR_BYTES {
        return Some((
            RejectCode::TxSize,
            format!("transaction_size: {tx_cbor_len} > {MAX_TX_CANONICAL_CBOR_BYTES}"),
        ));
    }
    if envelope.validity == Some(1) {
        return Some((
            RejectCode::IsValidFalseForbidden,
            "transaction_validity: user transaction admission requires TxIsValid, got TxIsInvalid"
                .to_string(),
        ));
    }
    if envelope.auxiliary_data_hash != EMPTY_NULL_ROOT {
        return Some((
            RejectCode::AuxDataForbidden,
            "auxiliary_data: V1 has no authenticated auxiliary-data preimage".to_string(),
        ));
    }

    // Check aggregate field preimage size bounds in exact order:
    // spend(0), ref(1), outputs(2), observers(3), signers(4), mint(5), addr(7), script(6), redeemer(8)
    const PREIMAGE_ORDER: [(usize, &str); 9] = [
        (0, "spend_inputs_preimage"),
        (1, "reference_inputs_preimage"),
        (2, "outputs_preimage"),
        (3, "required_observers_preimage"),
        (4, "required_signers_preimage"),
        (5, "mint_preimage"),
        (7, "address_witnesses_preimage"),
        (6, "script_witnesses_preimage"),
        (8, "redeemers_preimage"),
    ];
    for (idx, name) in PREIMAGE_ORDER {
        let len = envelope.fields[idx].len();
        if len > MAX_TRANSACTION_AGGREGATE_FIELD_BYTES {
            return Some((
                RejectCode::FieldPreimageSize,
                format!("{name}: {len} > {MAX_TRANSACTION_AGGREGATE_FIELD_BYTES}"),
            ));
        }
    }

    if decoded.spend_inputs.len() > MAX_COLLECTION_ITEM_COUNT {
        return Some((
            RejectCode::InputCount,
            format!(
                "spend_inputs: {} > {MAX_COLLECTION_ITEM_COUNT}",
                decoded.spend_inputs.len()
            ),
        ));
    }
    if decoded.reference_inputs.len() > MAX_COLLECTION_ITEM_COUNT {
        return Some((
            RejectCode::ReferenceInputCount,
            format!(
                "reference_inputs: {} > {MAX_COLLECTION_ITEM_COUNT}",
                decoded.reference_inputs.len()
            ),
        ));
    }
    if decoded.outputs.len() > MAX_COLLECTION_ITEM_COUNT {
        return Some((
            RejectCode::OutputCount,
            format!(
                "outputs: {} > {MAX_COLLECTION_ITEM_COUNT}",
                decoded.outputs.len()
            ),
        ));
    }
    if decoded.vkey_witnesses.len() > MAX_COLLECTION_ITEM_COUNT {
        return Some((
            RejectCode::AddressWitnessCount,
            format!(
                "address_witnesses: {} > {MAX_COLLECTION_ITEM_COUNT}",
                decoded.vkey_witnesses.len()
            ),
        ));
    }
    if decoded.required_signers.len() > MAX_COLLECTION_ITEM_COUNT {
        return Some((
            RejectCode::RequiredSignerCount,
            format!(
                "required_signers: {} > {MAX_COLLECTION_ITEM_COUNT}",
                decoded.required_signers.len()
            ),
        ));
    }
    if decoded.required_observers.len() > MAX_COLLECTION_ITEM_COUNT {
        return Some((
            RejectCode::ObserverCount,
            format!(
                "required_observers: {} > {MAX_COLLECTION_ITEM_COUNT}",
                decoded.required_observers.len()
            ),
        ));
    }
    if decoded.redeemers.len() > MAX_COLLECTION_ITEM_COUNT {
        return Some((
            RejectCode::ScriptExecutionCount,
            format!(
                "redeemers: {} > {MAX_COLLECTION_ITEM_COUNT}",
                decoded.redeemers.len()
            ),
        ));
    }

    for (idx, output) in decoded.outputs.iter().enumerate() {
        if output.raw_cbor.len() > MAX_LEDGER_OUTPUT_PREIMAGE_BYTES {
            return Some((
                RejectCode::LedgerOutputSize,
                format!(
                    "ledger_output_preimage: output[{idx}] {} > {MAX_LEDGER_OUTPUT_PREIMAGE_BYTES}",
                    output.raw_cbor.len()
                ),
            ));
        }
        let val_bytes = output.value.cardano_cbor_length();
        if val_bytes > MAX_OUTPUT_VALUE_CBOR_BYTES {
            return Some((
                RejectCode::ValueSize,
                format!(
                    "output_value: output[{idx}] Cardano Value {val_bytes} > {MAX_OUTPUT_VALUE_CBOR_BYTES}"
                ),
            ));
        }
    }
    None
}

/// Classifies the first faulty witness script item (field 6) for forced txs
/// or malformed native witness projections.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WitnessScriptFaultClass {
    HeaderMalformed,
    NativeMalformed,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct WitnessScriptFault {
    pub item_index: usize,
    pub class: WitnessScriptFaultClass,
}

pub fn locate_first_witness_script_fault(script_items: &[&[u8]]) -> Option<WitnessScriptFault> {
    for (item_index, item) in script_items.iter().enumerate() {
        let Some((lang, payload)) = parse_versioned_script_envelope(item) else {
            return Some(WitnessScriptFault {
                item_index,
                class: WitnessScriptFaultClass::HeaderMalformed,
            });
        };
        if lang == ScriptLanguage::NativeCardano {
            match crate::native_script::decode_native_script(payload) {
                Ok(_) => continue,
                Err(crate::native_script::NativeScriptDecodeError::Malformed) => {
                    return Some(WitnessScriptFault {
                        item_index,
                        class: WitnessScriptFaultClass::NativeMalformed,
                    });
                }
                Err(_) => return None, // node/depth limit exceeds cap
            }
        }
    }
    None
}

/// Computes `minAdaLovelace = coins_per_utxo_byte * (160 + serialized_output_bytes)`.
#[inline]
pub fn min_ada_lovelace(coins_per_utxo_byte: u64, output_cbor_len: usize) -> u128 {
    (coins_per_utxo_byte as u128)
        * ((MIN_ADA_OUTPUT_OVERHEAD_BYTES as u128) + (output_cbor_len as u128))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn script_integrity_hash_empty_is_zero_root() {
        let h = compute_script_integrity_hash(&[0xaa; 32], false, false);
        assert_eq!(h, EMPTY_NULL_ROOT);
    }

    #[test]
    fn script_integrity_hash_non_empty_is_deterministic() {
        let h_v3 = compute_script_integrity_hash(&[0xaa; 32], true, false);
        let h_mg = compute_script_integrity_hash(&[0xaa; 32], false, true);
        let h_both = compute_script_integrity_hash(&[0xaa; 32], true, true);
        assert_ne!(h_v3, EMPTY_NULL_ROOT);
        assert_ne!(h_v3, h_mg);
        assert_ne!(h_v3, h_both);
    }

    #[test]
    fn outref_38_roundtrips() {
        let tx_id = [0x11; 32];
        let enc = encode_outref_38(&tx_id, 7);
        assert_eq!(enc[0], 0x82);
        assert_eq!(enc[35], 0x19);
        assert_eq!(enc[36], 0);
        assert_eq!(enc[37], 7);
        let (raw, decoded_id, idx) = decode_outref_38(&enc).unwrap();
        assert_eq!(raw, enc);
        assert_eq!(decoded_id, tx_id);
        assert_eq!(idx, 7);
    }

    #[test]
    fn address_decode_handles_protected_base_and_enterprise() {
        let mut enterprise = [0u8; 29];
        enterprise[0] = 0x60 | MIDGARD_PROTECTED_ADDRESS_HEADER_MASK; // enterprise pubkey testnet protected
        enterprise[1..29].fill(0x22);
        let dec = decode_midgard_address(&enterprise).unwrap();
        assert!(dec.protected);
        assert_eq!(dec.network_id, 0);
        assert_eq!(dec.payment.kind, CredentialKind::PubKey);
        assert!(dec.stake.is_none());

        let mut base_script = [0u8; 57];
        base_script[0] = 0x11; // base script payment + pubkey stake, mainnet
        base_script[1..29].fill(0x33);
        base_script[29..57].fill(0x44);
        let dec2 = decode_midgard_address(&base_script).unwrap();
        assert!(!dec2.protected);
        assert_eq!(dec2.network_id, 1);
        assert_eq!(dec2.payment.kind, CredentialKind::Script);
        assert_eq!(dec2.stake.unwrap().kind, CredentialKind::PubKey);
    }
}
