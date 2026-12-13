//! Phase B stateful validation (`ValidationMachineV1` phases 8–14) with
//! in-process Rayon-parallel UPLC evaluation and dependency/conflict-component
//! batch scheduling matching `demo/midgard-validation/src/phase-b/`.

use std::sync::Arc;

use ahash::{AHashMap, AHashSet};
use rayon::prelude::*;
use uplc::{ast::Data, protocol::VAN_ROSSEM_PROTOCOL_VERSION, Fragment, PlutusData};

use crate::native_script::{verify_native_script, NativeScript, ScriptLanguage};
use crate::plutus_decode::{classify_stored_plutus_script, PlutusDecodeOutcome};
use crate::reject::{
    ConsensusPhase, RejectCode, RejectSubject, Rejection, REJECT_SOURCE_KIND_REFERENCE,
    REJECT_SOURCE_KIND_SPEND,
};
use crate::script_context::{
    encode_midgard_script_info_cbor, encode_midgard_tx_info_cbor,
    encode_plutus_v3_script_info_cbor, encode_plutus_v3_tx_info_cbor, L1SlotConfig,
    ResolvedInputView, ScriptContextMintPolicy, ScriptContextRedeemerEntry, ScriptContextView,
    ScriptPurpose,
};
use crate::stateless::{
    validate_batch_stateless, StatelessParams, StatelessTxInput, ValidatedPhaseATx,
};
use crate::tx_v1::{
    compute_script_integrity_hash, decode_midgard_tx_output, encode_outref_38, min_ada_lovelace,
    CredentialKind, DecodedLedgerTx, DecodedOutput, LedgerRedeemer, DEFAULT_COINS_PER_UTXO_BYTE,
    MAX_DISTINCT_ASSET_COUNT, MAX_TX_EXECUTION_CPU, MAX_TX_EXECUTION_MEM,
    PLUTUS_V3_CANONICAL_COST_MODEL_VIEW, REDEEMER_TAG_MINT, REDEEMER_TAG_RECEIVING,
    REDEEMER_TAG_REWARD, REDEEMER_TAG_SPEND,
};

#[derive(Debug, Clone, Copy)]
pub struct StatefulParams {
    pub expected_network_id: u64,
    pub min_fee_a: u64,
    pub min_fee_b: u64,
    pub now_cardano_slot_no: u64,
    pub l1_slot_config: L1SlotConfig,
    pub coins_per_utxo_byte: u64,
    pub enforce_script_budget: bool,
    pub skip_consensus_check: bool,
}

impl Default for StatefulParams {
    fn default() -> Self {
        Self {
            expected_network_id: 0,
            min_fee_a: 0,
            min_fee_b: 0,
            now_cardano_slot_no: 0,
            l1_slot_config: L1SlotConfig {
                zero_time: 0,
                zero_slot: 0,
                slot_length: 1000,
            },
            coins_per_utxo_byte: DEFAULT_COINS_PER_UTXO_BYTE,
            enforce_script_budget: true,
            skip_consensus_check: false,
        }
    }
}

/// Entry stored in an in-memory UTxO map: either raw CBOR bytes (decoded lazily)
/// or an already-decoded `Arc<DecodedOutput>` (zero re-decoding for intra-block chains).
#[derive(Clone)]
pub enum UtxoEntry {
    Raw(Arc<[u8]>),
    Decoded(Arc<DecodedOutput>),
}

impl UtxoEntry {
    pub fn raw_bytes(&self) -> &[u8] {
        match self {
            Self::Raw(b) => b,
            Self::Decoded(d) => &d.raw_cbor,
        }
    }

    pub fn decode(&self) -> Result<Arc<DecodedOutput>, ()> {
        match self {
            Self::Decoded(d) => Ok(Arc::clone(d)),
            Self::Raw(b) => decode_midgard_tx_output(b).map(Arc::new).map_err(|_| ()),
        }
    }
}

/// Unpacks `packed_utxos` into an `AHashMap<Vec<u8>, UtxoEntry>`.
/// Wire format:
///   `u32 LE count`
///   repeat `count`:
///     `u16 LE key_len` + `[u8; key_len] key`
///     `u32 LE val_len` + `[u8; val_len] output_cbor`
pub fn unpack_utxo_snapshot(packed: &[u8]) -> Result<AHashMap<Vec<u8>, UtxoEntry>, String> {
    if packed.len() < 4 {
        return Err("packed_utxos truncated (missing count)".to_string());
    }
    let count = u32::from_le_bytes(packed[0..4].try_into().unwrap()) as usize;
    let mut map = AHashMap::with_capacity(count.min(400_000));
    let mut cursor = 4usize;
    for i in 0..count {
        if cursor + 2 > packed.len() {
            return Err(format!("packed_utxos[{i}] truncated at key_len"));
        }
        let key_len = u16::from_le_bytes(packed[cursor..cursor + 2].try_into().unwrap()) as usize;
        cursor += 2;
        if cursor + key_len + 4 > packed.len() {
            return Err(format!("packed_utxos[{i}] truncated at key/val_len"));
        }
        let key = packed[cursor..cursor + key_len].to_vec();
        cursor += key_len;
        let val_len = u32::from_le_bytes(packed[cursor..cursor + 4].try_into().unwrap()) as usize;
        cursor += 4;
        let end = cursor
            .checked_add(val_len)
            .ok_or_else(|| format!("packed_utxos[{i}] val_len overflow"))?;
        if end > packed.len() {
            return Err(format!("packed_utxos[{i}] truncated at output_cbor"));
        }
        map.insert(key, UtxoEntry::Raw(Arc::from(&packed[cursor..end])));
        cursor = end;
    }
    if cursor != packed.len() {
        return Err(format!(
            "packed_utxos has trailing bytes ({cursor} != {})",
            packed.len()
        ));
    }
    Ok(map)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ScriptExUnits {
    pub cpu: u64,
    pub mem: u64,
}

#[derive(Debug, Clone)]
pub struct PreparedPlutusTask {
    #[allow(dead_code)]
    pub tx_index: usize,
    #[allow(dead_code)]
    pub exec_index: usize,
    pub purpose_kind: u64,
    pub purpose_index: u64,
    pub purpose_label: &'static str,
    pub script_hash: [u8; 28],
    pub language: ScriptLanguage,
    pub script_bytes: Vec<u8>,
    pub flat_start: usize,
    pub flat_len: usize,
    pub phase2_class: u8,
    pub tx_info_cbor: Arc<Vec<u8>>,
    pub redeemer_cbor: Vec<u8>,
    pub script_info_cbor: Vec<u8>,
    pub declared_cpu: u64,
    pub declared_mem: u64,
    pub enforce_budget: bool,
}

fn task_context(
    task: &PreparedPlutusTask,
    tx_id: [u8; 32],
    shared_tx_info: Option<&PlutusData>,
) -> Result<Data, Rejection> {
    let tx_info_data = match shared_tx_info {
        Some(pd) => Data::from(pd),
        None => Data::decode_fragment(&task.tx_info_cbor).map_err(|e| {
            Rejection::new(
                tx_id,
                RejectCode::PlutusEvaluationUnavailable,
                Some(format!("Invalid txInfo Data: {e}")),
                ConsensusPhase::Cek,
                None,
            )
        })?,
    };
    let redeemer_data = Data::decode_fragment(&task.redeemer_cbor).map_err(|e| {
        Rejection::new(
            tx_id,
            RejectCode::PlutusScriptInvalid,
            Some(format!("Invalid redeemer Data: {e}")),
            ConsensusPhase::Cek,
            Some(RejectSubject::PlutusExecutionFailed {
                purpose_kind: task.purpose_kind,
                purpose_index: task.purpose_index,
            }),
        )
    })?;
    let script_info_data = Data::decode_fragment(&task.script_info_cbor).map_err(|e| {
        Rejection::new(
            tx_id,
            RejectCode::PlutusEvaluationUnavailable,
            Some(format!("Invalid scriptInfo Data: {e}")),
            ConsensusPhase::Cek,
            None,
        )
    })?;

    Ok(Data::constr(
        0,
        vec![tx_info_data, redeemer_data, script_info_data],
    ))
}

/// Evaluates one `PreparedPlutusTask` directly in-process via the pinned PV11 UPLC CEK machine.
pub fn execute_plutus_task(
    task: &PreparedPlutusTask,
    tx_id: [u8; 32],
    shared_tx_info: Option<&PlutusData>,
) -> Result<ScriptExUnits, Rejection> {
    if task.phase2_class != 0 {
        return Err(Rejection::new(
            tx_id,
            RejectCode::PlutusScriptInvalid,
            Some(format!(
                "{} {}: UPLC PV11 phase-two class {}",
                task.purpose_label,
                hex::encode(task.script_hash),
                task.phase2_class
            )),
            ConsensusPhase::Cek,
            Some(RejectSubject::PlutusExecutionFailed {
                purpose_kind: task.purpose_kind,
                purpose_index: task.purpose_index,
            }),
        ));
    }

    let context = task_context(task, tx_id, shared_tx_info)?;
    let (budget_cpu, budget_mem) = if task.enforce_budget {
        (task.declared_cpu, task.declared_mem)
    } else {
        (MAX_TX_EXECUTION_CPU, MAX_TX_EXECUTION_MEM)
    };
    let flat_slice = &task.script_bytes[task.flat_start..task.flat_start + task.flat_len];

    let eval_res = crate::eval_program_with_data(
        flat_slice,
        vec![context],
        3,
        VAN_ROSSEM_PROTOCOL_VERSION,
        &PLUTUS_V3_CANONICAL_COST_MODEL_VIEW,
        budget_cpu,
        budget_mem,
        false,
    )
    .map_err(|e| {
        Rejection::new(
            tx_id,
            RejectCode::PlutusEvaluationUnavailable,
            Some(format!(
                "{} {}: {e}",
                task.purpose_label,
                hex::encode(task.script_hash)
            )),
            ConsensusPhase::Cek,
            None,
        )
    })?;

    if !eval_res.ok {
        return Err(Rejection::new(
            tx_id,
            RejectCode::PlutusScriptInvalid,
            Some(format!(
                "{} {}: UPLC PV11 execution failed ({}): {}",
                task.purpose_label,
                hex::encode(task.script_hash),
                eval_res.error_kind,
                eval_res.logs.join("; ")
            )),
            ConsensusPhase::Cek,
            Some(RejectSubject::PlutusExecutionFailed {
                purpose_kind: task.purpose_kind,
                purpose_index: task.purpose_index,
            }),
        ));
    }

    if task.enforce_budget && (eval_res.cpu > task.declared_cpu || eval_res.mem > task.declared_mem)
    {
        return Err(Rejection::new(
            tx_id,
            RejectCode::PlutusScriptInvalid,
            Some(format!(
                "{} {}: budget exceeded (spent mem={} cpu={}, declared mem={} cpu={})",
                task.purpose_label,
                hex::encode(task.script_hash),
                eval_res.mem,
                eval_res.cpu,
                task.declared_mem,
                task.declared_cpu
            )),
            ConsensusPhase::Cek,
            Some(RejectSubject::PlutusExecutionFailed {
                purpose_kind: task.purpose_kind,
                purpose_index: task.purpose_index,
            }),
        ));
    }

    Ok(ScriptExUnits {
        cpu: eval_res.cpu,
        mem: eval_res.mem,
    })
}

/// Evaluates all `PreparedPlutusTask`s for a single tx (decoding `tx_info` once per language).
pub fn execute_tx_plutus_tasks(
    tasks: &[PreparedPlutusTask],
    tx_id: [u8; 32],
) -> Result<Vec<ScriptExUnits>, Rejection> {
    if tasks.is_empty() {
        return Ok(Vec::new());
    }
    let mut cached_v3: Option<PlutusData> = None;
    let mut cached_mg: Option<PlutusData> = None;
    let mut results = Vec::with_capacity(tasks.len());
    for task in tasks {
        let shared = match task.language {
            ScriptLanguage::PlutusV3 => {
                if cached_v3.is_none() {
                    cached_v3 = Some(PlutusData::decode_fragment(&task.tx_info_cbor).map_err(
                        |e| {
                            Rejection::new(
                                tx_id,
                                RejectCode::PlutusEvaluationUnavailable,
                                Some(format!("Invalid txInfo Data: {e}")),
                                ConsensusPhase::Cek,
                                None,
                            )
                        },
                    )?);
                }
                cached_v3.as_ref()
            }
            ScriptLanguage::MidgardV1 => {
                if cached_mg.is_none() {
                    cached_mg = Some(PlutusData::decode_fragment(&task.tx_info_cbor).map_err(
                        |e| {
                            Rejection::new(
                                tx_id,
                                RejectCode::PlutusEvaluationUnavailable,
                                Some(format!("Invalid txInfo Data: {e}")),
                                ConsensusPhase::Cek,
                                None,
                            )
                        },
                    )?);
                }
                cached_mg.as_ref()
            }
            ScriptLanguage::NativeCardano => unreachable!(),
        };
        results.push(execute_plutus_task(task, tx_id, shared)?);
    }
    Ok(results)
}

/// Result of running synchronous phases 8–11 + 13 for one tx, returning deferred
/// Plutus CEK tasks (phase 12) so callers can either run them immediately or batch
/// them across an entire block in Rayon.
pub struct PreparedTxStateful {
    pub plutus_tasks: Vec<PreparedPlutusTask>,
    /// If `valueAndMint` (phase 13) failed, it is held here so any phase-12 CEK
    /// failure still takes consensus priority over phase-13 `valueAndMint`.
    pub value_and_mint_fault: Option<Rejection>,
}

struct ScriptSourceRef<'a> {
    inline_pos: Option<usize>,
    language: ScriptLanguage,
    hash: [u8; 28],
    script_bytes: &'a [u8],
    native_script: Option<&'a NativeScript>,
}

#[derive(Clone, Copy)]
struct SchedItem {
    is_spend: bool,
    item_index: usize,
    outref: [u8; 38],
}

/// Work that the importing operator will check separately after a normal inclusion.
#[derive(Default)]
pub(crate) struct CommittedSummary {
    pub runs: u32,
    pub cpu: u64,
    pub bytes: u64,
    pub hashes: Vec<[u8; 32]>,
}

/// Only strict block replay can establish payment coverage. A committed
/// import defers CEK and cannot certify any transaction for the watcher.
pub(crate) enum Preparation<'a> {
    Validate,
    Import(&'a mut CommittedSummary),
    VerifyPayments(&'a mut bool),
}

/// Restrict the positive verdict to the payment shapes covered by the
/// catalogue. This is evaluated on the same decoded outputs as the ledger
/// rules. Unsupported shapes still get their normal validation verdict.
fn ordinary_payment(tx: &DecodedLedgerTx, spent: &[([u8; 38], Arc<DecodedOutput>)]) -> bool {
    let script = match (tx.script_witnesses.as_slice(), tx.redeemers.as_slice()) {
        ([], []) => false,
        ([witness], [_])
            if witness.language == ScriptLanguage::PlutusV3
                && tx.validity_interval_start.is_none()
                && tx.validity_interval_end.is_none() =>
        {
            true
        }
        _ => return false,
    };
    // With no reference scripts, mint, observers or protected outputs,
    // discovery and the unused-witness audit bind the sole redeemer to
    // the actual Spend rank. No alternate source or purpose can qualify.
    let simple = |out: &DecodedOutput| {
        !out.address.protected
            && out.address.stake.is_none()
            && out.inline_datum_cbor.is_none()
            && out.script_ref.is_none()
            && (!script || out.value.policies.is_empty())
    };
    tx.network_id == Some(0)
        && tx.reference_inputs.is_empty()
        && tx.required_observers.is_empty()
        && tx.required_signers.is_empty()
        && tx.mint_policies.is_empty()
        && !tx.vkey_witnesses.is_empty()
        && tx.outputs.iter().all(simple)
        // Created outputs already passed the value-size and network rules.
        // Historical inputs only went through the canonical output decoder.
        && spent.iter().all(|(_, out)| {
            simple(out)
                && out.address.network_id == 0
                && out.value.cardano_cbor_length() <= crate::tx_v1::MAX_OUTPUT_VALUE_CBOR_BYTES
        })
}

/// Validates phases 8–11 + prepares phase 12 Plutus tasks + checks phase 13 ValueAndMint
/// for one Phase-A-validated transaction against `lookup_utxo`.
pub(crate) fn prepare_tx_stateful<F, S>(
    tx_index: usize,
    tx: &DecodedLedgerTx,
    lookup_utxo: F,
    is_spent_by_accepted: S,
    params: StatefulParams,
    mode: Preparation<'_>,
) -> Result<PreparedTxStateful, Rejection>
where
    F: Fn(&[u8; 38]) -> Option<UtxoEntry>,
    S: Fn(&[u8; 38]) -> bool,
{
    let tx_id = tx.tx_id;

    // --- Phase 8: ResolveInputs ---
    // 8a. Validity interval at block slot.
    if let Some(start) = tx.validity_interval_start {
        if params.now_cardano_slot_no < start {
            return Err(Rejection::new(
                tx_id,
                RejectCode::ValidityIntervalMismatch,
                Some(format!("{} < {start}", params.now_cardano_slot_no)),
                ConsensusPhase::ResolveInputs,
                None,
            ));
        }
    }
    if let Some(end) = tx.validity_interval_end {
        if params.now_cardano_slot_no >= end {
            return Err(Rejection::new(
                tx_id,
                RejectCode::ValidityIntervalMismatch,
                Some(format!("{} >= {end}", params.now_cardano_slot_no)),
                ConsensusPhase::ResolveInputs,
                None,
            ));
        }
    }

    // 8b. Build exact input-resolution schedule: spend + ref merged & sorted by 38B outref.
    let mut schedule = Vec::with_capacity(tx.spend_inputs.len() + tx.reference_inputs.len());
    for (idx, &outref) in tx.spend_inputs.iter().enumerate() {
        schedule.push(SchedItem {
            is_spend: true,
            item_index: idx,
            outref,
        });
    }
    for (idx, &outref) in tx.reference_inputs.iter().enumerate() {
        schedule.push(SchedItem {
            is_spend: false,
            item_index: idx,
            outref,
        });
    }
    schedule.sort_by(|a, b| a.outref.cmp(&b.outref));

    let mut resolved_spent: Vec<([u8; 38], Arc<DecodedOutput>)> =
        Vec::with_capacity(tx.spend_inputs.len());
    let mut resolved_refs: Vec<([u8; 38], Arc<DecodedOutput>)> =
        Vec::with_capacity(tx.reference_inputs.len());
    let mut ref_script_outputs: Vec<Arc<DecodedOutput>> = Vec::new();
    let mut spends_script_output = false;

    for entry in &schedule {
        let source_kind = if entry.is_spend {
            REJECT_SOURCE_KIND_SPEND
        } else {
            REJECT_SOURCE_KIND_REFERENCE
        };
        if entry.is_spend && is_spent_by_accepted(&entry.outref) {
            return Err(Rejection::new(
                tx_id,
                RejectCode::DoubleSpend,
                Some(hex::encode(entry.outref)),
                ConsensusPhase::ResolveInputs,
                None,
            ));
        }
        let Some(utxo_entry) = lookup_utxo(&entry.outref) else {
            let outref_hex = hex::encode(entry.outref);
            let detail = if entry.is_spend {
                outref_hex
            } else {
                format!("reference input not found: {outref_hex}")
            };
            return Err(Rejection::new(
                tx_id,
                RejectCode::InputNotFound,
                Some(detail),
                ConsensusPhase::ResolveInputs,
                Some(RejectSubject::InputNotFound {
                    source_kind,
                    index: entry.item_index as u64,
                }),
            ));
        };
        let decoded = match utxo_entry.decode() {
            Ok(d) => d,
            Err(()) => {
                let outref_hex = hex::encode(entry.outref);
                return Err(Rejection::new(
                    tx_id,
                    RejectCode::InvalidOutput,
                    Some(format!("failed to decode input output {outref_hex}")),
                    ConsensusPhase::ResolveInputs,
                    Some(RejectSubject::InputSpentOutputNonCanonical {
                        source_kind,
                        index: entry.item_index as u64,
                    }),
                ));
            }
        };
        if entry.is_spend {
            match decoded.address.payment.kind {
                CredentialKind::Script => {
                    spends_script_output = true;
                }
                CredentialKind::PubKey => {
                    if !tx.witness_key_set.contains(&decoded.address.payment.hash) {
                        return Err(Rejection::new(
                            tx_id,
                            RejectCode::MissingRequiredWitness,
                            Some(format!(
                                "missing witness for input signer {} (outref {})",
                                hex::encode(decoded.address.payment.hash),
                                hex::encode(entry.outref)
                            )),
                            ConsensusPhase::ResolveInputs,
                            Some(RejectSubject::SpendInputSignerMissing {
                                index: entry.item_index as u64,
                            }),
                        ));
                    }
                }
            }
            if decoded.script_ref.is_some() {
                ref_script_outputs.push(Arc::clone(&decoded));
            }
            resolved_spent.push((entry.outref, decoded));
        } else {
            if decoded.script_ref.is_some() {
                ref_script_outputs.push(Arc::clone(&decoded));
            }
            resolved_refs.push((entry.outref, decoded));
        }
    }

    let committed = match mode {
        Preparation::Validate => None,
        Preparation::Import(summary) => Some(summary),
        Preparation::VerifyPayments(covered) => {
            *covered = ordinary_payment(tx, &resolved_spent);
            None
        }
    };

    // --- Phase 9: ScriptSources ---
    // Canonical redeemer Data is already enforced during Phase A decode.
    // 9a. Carried Plutus output scripts decode check (`validateCarriedPlutusOutputScripts`).
    for (idx, output) in tx.outputs.iter().enumerate() {
        if let Some(script_ref) = &output.script_ref {
            if script_ref.language != ScriptLanguage::NativeCardano {
                if let PlutusDecodeOutcome::Refused { class, bit_offset } =
                    classify_stored_plutus_script(
                        script_ref.language as u8,
                        &script_ref.script_bytes,
                    )
                {
                    return Err(Rejection::new(
                        tx_id,
                        RejectCode::ScriptProgramEncoding,
                        Some(format!(
                            "Plutus script decode refused class {class} at bit {bit_offset}"
                        )),
                        ConsensusPhase::ScriptSources,
                        Some(RejectSubject::PlutusScriptUndecodable {
                            item_kind: 1,
                            index: idx as u64,
                            refusal_class: class as u64,
                        }),
                    ));
                }
            }
        }
    }

    // Fast path for plain transactions (no scripts, no redeemers, no mint, no observers,
    // no protected outputs, no held output fault, no script-locked spent inputs).
    let is_plain = !spends_script_output
        && tx.script_witnesses.is_empty()
        && tx.redeemers.is_empty()
        && tx.required_observers.is_empty()
        && tx.mint_assets.is_empty()
        && tx.held_output_fault.is_none()
        && !tx.outputs.iter().any(|o| o.address.protected);

    if is_plain {
        for (idx, output) in tx.outputs.iter().enumerate() {
            if output.address.network_id as u64 != params.expected_network_id {
                return Err(Rejection::new(
                    tx_id,
                    RejectCode::NetworkIdMismatch,
                    Some(format!(
                        "output {idx} network {} != {}",
                        output.address.network_id, params.expected_network_id
                    )),
                    ConsensusPhase::ScriptSources,
                    None,
                ));
            }
        }
        if tx.script_integrity_hash != crate::hash::EMPTY_NULL_ROOT {
            return Err(Rejection::new(
                tx_id,
                RejectCode::InvalidFieldType,
                Some(format!(
                    "script_integrity_hash mismatch: expected {} actual {} required_languages=",
                    hex::encode(crate::hash::EMPTY_NULL_ROOT),
                    hex::encode(tx.script_integrity_hash)
                )),
                ConsensusPhase::ScriptIntegrity,
                Some(RejectSubject::ScriptIntegrityHashMismatch),
            ));
        }
        let vm_fault =
            check_value_and_mint(tx, &schedule, &resolved_spent, params.coins_per_utxo_byte);
        return Ok(PreparedTxStateful {
            plutus_tasks: Vec::new(),
            value_and_mint_fault: vm_fault,
        });
    }

    // Full script discovery path:
    // Collect script source universe: reference scripts (in schedule order) BEFORE inline witnesses.
    let mut sources: Vec<ScriptSourceRef<'_>> =
        Vec::with_capacity(ref_script_outputs.len() + tx.script_witnesses.len());
    for out in &ref_script_outputs {
        let sr = out.script_ref.as_ref().unwrap();
        sources.push(ScriptSourceRef {
            inline_pos: None,
            language: sr.language,
            hash: sr.hash,
            script_bytes: &sr.script_bytes,
            native_script: sr.native_script.as_ref(),
        });
    }
    for (pos, wit) in tx.script_witnesses.iter().enumerate() {
        sources.push(ScriptSourceRef {
            inline_pos: Some(pos),
            language: wit.language,
            hash: wit.hash,
            script_bytes: &wit.script_bytes,
            native_script: wit.native_script.as_ref(),
        });
    }

    // Build purposes in exact machine order: spend, output scan, mint, observe, receive.
    let mut purposes: Vec<(ScriptPurpose, u8, u64)> = Vec::new();
    for (idx, (outref, out)) in resolved_spent.iter().enumerate() {
        if out.address.payment.kind == CredentialKind::Script {
            purposes.push((
                ScriptPurpose::Spend {
                    script_hash: out.address.payment.hash,
                    outref: *outref,
                },
                REDEEMER_TAG_SPEND,
                idx as u64,
            ));
        }
    }

    // Output scan: network ID check + protected output signer/script discovery.
    let mut protected_receiving_set: AHashSet<[u8; 28]> = AHashSet::new();
    for (idx, output) in tx.outputs.iter().enumerate() {
        if output.address.network_id as u64 != params.expected_network_id {
            return Err(Rejection::new(
                tx_id,
                RejectCode::NetworkIdMismatch,
                Some(format!(
                    "output {idx} network {} != {}",
                    output.address.network_id, params.expected_network_id
                )),
                ConsensusPhase::ScriptSources,
                None,
            ));
        }
        if !output.address.protected {
            continue;
        }
        match output.address.payment.kind {
            CredentialKind::PubKey => {
                if !tx.witness_key_set.contains(&output.address.payment.hash) {
                    return Err(Rejection::new(
                        tx_id,
                        RejectCode::MissingRequiredWitness,
                        Some(format!(
                            "missing witness for protected output signer {}",
                            hex::encode(output.address.payment.hash)
                        )),
                        ConsensusPhase::ScriptSources,
                        Some(RejectSubject::ProtectedOutputSignerMissing { index: idx as u64 }),
                    ));
                }
            }
            CredentialKind::Script => {
                protected_receiving_set.insert(output.address.payment.hash);
            }
        }
    }

    // Forced tx held output fault follows the leading valid outputs.
    if let Some(fault) = tx.held_output_fault {
        return Err(fault.to_rejection(tx_id));
    }

    // Mint purposes (in field-5 policy order).
    for (idx, &policy_id) in tx.mint_policies.iter().enumerate() {
        purposes.push((
            ScriptPurpose::Mint { policy_id },
            REDEEMER_TAG_MINT,
            idx as u64,
        ));
    }

    // Observer purposes (sorted ascending by raw bytes).
    let mut observers_sorted = tx.required_observers.clone();
    observers_sorted.sort();
    for (idx, &obs) in observers_sorted.iter().enumerate() {
        purposes.push((
            ScriptPurpose::Observe { script_hash: obs },
            REDEEMER_TAG_REWARD,
            idx as u64,
        ));
    }

    // Receive purposes (sorted ascending by raw bytes).
    let mut receiving_sorted: Vec<[u8; 28]> = protected_receiving_set.into_iter().collect();
    receiving_sorted.sort();
    for (idx, &rec) in receiving_sorted.iter().enumerate() {
        purposes.push((
            ScriptPurpose::Receive { script_hash: rec },
            REDEEMER_TAG_RECEIVING,
            idx as u64,
        ));
    }

    // Look up each purpose's script source and redeemer.
    struct DiscoveredExecution<'a> {
        purpose: ScriptPurpose,
        pointer_tag: u8,
        pointer_index: u64,
        source: &'a ScriptSourceRef<'a>,
        redeemer: Option<&'a LedgerRedeemer>,
    }

    let mut used_inline = vec![false; tx.script_witnesses.len()];
    let mut used_redeemers = vec![false; tx.redeemers.len()];
    let mut executions: Vec<DiscoveredExecution<'_>> = Vec::with_capacity(purposes.len());

    for (purpose, tag, pointer_index) in purposes {
        let target_hash = purpose.script_hash();
        let Some(src) = sources.iter().find(|s| s.hash == target_hash) else {
            return Err(Rejection::new(
                tx_id,
                RejectCode::MissingRequiredWitness,
                Some(format!(
                    "missing script source for {} {}",
                    purpose.label(),
                    hex::encode(target_hash)
                )),
                ConsensusPhase::ScriptSources,
                Some(RejectSubject::ScriptSourceMissing {
                    purpose_kind: purpose.purpose_kind(),
                    purpose_index: pointer_index,
                }),
            ));
        };
        if let Some(inline_pos) = src.inline_pos {
            used_inline[inline_pos] = true;
        }
        let redeemer = if src.language != ScriptLanguage::NativeCardano {
            let Some(ri) = tx
                .redeemers
                .iter()
                .position(|r| r.tag == tag && r.index == pointer_index)
            else {
                return Err(Rejection::new(
                    tx_id,
                    RejectCode::MissingRequiredWitness,
                    Some(format!(
                        "missing redeemer for {} {}",
                        purpose.label(),
                        hex::encode(target_hash)
                    )),
                    ConsensusPhase::ScriptSources,
                    Some(RejectSubject::RedeemerMissing {
                        purpose_kind: purpose.purpose_kind(),
                        purpose_index: pointer_index,
                    }),
                ));
            };
            used_redeemers[ri] = true;
            Some(&tx.redeemers[ri])
        } else {
            None
        };
        executions.push(DiscoveredExecution {
            purpose,
            pointer_tag: tag,
            pointer_index,
            source: src,
            redeemer,
        });
    }

    // Stage 11: Unused inline script witness audit (in field-6 order).
    for (pos, &used) in used_inline.iter().enumerate() {
        if !used {
            let wit = &tx.script_witnesses[pos];
            return Err(Rejection::new(
                tx_id,
                RejectCode::InvalidFieldType,
                Some(format!(
                    "extraneous script witness script_wit:{}",
                    wit.index
                )),
                ConsensusPhase::ScriptSources,
                Some(RejectSubject::UnusedScriptWitness {
                    index: wit.index as u64,
                }),
            ));
        }
    }

    // Stage 12: Unused redeemer audit (in raw field-8 order).
    for (ri, &used) in used_redeemers.iter().enumerate() {
        if !used {
            let red = &tx.redeemers[ri];
            return Err(Rejection::new(
                tx_id,
                RejectCode::InvalidFieldType,
                Some(format!("unused redeemer {}:{}", red.tag, red.index)),
                ConsensusPhase::ScriptSources,
                Some(RejectSubject::UnusedRedeemer { index: ri as u64 }),
            ));
        }
    }

    // --- Phase 10: NativeScripts ---
    for exec in &executions {
        if exec.source.language != ScriptLanguage::NativeCardano {
            continue;
        }
        let native = exec
            .source
            .native_script
            .expect("NativeCardano source has AST");
        if !verify_native_script(
            native,
            tx.validity_interval_start,
            tx.validity_interval_end,
            &tx.witness_key_set,
        ) {
            return Err(Rejection::new(
                tx_id,
                RejectCode::NativeScriptInvalid,
                Some(format!(
                    "native script verification failed for {} {}",
                    exec.purpose.label(),
                    hex::encode(exec.purpose.script_hash())
                )),
                ConsensusPhase::NativeScripts,
                Some(RejectSubject::ExecutionNativeScriptFalse {
                    purpose_kind: exec.purpose.purpose_kind(),
                    purpose_index: exec.pointer_index,
                }),
            ));
        }
    }

    // --- Phase 11: ScriptIntegrity ---
    let mut has_v3 = false;
    let mut has_mg = false;
    for exec in &executions {
        match exec.source.language {
            ScriptLanguage::PlutusV3 => has_v3 = true,
            ScriptLanguage::MidgardV1 => has_mg = true,
            ScriptLanguage::NativeCardano => {}
        }
    }
    let expected_sih = compute_script_integrity_hash(&tx.redeemer_witness_hash, has_v3, has_mg);
    if tx.script_integrity_hash != expected_sih {
        return Err(Rejection::new(
            tx_id,
            RejectCode::InvalidFieldType,
            Some(format!(
                "script_integrity_hash mismatch: expected {} actual {}",
                hex::encode(expected_sih),
                hex::encode(tx.script_integrity_hash)
            )),
            ConsensusPhase::ScriptIntegrity,
            Some(RejectSubject::ScriptIntegrityHashMismatch),
        ));
    }

    // --- Phase 12: Prepare PlutusV3 / MidgardV1 CEK execution tasks ---
    let mut plutus_tasks: Vec<PreparedPlutusTask> = Vec::new();
    let receive_forbidden = |exec: &DiscoveredExecution<'_>| {
        Rejection::new(
            tx_id,
            RejectCode::PlutusScriptInvalid,
            Some("ReceivingScript requires MidgardV1 context".to_string()),
            ConsensusPhase::Cek,
            Some(RejectSubject::ReceivePurposePlutusV3Forbidden {
                purpose_kind: exec.purpose.purpose_kind(),
                purpose_index: exec.pointer_index,
            }),
        )
    };
    if let Some(summary) = committed {
        use sha2::{Digest, Sha256};
        let mut seen = AHashSet::new();
        for exec in &executions {
            if exec.source.language == ScriptLanguage::NativeCardano {
                continue;
            }
            if exec.source.language == ScriptLanguage::PlutusV3
                && matches!(exec.purpose, ScriptPurpose::Receive { .. })
            {
                return Err(receive_forbidden(exec));
            }
            summary.runs += 1;
            // Phase A already bounds the sum of all redeemer steps.
            summary.cpu += exec
                .redeemer
                .expect("non-native execution has redeemer")
                .steps;
            summary.bytes += exec.source.script_bytes.len() as u64;
            if seen.insert(exec.source.script_bytes) {
                summary
                    .hashes
                    .push(Sha256::digest(exec.source.script_bytes).into());
            }
        }
    } else if has_v3 || has_mg {
        // Full replay executes earlier scripts before a forbidden receive.
        let spent_views: Vec<ResolvedInputView<'_>> = resolved_spent
            .iter()
            .map(|(outref, out)| ResolvedInputView {
                outref: *outref,
                output: out.as_ref(),
            })
            .collect();
        let ref_views: Vec<ResolvedInputView<'_>> = resolved_refs
            .iter()
            .map(|(outref, out)| ResolvedInputView {
                outref: *outref,
                output: out.as_ref(),
            })
            .collect();

        let mut signatories_sorted: Vec<[u8; 28]> = tx.witness_key_hashes.clone();
        signatories_sorted.sort();

        // Group mint assets by policy_id (already sorted strictly ascending by policy & name).
        let mut mint_grouped: Vec<ScriptContextMintPolicy<'_>> =
            Vec::with_capacity(tx.mint_policies.len());
        for asset in &tx.mint_assets {
            if let Some(last) = mint_grouped.last_mut() {
                if last.policy_id == asset.policy_id {
                    last.assets.push((&asset.asset_name, asset.quantity));
                    continue;
                }
            }
            mint_grouped.push(ScriptContextMintPolicy {
                policy_id: asset.policy_id,
                assets: vec![(&asset.asset_name, asset.quantity)],
            });
        }

        // Redeemer map entries in ledger (tag, index) ascending order.
        let mut redeemer_entries: Vec<ScriptContextRedeemerEntry<'_>> = executions
            .iter()
            .filter_map(|e| {
                e.redeemer.map(|r| ScriptContextRedeemerEntry {
                    purpose: &e.purpose,
                    redeemer: r,
                })
            })
            .collect();
        redeemer_entries.sort_by_key(|e| (e.redeemer.tag, e.redeemer.index));

        let ctx_view = ScriptContextView {
            tx_id,
            inputs: &spent_views,
            reference_inputs: &ref_views,
            outputs: &tx.outputs,
            fee: tx.fee,
            validity_interval_start: tx.validity_interval_start,
            validity_interval_end: tx.validity_interval_end,
            l1_slot_config: params.l1_slot_config,
            observers: &observers_sorted,
            signatories: &signatories_sorted,
            mint: &mint_grouped,
            redeemers: &redeemer_entries,
        };

        let v3_tx_info_cbor = if has_v3 {
            Some(Arc::new(encode_plutus_v3_tx_info_cbor(&ctx_view)))
        } else {
            None
        };
        let mg_tx_info_cbor = if has_mg {
            Some(Arc::new(encode_midgard_tx_info_cbor(&ctx_view)))
        } else {
            None
        };

        for (exec_idx, exec) in executions.iter().enumerate() {
            if exec.source.language == ScriptLanguage::NativeCardano {
                continue;
            }
            if exec.source.language == ScriptLanguage::PlutusV3
                && matches!(exec.purpose, ScriptPurpose::Receive { .. })
            {
                // If no prior Plutus tasks exist, reject immediately; otherwise run prior tasks
                // right here so an earlier failing script still wins deterministically.
                if !plutus_tasks.is_empty() {
                    execute_tx_plutus_tasks(&plutus_tasks, tx_id)?;
                }
                return Err(receive_forbidden(exec));
            }
            let redeemer = exec.redeemer.expect("non-native execution has redeemer");
            let decode_outcome =
                classify_stored_plutus_script(exec.source.language as u8, exec.source.script_bytes);
            let (flat_start, flat_len, phase2_class) = match decode_outcome {
                PlutusDecodeOutcome::Decoded {
                    flat_start,
                    flat_len,
                    phase2_class,
                } => (flat_start, flat_len, phase2_class),
                PlutusDecodeOutcome::Refused { class, bit_offset } => {
                    return Err(Rejection::new(
                        tx_id,
                        RejectCode::PlutusEvaluationUnavailable,
                        Some(format!(
                            "Phase B received undecodable Plutus script (class {class} at bit {bit_offset})"
                        )),
                        ConsensusPhase::Cek,
                        None,
                    ));
                }
            };
            let (tx_info_cbor, script_info_cbor) = match exec.source.language {
                ScriptLanguage::PlutusV3 => (
                    Arc::clone(v3_tx_info_cbor.as_ref().unwrap()),
                    encode_plutus_v3_script_info_cbor(&ctx_view, &exec.purpose),
                ),
                ScriptLanguage::MidgardV1 => (
                    Arc::clone(mg_tx_info_cbor.as_ref().unwrap()),
                    encode_midgard_script_info_cbor(&exec.purpose),
                ),
                ScriptLanguage::NativeCardano => unreachable!(),
            };
            let _ = exec.pointer_tag;
            plutus_tasks.push(PreparedPlutusTask {
                tx_index,
                exec_index: exec_idx,
                purpose_kind: exec.purpose.purpose_kind(),
                purpose_index: exec.pointer_index,
                purpose_label: exec.purpose.label(),
                script_hash: exec.purpose.script_hash(),
                language: exec.source.language,
                script_bytes: exec.source.script_bytes.to_vec(),
                flat_start,
                flat_len,
                phase2_class,
                tx_info_cbor,
                redeemer_cbor: redeemer.data_cbor.clone(),
                script_info_cbor,
                declared_cpu: redeemer.steps,
                declared_mem: redeemer.mem,
                enforce_budget: params.enforce_script_budget,
            });
        }
    }

    // --- Phase 13: ValueAndMint ---
    let vm_fault = check_value_and_mint(tx, &schedule, &resolved_spent, params.coins_per_utxo_byte);

    Ok(PreparedTxStateful {
        plutus_tasks,
        value_and_mint_fault: vm_fault,
    })
}

/// Exact Rust port of `checkValueAndMint` in `demo/midgard-validation/src/phase-b/value-and-mint.ts`.
fn check_value_and_mint(
    tx: &DecodedLedgerTx,
    schedule: &[SchedItem],
    resolved_spent: &[([u8; 38], Arc<DecodedOutput>)],
    coins_per_utxo_byte: u64,
) -> Option<Rejection> {
    let tx_id = tx.tx_id;
    let mut entries: usize = 0;
    let mut has_any_assets = !tx.mint_assets.is_empty();

    // 1. Stage 2: Input fold in input-resolution schedule order.
    let mut spend_cursor = 0usize;
    for (sched_idx, item) in schedule.iter().enumerate() {
        if !item.is_spend {
            continue;
        }
        let val = &resolved_spent[spend_cursor].1.value;
        spend_cursor += 1;
        let count = val.asset_count();
        if count > 0 {
            has_any_assets = true;
            if entries + count > MAX_DISTINCT_ASSET_COUNT {
                let asset_index = MAX_DISTINCT_ASSET_COUNT - entries;
                return Some(Rejection::new(
                    tx_id,
                    RejectCode::AssetCount,
                    Some(format!(
                        "schedule input[{sched_idx}] asset[{asset_index}] is an asset entry after {MAX_DISTINCT_ASSET_COUNT} have been folded"
                    )),
                    ConsensusPhase::ValueAndMint,
                    Some(RejectSubject::InputAssetAccumulationLimit {
                        index: sched_idx as u64,
                        asset_index: asset_index as u64,
                    }),
                ));
            }
            entries += count;
        }
    }

    // 2. Stage 3: Outputs in field order (min-ADA check then asset fold).
    for (out_idx, output) in tx.outputs.iter().enumerate() {
        let min_ada = min_ada_lovelace(coins_per_utxo_byte, output.raw_cbor.len());
        if (output.value.lovelace as u128) < min_ada {
            return Some(Rejection::new(
                tx_id,
                RejectCode::MinAda,
                Some(format!(
                    "output[{out_idx}] {} < {min_ada} for {} serialized bytes",
                    output.value.lovelace,
                    output.raw_cbor.len()
                )),
                ConsensusPhase::ValueAndMint,
                Some(RejectSubject::OutputBelowMinAda {
                    index: out_idx as u64,
                }),
            ));
        }
        let count = output.value.asset_count();
        if count > 0 {
            has_any_assets = true;
            if entries + count > MAX_DISTINCT_ASSET_COUNT {
                let asset_index = MAX_DISTINCT_ASSET_COUNT - entries;
                return Some(Rejection::new(
                    tx_id,
                    RejectCode::AssetCount,
                    Some(format!(
                        "output[{out_idx}] asset[{asset_index}] is an asset entry after {MAX_DISTINCT_ASSET_COUNT} have been folded"
                    )),
                    ConsensusPhase::ValueAndMint,
                    Some(RejectSubject::OutputAssetAccumulationLimit {
                        index: out_idx as u64,
                        asset_index: asset_index as u64,
                    }),
                ));
            }
            entries += count;
        }
    }

    // 3. Stage 4: Mint field assets in order.
    let mint_count = tx.mint_assets.len();
    if entries + mint_count > MAX_DISTINCT_ASSET_COUNT {
        let mint_idx = MAX_DISTINCT_ASSET_COUNT - entries;
        return Some(Rejection::new(
            tx_id,
            RejectCode::AssetCount,
            Some(format!(
                "mint[{mint_idx}] is an asset entry after {MAX_DISTINCT_ASSET_COUNT} have been folded"
            )),
            ConsensusPhase::ValueAndMint,
            Some(RejectSubject::MintAssetAccumulationLimit {
                index: mint_idx as u64,
            }),
        ));
    }

    // 4. Stage 5: Value preservation (`sum(spent) + mint - fee - sum(outputs) == 0`).
    let mut lovelace_delta: i128 = -(tx.fee as i128);
    for (_, out) in resolved_spent {
        lovelace_delta += out.value.lovelace as i128;
    }
    for out in &tx.outputs {
        lovelace_delta -= out.value.lovelace as i128;
    }
    if lovelace_delta != 0 {
        return Some(Rejection::new(
            tx_id,
            RejectCode::ValueNotPreserved,
            Some(format!(
                "equation mismatch: inputs - fee + mint - outputs = lovelace={lovelace_delta}"
            )),
            ConsensusPhase::ValueAndMint,
            None,
        ));
    }

    if has_any_assets {
        let mut asset_deltas: AHashMap<([u8; 28], &[u8]), i128> = AHashMap::new();
        for (_, out) in resolved_spent {
            for p in &out.value.policies {
                for (name, qty) in &p.assets {
                    *asset_deltas
                        .entry((p.policy_id, name.as_slice()))
                        .or_insert(0) += *qty as i128;
                }
            }
        }
        for m in &tx.mint_assets {
            *asset_deltas
                .entry((m.policy_id, m.asset_name.as_slice()))
                .or_insert(0) += m.quantity;
        }
        for out in &tx.outputs {
            for p in &out.value.policies {
                for (name, qty) in &p.assets {
                    *asset_deltas
                        .entry((p.policy_id, name.as_slice()))
                        .or_insert(0) -= *qty as i128;
                }
            }
        }
        if asset_deltas.values().any(|&v| v != 0) {
            return Some(Rejection::new(
                tx_id,
                RejectCode::ValueNotPreserved,
                Some("equation mismatch: multi-asset balance non-zero".to_string()),
                ConsensusPhase::ValueAndMint,
                None,
            ));
        }
    }

    None
}

/// Validates a single Phase-A transaction completely through Phase B (phases 8–14).
pub fn validate_tx_stateful<F, S>(
    tx_index: usize,
    tx: &DecodedLedgerTx,
    lookup_utxo: F,
    is_spent_by_accepted: S,
    params: StatefulParams,
) -> Result<Vec<ScriptExUnits>, Rejection>
where
    F: Fn(&[u8; 38]) -> Option<UtxoEntry>,
    S: Fn(&[u8; 38]) -> bool,
{
    let prepared = prepare_tx_stateful(
        tx_index,
        tx,
        lookup_utxo,
        is_spent_by_accepted,
        params,
        Preparation::Validate,
    )?;
    let ex_units = execute_tx_plutus_tasks(&prepared.plutus_tasks, tx.tx_id)?;
    if let Some(vm_fault) = prepared.value_and_mint_fault {
        return Err(vm_fault);
    }
    Ok(ex_units)
}

#[derive(Debug, Clone)]
pub struct AcceptedBatchTx {
    pub input_index: usize,
    pub tx_id: [u8; 32],
    pub fee: u64,
    pub script_ex_units: Vec<ScriptExUnits>,
}

#[derive(Debug, Clone)]
pub struct RejectedBatchTx {
    pub input_index: usize,
    pub rejection: Rejection,
}

pub struct StatefulBatchResult {
    /// Accepted transactions in exact deterministic application order (mirroring `runPhaseBValidationWithPatch`).
    pub accepted: Vec<AcceptedBatchTx>,
    /// Rejected transactions (Phase A + Phase B rejections).
    pub rejected: Vec<RejectedBatchTx>,
    pub total_fees: u64,
    pub total_cpu: u64,
    pub total_mem: u64,
    pub deleted_outrefs: Vec<Vec<u8>>,
    pub upserted_utxos: Vec<(Vec<u8>, Vec<u8>)>,
}

/// Runs full Phase A + Phase B stateful batch validation over `inputs` and `base_utxos`
/// using the exact dependency-depth & conflict-component algorithm of
/// `demo/midgard-validation/src/phase-b/validate-batch.ts`, parallelized via Rayon.
pub fn validate_batch_stateful(
    pool: &rayon::ThreadPool,
    inputs: &[StatelessTxInput<'_>],
    base_utxos: &AHashMap<Vec<u8>, UtxoEntry>,
    params: StatefulParams,
) -> StatefulBatchResult {
    let stateless_params = StatelessParams {
        expected_network_id: params.expected_network_id,
        min_fee_a: params.min_fee_a,
        min_fee_b: params.min_fee_b,
        skip_consensus_check: params.skip_consensus_check,
    };

    // 1. Parallel Phase A across all inputs.
    let phase_a_results = validate_batch_stateless(pool, inputs, stateless_params);
    let mut rejected: Vec<RejectedBatchTx> = Vec::new();
    let mut candidates: Vec<(usize, ValidatedPhaseATx)> = Vec::new();
    for (idx, res) in phase_a_results.into_iter().enumerate() {
        match res {
            Ok(valid) => candidates.push((idx, valid)),
            Err(rej) => rejected.push(RejectedBatchTx {
                input_index: idx,
                rejection: rej,
            }),
        }
    }

    if candidates.is_empty() {
        return StatefulBatchResult {
            accepted: Vec::new(),
            rejected,
            total_fees: 0,
            total_cpu: 0,
            total_mem: 0,
            deleted_outrefs: Vec::new(),
            upserted_utxos: Vec::new(),
        };
    }

    let n = candidates.len();
    // 2. Build intra-batch dependency graph (producer -> spender/referencer).
    let mut producer_by_outref: AHashMap<[u8; 38], usize> = AHashMap::new();
    for (i, (_, cand)) in candidates.iter().enumerate() {
        let tx = &cand.ledger_tx;
        for out_idx in 0..tx.outputs.len() {
            if let Ok(idx16) = u16::try_from(out_idx) {
                producer_by_outref.insert(encode_outref_38(&tx.tx_id, idx16), i);
            }
        }
    }

    let mut parents: Vec<Vec<usize>> = vec![Vec::new(); n];
    let mut children: Vec<Vec<usize>> = vec![Vec::new(); n];
    for (i, (_, cand)) in candidates.iter().enumerate() {
        let tx = &cand.ledger_tx;
        let mut pset = AHashSet::new();
        for outref in tx.spend_inputs.iter().chain(tx.reference_inputs.iter()) {
            if let Some(&p) = producer_by_outref.get(outref) {
                if p != i && pset.insert(p) {
                    parents[i].push(p);
                    children[p].push(i);
                }
            }
        }
    }

    // 3. Detect cycle nodes via Kahn's algorithm.
    let mut kahn_in: Vec<usize> = parents.iter().map(|p| p.len()).collect();
    let mut kahn_q: Vec<usize> = (0..n).filter(|&i| kahn_in[i] == 0).collect();
    let mut head = 0usize;
    while head < kahn_q.len() {
        let u = kahn_q[head];
        head += 1;
        for &v in &children[u] {
            kahn_in[v] -= 1;
            if kahn_in[v] == 0 {
                kahn_q.push(v);
            }
        }
    }

    #[derive(Clone, Copy, PartialEq, Eq)]
    enum Status {
        Pending,
        Accepted,
        Rejected,
    }
    let mut status = vec![Status::Pending; n];
    if head < n {
        for i in 0..n {
            if kahn_in[i] > 0 {
                status[i] = Status::Rejected;
                rejected.push(RejectedBatchTx {
                    input_index: candidates[i].0,
                    rejection: Rejection::new(
                        candidates[i].1.ledger_tx.tx_id,
                        RejectCode::DependencyCycle,
                        Some("transaction is part of a dependency cycle".to_string()),
                        ConsensusPhase::ResolveInputs,
                        None,
                    ),
                });
            }
        }
    }

    let mut indegree: Vec<usize> = (0..n)
        .map(|i| {
            parents[i]
                .iter()
                .filter(|&&p| status[p] == Status::Pending)
                .count()
        })
        .collect();
    let mut ready_queue: Vec<usize> = (0..n)
        .filter(|&i| status[i] == Status::Pending && indegree[i] == 0)
        .collect();

    let mut accepted: Vec<AcceptedBatchTx> = Vec::with_capacity(n);
    let mut spent_by_accepted: AHashSet<[u8; 38]> = AHashSet::new();
    let mut deleted_set: AHashSet<[u8; 38]> = AHashSet::new();
    let mut upserted_map: AHashMap<[u8; 38], Arc<DecodedOutput>> = AHashMap::new();
    let mut total_fees: u64 = 0;
    let mut total_cpu: u64 = 0;
    let mut total_mem: u64 = 0;

    // 4. Process rounds of ready candidates.
    while !ready_queue.is_empty() {
        ready_queue.sort_unstable();
        let ready: Vec<usize> = ready_queue
            .drain(..)
            .filter(|&i| status[i] == Status::Pending)
            .collect();
        if ready.is_empty() {
            continue;
        }

        // Build transitive conflict components (spend/spend and spend/ref union-find).
        let m = ready.len();
        let mut uf_parent: Vec<usize> = (0..m).collect();
        let mut uf_rank: Vec<u8> = vec![0; m];
        fn uf_find(p: &mut [usize], mut x: usize) -> usize {
            let mut root = x;
            while p[root] != root {
                root = p[root];
            }
            while p[x] != root {
                let nxt = p[x];
                p[x] = root;
                x = nxt;
            }
            root
        }
        fn uf_union(p: &mut [usize], r: &mut [u8], a: usize, b: usize) {
            let mut ra = uf_find(p, a);
            let mut rb = uf_find(p, b);
            if ra == rb {
                return;
            }
            if r[ra] < r[rb] {
                std::mem::swap(&mut ra, &mut rb);
            }
            p[rb] = ra;
            if r[ra] == r[rb] {
                r[ra] += 1;
            }
        }

        let mut spender_by_outref: AHashMap<[u8; 38], usize> = AHashMap::new();
        let mut refs_by_outref: AHashMap<[u8; 38], Vec<usize>> = AHashMap::new();
        for (local_idx, &node_idx) in ready.iter().enumerate() {
            let tx = &candidates[node_idx].1.ledger_tx;
            for &outref in &tx.spend_inputs {
                if let Some(&prev_spender) = spender_by_outref.get(&outref) {
                    uf_union(&mut uf_parent, &mut uf_rank, local_idx, prev_spender);
                }
                if let Some(referencers) = refs_by_outref.get(&outref) {
                    for &r_idx in referencers {
                        uf_union(&mut uf_parent, &mut uf_rank, local_idx, r_idx);
                    }
                }
                spender_by_outref.insert(outref, local_idx);
            }
            for &outref in &tx.reference_inputs {
                if let Some(&prev_spender) = spender_by_outref.get(&outref) {
                    uf_union(&mut uf_parent, &mut uf_rank, local_idx, prev_spender);
                }
                refs_by_outref.entry(outref).or_default().push(local_idx);
            }
        }

        let mut comp_by_root: AHashMap<usize, Vec<usize>> = AHashMap::new();
        for (local_idx, &node_idx) in ready.iter().enumerate() {
            let root = uf_find(&mut uf_parent, local_idx);
            comp_by_root.entry(root).or_default().push(node_idx);
        }
        let components: Vec<Vec<usize>> = comp_by_root.into_values().collect();

        // Execute all conflict components IN PARALLEL across Rayon!
        let eval_component =
            |comp: &Vec<usize>| -> Vec<(usize, Result<Vec<ScriptExUnits>, Rejection>)> {
                let mut comp_spent: AHashSet<[u8; 38]> = AHashSet::new();
                let mut out = Vec::with_capacity(comp.len());
                for &node_idx in comp {
                    let tx = &candidates[node_idx].1.ledger_tx;
                    let res = validate_tx_stateful(
                        candidates[node_idx].0,
                        tx,
                        |outref| {
                            if comp_spent.contains(outref) || spent_by_accepted.contains(outref) {
                                return None;
                            }
                            if deleted_set.contains(outref) {
                                return None;
                            }
                            if let Some(up) = upserted_map.get(outref) {
                                return Some(UtxoEntry::Decoded(Arc::clone(up)));
                            }
                            base_utxos.get(outref.as_slice()).cloned()
                        },
                        |outref| comp_spent.contains(outref) || spent_by_accepted.contains(outref),
                        params,
                    );
                    if res.is_ok() {
                        for &outref in &tx.spend_inputs {
                            comp_spent.insert(outref);
                        }
                    }
                    out.push((node_idx, res));
                }
                out
            };

        let mut decisions: Vec<(usize, Result<Vec<ScriptExUnits>, Rejection>)> =
            if components.len() <= 2 {
                components.iter().flat_map(eval_component).collect()
            } else {
                pool.install(|| components.par_iter().flat_map(eval_component).collect())
            };
        decisions.sort_unstable_by_key(|(node_idx, _)| *node_idx);

        // Apply round decisions in candidate index order.
        for (node_idx, decision) in decisions {
            if status[node_idx] != Status::Pending {
                continue;
            }
            match decision {
                Err(rej) => {
                    status[node_idx] = Status::Rejected;
                    rejected.push(RejectedBatchTx {
                        input_index: candidates[node_idx].0,
                        rejection: rej,
                    });
                    // Cascade-reject descendants in BFS order.
                    let root_tx_id_hex = hex::encode(candidates[node_idx].1.ledger_tx.tx_id);
                    let mut bfs = children[node_idx].clone();
                    let mut bhead = 0usize;
                    while bhead < bfs.len() {
                        let child = bfs[bhead];
                        bhead += 1;
                        if status[child] != Status::Pending {
                            continue;
                        }
                        status[child] = Status::Rejected;
                        rejected.push(RejectedBatchTx {
                            input_index: candidates[child].0,
                            rejection: Rejection::new(
                                candidates[child].1.ledger_tx.tx_id,
                                RejectCode::DependsOnRejectedTx,
                                Some(format!("depends on rejected tx {root_tx_id_hex}")),
                                ConsensusPhase::ResolveInputs,
                                None,
                            ),
                        });
                        bfs.extend_from_slice(&children[child]);
                    }
                }
                Ok(ex_units) => {
                    status[node_idx] = Status::Accepted;
                    let tx = &candidates[node_idx].1.ledger_tx;
                    for u in &ex_units {
                        total_cpu = total_cpu.saturating_add(u.cpu);
                        total_mem = total_mem.saturating_add(u.mem);
                    }
                    total_fees = total_fees.saturating_add(tx.fee);
                    accepted.push(AcceptedBatchTx {
                        input_index: candidates[node_idx].0,
                        tx_id: tx.tx_id,
                        fee: tx.fee,
                        script_ex_units: ex_units,
                    });
                    for &outref in &tx.spend_inputs {
                        spent_by_accepted.insert(outref);
                        deleted_set.insert(outref);
                        upserted_map.remove(&outref);
                    }
                    for (out_idx, output) in tx.outputs.iter().enumerate() {
                        if let Ok(idx16) = u16::try_from(out_idx) {
                            let outref = encode_outref_38(&tx.tx_id, idx16);
                            deleted_set.remove(&outref);
                            upserted_map.insert(outref, Arc::new(output.clone()));
                        }
                    }
                    for &child in &children[node_idx] {
                        if status[child] != Status::Pending {
                            continue;
                        }
                        indegree[child] = indegree[child].saturating_sub(1);
                        if indegree[child] == 0 {
                            ready_queue.push(child);
                        }
                    }
                }
            }
        }
    }

    // Any remaining pending nodes had a rejected ancestor.
    for i in 0..n {
        if status[i] == Status::Pending {
            status[i] = Status::Rejected;
            rejected.push(RejectedBatchTx {
                input_index: candidates[i].0,
                rejection: Rejection::new(
                    candidates[i].1.ledger_tx.tx_id,
                    RejectCode::DependsOnRejectedTx,
                    Some("dependency chain unresolved due to rejected ancestor".to_string()),
                    ConsensusPhase::ResolveInputs,
                    None,
                ),
            });
        }
    }

    let mut deleted_outrefs: Vec<Vec<u8>> = deleted_set.into_iter().map(|k| k.to_vec()).collect();
    deleted_outrefs.sort();
    let mut upserted_utxos: Vec<(Vec<u8>, Vec<u8>)> = upserted_map
        .into_iter()
        .map(|(k, v)| (k.to_vec(), v.raw_cbor.clone()))
        .collect();
    upserted_utxos.sort_by(|a, b| a.0.cmp(&b.0));

    StatefulBatchResult {
        accepted,
        rejected,
        total_fees,
        total_cpu,
        total_mem,
        deleted_outrefs,
        upserted_utxos,
    }
}

/// Packs `StatefulBatchResult` into our compact binary wire format.
pub fn pack_stateful_batch_result(res: &StatefulBatchResult, include_deltas: bool) -> Vec<u8> {
    let mut out = Vec::with_capacity(64 + res.accepted.len() * 48 + res.rejected.len() * 64);
    out.extend_from_slice(&(res.accepted.len() as u32).to_le_bytes());
    out.extend_from_slice(&(res.rejected.len() as u32).to_le_bytes());
    out.extend_from_slice(&res.total_fees.to_le_bytes());
    out.extend_from_slice(&res.total_cpu.to_le_bytes());
    out.extend_from_slice(&res.total_mem.to_le_bytes());

    for acc in &res.accepted {
        out.extend_from_slice(&(acc.input_index as u32).to_le_bytes());
        out.extend_from_slice(&acc.tx_id);
        out.extend_from_slice(&acc.fee.to_le_bytes());
        out.extend_from_slice(&(acc.script_ex_units.len() as u32).to_le_bytes());
        for u in &acc.script_ex_units {
            out.extend_from_slice(&u.cpu.to_le_bytes());
            out.extend_from_slice(&u.mem.to_le_bytes());
        }
    }

    for rej in &res.rejected {
        out.extend_from_slice(&(rej.input_index as u32).to_le_bytes());
        out.extend_from_slice(&rej.rejection.tx_id);
        rej.rejection.encode_wire(&mut out);
    }

    if include_deltas {
        out.push(1);
        out.extend_from_slice(&(res.deleted_outrefs.len() as u32).to_le_bytes());
        for k in &res.deleted_outrefs {
            out.extend_from_slice(&(k.len() as u16).to_le_bytes());
            out.extend_from_slice(k);
        }
        out.extend_from_slice(&(res.upserted_utxos.len() as u32).to_le_bytes());
        for (k, v) in &res.upserted_utxos {
            out.extend_from_slice(&(k.len() as u16).to_le_bytes());
            out.extend_from_slice(k);
            out.extend_from_slice(&(v.len() as u32).to_le_bytes());
            out.extend_from_slice(v);
        }
    } else {
        out.push(0);
    }

    out
}

// The TypeScript differential pins the same transactions, input snapshot
// and SHA-256 digests. A same-sized context change need not affect ExUnits.
#[test]
fn script_context_bytes_match_typescript() {
    use crate::{stateless::validate_phase_a_single, tx_v1::SourceKind};
    use sha2::{Digest, Sha256};
    let mut cases = include_str!("context-cases.txt").split("\n\n");
    let pair = |line: &str| {
        let (key, value) = line.split_once(' ').unwrap();
        (hex::decode(key).unwrap(), hex::decode(value).unwrap())
    };
    let txs = cases.next().unwrap().lines().map(pair);
    let utxos: AHashMap<_, _> = cases
        .next()
        .unwrap()
        .lines()
        .map(pair)
        .map(|(key, output)| (key, UtxoEntry::Raw(output.into())))
        .collect();
    let params = StatefulParams {
        now_cardano_slot_no: 100,
        l1_slot_config: L1SlotConfig {
            zero_time: 1_655_769_600_000,
            zero_slot: 86_400,
            slot_length: 1000,
        },
        ..Default::default()
    };
    let mut actual = Vec::new();
    for (i, (id, cbor)) in txs.enumerate() {
        let input = StatelessTxInput {
            source_kind: SourceKind::Normal,
            expected_tx_id: Some(id.try_into().unwrap()),
            expected_l2_source_value: None,
            tx_cbor: &cbor,
        };
        let tx = validate_phase_a_single(
            input,
            StatelessParams {
                expected_network_id: 0,
                min_fee_a: 0,
                min_fee_b: 0,
                skip_consensus_check: false,
            },
        )
        .unwrap()
        .ledger_tx;
        let prepared = prepare_tx_stateful(
            i,
            &tx,
            |key| utxos.get(key.as_slice()).cloned(),
            |_| false,
            params,
            Preparation::Validate,
        )
        .unwrap();
        for task in &prepared.plutus_tasks {
            let context = task_context(task, tx.tx_id, None).unwrap();
            let bytes = context.encode_fragment().unwrap();
            actual.push(hex::encode(Sha256::digest(bytes)));
        }
    }
    assert_eq!(actual, cases.next().unwrap().lines().collect::<Vec<_>>());
}
