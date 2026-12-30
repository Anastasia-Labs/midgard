//! Phase A stateless validation (`ValidationMachineV1` phases 1–7) with
//! Rayon-parallel batch execution (`check_batch_stateless`).
//!
//! Mirrors `demo/midgard-validation/src/phase-a.validate-phase-asingle.ts`,
//! `phase-a.validate-input-sets.ts`, `phase-a.input-set-merge.ts`, and
//! `phase-a.validate-script-rules.ts` bit-for-bit.

use std::sync::Arc;

use ahash::AHashSet;
use rayon::prelude::*;

use crate::cbor::decode_field_preimage;
use crate::ed25519::verify_ledger_ed25519;
use crate::hash::{blake2b_224_prefixed, EMPTY_NULL_ROOT};
use crate::native_script::{
    decode_versioned_script, parse_versioned_script_envelope, verify_native_script, ScriptLanguage,
};
use crate::plutus_decode::{classify_stored_plutus_script, PlutusDecodeOutcome};
use crate::reject::{ConsensusPhase, RejectCode, RejectSubject, Rejection};
use crate::tx_v1::{
    check_canonical_field_order_and_output_bound, check_consensus_limits,
    classify_forced_output_item, decode_midgard_tx_output, decode_mint_field, decode_observer_item,
    decode_outref_38, decode_raw_envelope, decode_redeemer_item, decode_vkey_witness_item,
    extract_tx_outrefs, locate_first_witness_script_fault, DecodedLedgerTx, DecodedOutput,
    ForcedOutputFault, RawEnvelope, ScriptWitness, SourceKind, WitnessScriptFault,
    WitnessScriptFaultClass, MAX_TX_EXECUTION_CPU, MAX_TX_EXECUTION_MEM,
};

#[derive(Debug, Clone, Copy)]
pub struct StatelessParams {
    pub expected_network_id: u64,
    pub min_fee_a: u64,
    pub min_fee_b: u64,
    pub skip_consensus_check: bool,
}

#[derive(Debug, Clone, Copy)]
pub struct StatelessTxInput<'a> {
    pub source_kind: SourceKind,
    pub expected_tx_id: Option<[u8; 32]>,
    pub expected_l2_source_value: Option<&'a [u8]>,
    pub tx_cbor: &'a [u8],
}

pub struct ValidatedPhaseATx<'a> {
    pub ledger_tx: DecodedLedgerTx<'a>,
    pub requires_local_script_discovery: bool,
}

/// Exact Rust port of `runInputSetMerge` in `demo/midgard-validation/src/phase-a.input-set-merge.ts`.
pub fn run_input_set_merge(
    spend: &[[u8; 38]],
    reference: &[[u8; 38]],
) -> Option<([u8; 38], (u64, u64), (u64, u64))> {
    let spend_len = spend.len();
    let ref_len = reference.len();
    let mut spend_count: isize = if spend_len == 0 { 0 } else { -1 };
    let mut ref_count: isize = if ref_len == 0 { 0 } else { -1 };
    let mut spend_seen: usize = 0;
    let mut ref_seen: usize = 0;
    let mut last_key: Option<[u8; 38]> = None;
    let mut last_field: usize = 0;
    let mut last_item: usize = 0;
    let mut cached_other_head: Option<[u8; 38]> = None;

    loop {
        let field: usize = if last_key.is_none() {
            if cached_other_head.is_none() {
                0
            } else {
                1
            }
        } else if last_field == 0 {
            if (spend_seen as isize) < spend_count {
                0
            } else {
                1
            }
        } else if (ref_seen as isize) < ref_count {
            1
        } else {
            0
        };

        let items = if field == 0 { spend } else { reference };
        let seen = if field == 0 { spend_seen } else { ref_seen };
        let item_index = items.len() - seen - 1;
        let opened = (field, item_index);
        let key = items[item_index];
        if field == 0 {
            spend_count = spend_len as isize;
        } else {
            ref_count = ref_len as isize;
        }

        if last_key.is_none() && cached_other_head.is_none() && ref_count != 0 {
            cached_other_head = Some(key);
            continue;
        }

        let order = match cached_other_head {
            None => std::cmp::Ordering::Greater, // non-empty key > empty
            Some(ref other) => key.cmp(other),
        };
        let other_field = 1 - field;
        let other_seen = if other_field == 0 {
            spend_seen
        } else {
            ref_seen
        };
        let other_len = if other_field == 0 { spend_len } else { ref_len };
        let cached_pos = (
            other_field,
            other_len.saturating_sub(other_seen).saturating_sub(1),
        );

        let (consumed_key, consumed_pos) = if order == std::cmp::Ordering::Greater {
            (key, opened)
        } else {
            (cached_other_head.unwrap(), cached_pos)
        };

        if last_key == Some(consumed_key) {
            return Some((
                consumed_key,
                (last_field as u64, last_item as u64),
                (consumed_pos.0 as u64, consumed_pos.1 as u64),
            ));
        }
        if order == std::cmp::Ordering::Equal {
            let (first, second) = if field == 0 {
                (opened, cached_pos)
            } else {
                (cached_pos, opened)
            };
            return Some((
                key,
                (first.0 as u64, first.1 as u64),
                (second.0 as u64, second.1 as u64),
            ));
        }

        let consumed_field = consumed_pos.0;
        if consumed_field == 0 {
            spend_seen += 1;
        } else {
            ref_seen += 1;
        }
        let consumed_count = if consumed_field == 0 {
            spend_count as usize
        } else {
            ref_count as usize
        };
        let consumed_seen = if consumed_field == 0 {
            spend_seen
        } else {
            ref_seen
        };

        last_key = Some(consumed_key);
        last_field = consumed_field;
        last_item = consumed_count - consumed_seen;
        cached_other_head = if consumed_seen == consumed_count {
            None
        } else if order == std::cmp::Ordering::Greater {
            cached_other_head
        } else {
            Some(key)
        };

        if spend_seen == spend_len && ref_seen == ref_len {
            return None;
        }
    }
}

fn script_item_rejection(tx_id: [u8; 32], fault: WitnessScriptFault) -> Rejection {
    let subject = match fault.class {
        WitnessScriptFaultClass::HeaderMalformed => RejectSubject::WitnessScriptHeaderMalformed {
            index: fault.item_index as u64,
        },
        WitnessScriptFaultClass::NativeMalformed => RejectSubject::WitnessNativeScriptMalformed {
            index: fault.item_index as u64,
        },
    };
    Rejection::new(
        tx_id,
        RejectCode::InvalidFieldType,
        Some(format!(
            "script witness {} is not a canonical versioned script",
            fault.item_index
        )),
        ConsensusPhase::PhaseANativeScripts,
        Some(subject),
    )
}

fn decode_non_script_fields<'a>(
    envelope: &RawEnvelope<'_>,
    field_items: &[Vec<&'a [u8]>; 9],
    precomputed_vkey_hashes: &[[u8; 28]],
    output_limit: Option<usize>,
) -> Result<
    (
        Vec<[u8; 38]>,
        Vec<[u8; 38]>,
        Vec<Arc<DecodedOutput<'a>>>,
        Vec<[u8; 28]>,
        Vec<[u8; 28]>,
        Vec<crate::tx_v1::MintAsset<'a>>,
        Vec<[u8; 28]>,
        Vec<crate::tx_v1::VKeyWitness>,
        Vec<[u8; 28]>,
        AHashSet<[u8; 28]>,
        Vec<crate::tx_v1::LedgerRedeemer<'a>>,
    ),
    (RejectCode, String, Option<RejectSubject>),
> {
    // 0: spend_inputs
    let mut spend_inputs = Vec::with_capacity(field_items[0].len());
    for item in &field_items[0] {
        let (raw, _, _) =
            decode_outref_38(item).map_err(|e| (RejectCode::InvalidFieldType, e.message, None))?;
        spend_inputs.push(raw);
    }

    // 1: reference_inputs
    let mut reference_inputs = Vec::with_capacity(field_items[1].len());
    for item in &field_items[1] {
        let (raw, _, _) =
            decode_outref_38(item).map_err(|e| (RejectCode::InvalidFieldType, e.message, None))?;
        reference_inputs.push(raw);
    }

    // 2: outputs (up to output_limit for forced txs with held output fault)
    let out_count = output_limit
        .map(|l| l.min(field_items[2].len()))
        .unwrap_or(field_items[2].len());
    let mut outputs = Vec::with_capacity(out_count);
    for (idx, item) in field_items[2].iter().take(out_count).enumerate() {
        match decode_midgard_tx_output(item) {
            Ok(out) => outputs.push(Arc::new(out)),
            Err(_) => {
                return Err((
                    RejectCode::InvalidOutput,
                    format!("failed to decode output[{idx}]"),
                    Some(RejectSubject::OutputNonCanonical { index: idx as u64 }),
                ));
            }
        }
    }

    // 3: required_observers
    let mut required_observers = Vec::with_capacity(field_items[3].len());
    for item in &field_items[3] {
        let obs = decode_observer_item(item)
            .map_err(|e| (RejectCode::InvalidFieldType, e.message, None))?;
        required_observers.push(obs);
    }

    // 4: required_signers
    let mut required_signers = Vec::with_capacity(field_items[4].len());
    for item in &field_items[4] {
        let hash: [u8; 28] = (*item).try_into().map_err(|_| {
            (
                RejectCode::InvalidFieldType,
                "required signer must be 28 bytes".to_string(),
                None,
            )
        })?;
        required_signers.push(hash);
    }

    // 5: mint
    let (mint_assets, mint_policies) = decode_mint_field(&field_items[5])
        .map_err(|e| (RejectCode::InvalidFieldType, e.message, None))?;

    // 7: addr_tx_wits
    let mut vkey_witnesses = Vec::with_capacity(field_items[7].len());
    let mut witness_key_hashes = Vec::with_capacity(field_items[7].len());
    let mut witness_key_set = AHashSet::with_capacity(field_items[7].len());
    for (idx, item) in field_items[7].iter().enumerate() {
        let wit = decode_vkey_witness_item(item, idx, precomputed_vkey_hashes.get(idx).copied())
            .map_err(|e| (RejectCode::InvalidFieldType, e.message, None))?;
        if witness_key_set.insert(wit.key_hash) {
            witness_key_hashes.push(wit.key_hash);
        }
        vkey_witnesses.push(wit);
    }

    // 8: redeemers (canonical Data required for both sources in decodeRedeemers)
    let mut redeemers = Vec::with_capacity(field_items[8].len());
    for item in &field_items[8] {
        let red = decode_redeemer_item(item, true)
            .map_err(|e| (RejectCode::InvalidFieldType, e.message, None))?;
        redeemers.push(red);
    }

    let _ = envelope;
    Ok((
        spend_inputs,
        reference_inputs,
        outputs,
        required_observers,
        required_signers,
        mint_assets,
        mint_policies,
        vkey_witnesses,
        witness_key_hashes,
        witness_key_set,
        redeemers,
    ))
}

/// Validates a single transaction through Phase A (`ValidationMachineV1` phases 1–7).
pub fn validate_phase_a_single(
    input: StatelessTxInput<'_>,
    params: StatelessParams,
) -> Result<ValidatedPhaseATx<'_>, Rejection> {
    let forced = input.source_kind == SourceKind::Forced;
    let fallback_tx_id = input.expected_tx_id.unwrap_or([0u8; 32]);

    // 1. Decode outer canonical envelope.
    let envelope = match decode_raw_envelope(input.tx_cbor, input.source_kind) {
        Ok(env) => env,
        Err(e) => {
            return Err(Rejection::new(
                fallback_tx_id,
                RejectCode::CborDeserialization,
                Some(e.message),
                ConsensusPhase::CanonicalDecode,
                None,
            ));
        }
    };
    let report_tx_id = input.expected_tx_id.unwrap_or(envelope.tx_id);

    // 2. Decode all 9 §5.1 field preimage envelopes once.
    let parsed_field_results: [Result<Vec<&[u8]>, crate::cbor::CborError>; 9] =
        std::array::from_fn(|idx| decode_field_preimage(envelope.fields[idx]));

    // 3. CanonicalDecode item refusals: field order (0/1/7) then oversized output (2).
    let field_check = check_canonical_field_order_and_output_bound(&parsed_field_results);
    if let Some((field_idx, item_idx, is_oversized)) = field_check.fault {
        let detail = if is_oversized {
            format!("output[{item_idx}] exceeds the declared canonical output preimage bound")
        } else {
            format!("field[{field_idx}].item[{item_idx}] is out of canonical order")
        };
        return Err(Rejection::new(
            report_tx_id,
            RejectCode::InvalidFieldType,
            Some(detail),
            ConsensusPhase::CanonicalDecode,
            Some(RejectSubject::FieldItemWidthIllegal {
                field_index: field_idx as u64,
                item_index: item_idx as u64,
            }),
        ));
    }

    let mut parsed_fields: [Vec<&[u8]>; 9] = Default::default();
    for (idx, res) in parsed_field_results.into_iter().enumerate() {
        match res {
            Ok(items) => parsed_fields[idx] = items,
            Err(e) => {
                return Err(Rejection::new(
                    report_tx_id,
                    RejectCode::CborDeserialization,
                    Some(e.message),
                    ConsensusPhase::CanonicalDecode,
                    None,
                ));
            }
        }
    }

    // 4. For forced txs, locate first faulty output so Phase B rejects it at ScriptSources.
    let held_output_fault: Option<ForcedOutputFault> = if forced {
        parsed_fields[2]
            .iter()
            .enumerate()
            .find_map(|(i, item)| classify_forced_output_item(i, item))
    } else {
        None
    };
    let output_limit = held_output_fault.map(|f| f.item_index);

    // 5. Decode all non-script fields first.
    let (
        spend_inputs,
        reference_inputs,
        outputs,
        required_observers,
        required_signers,
        mint_assets,
        mint_policies,
        vkey_witnesses,
        witness_key_hashes,
        witness_key_set,
        redeemers,
    ) = match decode_non_script_fields(
        &envelope,
        &parsed_fields,
        &field_check.vkey_hashes,
        output_limit,
    ) {
        Ok(tuple) => tuple,
        Err((code, detail, subject)) => {
            // Mirror validatePhaseASingleFromBytes: if a forced tx has a script fault
            // while a non-script field failed? No, non-script decode errors reject at canonicalDecode.
            return Err(Rejection::new(
                report_tx_id,
                code,
                Some(detail),
                ConsensusPhase::CanonicalDecode,
                subject,
            ));
        }
    };

    // 6. Decode field 6 (script_tx_wits), handling malformed-native-witness projection
    // and forced-tx held script faults identically to `phase-a.validate-phase-asingle.ts`.
    let mut script_witnesses = Vec::with_capacity(parsed_fields[6].len());
    let mut is_raw_projection = false;
    let mut held_script_fault: Option<WitnessScriptFault> = None;
    let mut has_plutus_witness = false;

    let mut script_decode_ok = true;
    for (index, item) in parsed_fields[6].iter().enumerate() {
        match decode_versioned_script(item) {
            Ok(vs) => {
                if vs.language != ScriptLanguage::NativeCardano {
                    has_plutus_witness = true;
                }
                script_witnesses.push(ScriptWitness {
                    index,
                    language: vs.language,
                    script_bytes: vs.script_bytes,
                    hash: vs.hash,
                    native_script: vs.native_script,
                    malformed_native: false,
                });
            }
            Err(_) => {
                script_decode_ok = false;
                break;
            }
        }
    }

    if !script_decode_ok {
        script_witnesses.clear();
        has_plutus_witness = false;

        // Check Case 1: malformed native witness envelope projection (all field-6 headers valid,
        // first faulty item is nativeMalformed).
        let first_fault = locate_first_witness_script_fault(&parsed_fields[6]);
        let all_headers_valid = parsed_fields[6]
            .iter()
            .all(|item| parse_versioned_script_envelope(item).is_some());

        if all_headers_valid
            && matches!(
                first_fault,
                Some(WitnessScriptFault {
                    class: WitnessScriptFaultClass::NativeMalformed,
                    ..
                })
            )
        {
            is_raw_projection = true;
            for (index, item) in parsed_fields[6].iter().enumerate() {
                let (lang, payload) = parse_versioned_script_envelope(item).unwrap();
                let hash = blake2b_224_prefixed(lang.hash_prefix(), payload);
                if lang != ScriptLanguage::NativeCardano {
                    has_plutus_witness = true;
                }
                let (native_script, malformed_native) = if lang == ScriptLanguage::NativeCardano {
                    match crate::native_script::decode_native_script(payload) {
                        Ok(ns) => (Some(ns), false),
                        Err(_) => (None, true),
                    }
                } else {
                    (None, false)
                };
                script_witnesses.push(ScriptWitness {
                    index,
                    language: lang,
                    script_bytes: payload,
                    hash,
                    native_script,
                    malformed_native,
                });
            }
        } else if forced {
            if let Some(fault) = first_fault {
                let prefix_headers_ok = parsed_fields[6][..fault.item_index]
                    .iter()
                    .all(|item| parse_versioned_script_envelope(item).is_some());
                if prefix_headers_ok {
                    is_raw_projection = true;
                    held_script_fault = Some(fault);
                    for (index, item) in parsed_fields[6][..fault.item_index].iter().enumerate() {
                        let (lang, payload) = parse_versioned_script_envelope(item).unwrap();
                        let hash = blake2b_224_prefixed(lang.hash_prefix(), payload);
                        if lang != ScriptLanguage::NativeCardano {
                            has_plutus_witness = true;
                        }
                        let (native_script, malformed_native) =
                            if lang == ScriptLanguage::NativeCardano {
                                match crate::native_script::decode_native_script(payload) {
                                    Ok(ns) => (Some(ns), false),
                                    Err(_) => (None, true),
                                }
                            } else {
                                (None, false)
                            };
                        script_witnesses.push(ScriptWitness {
                            index,
                            language: lang,
                            script_bytes: payload,
                            hash,
                            native_script,
                            malformed_native,
                        });
                    }
                } else {
                    return Err(Rejection::new(
                        report_tx_id,
                        RejectCode::InvalidFieldType,
                        Some(format!(
                            "script witness {} is not a canonical versioned script",
                            fault.item_index
                        )),
                        ConsensusPhase::CanonicalDecode,
                        script_item_rejection(report_tx_id, fault).subject,
                    ));
                }
            } else {
                return Err(Rejection::new(
                    report_tx_id,
                    RejectCode::InvalidFieldType,
                    Some("script_tx_wits is not a canonical versioned script list".to_string()),
                    ConsensusPhase::CanonicalDecode,
                    None,
                ));
            }
        } else {
            return Err(Rejection::new(
                report_tx_id,
                RejectCode::InvalidFieldType,
                Some("script_tx_wits is not a canonical versioned script list".to_string()),
                ConsensusPhase::CanonicalDecode,
                None,
            ));
        }
    }

    let requires_plutus_evaluation = has_plutus_witness
        || !redeemers.is_empty()
        || envelope.script_integrity_hash != EMPTY_NULL_ROOT;

    let ledger_tx = DecodedLedgerTx {
        source_kind: input.source_kind,
        tx_id: envelope.tx_id,
        validity: envelope.validity,
        fee: envelope.fee,
        network_id: envelope.network_id(),
        validity_interval_start: envelope.validity_interval_start,
        validity_interval_end: envelope.validity_interval_end,
        script_integrity_hash: envelope.script_integrity_hash,
        auxiliary_data_hash: envelope.auxiliary_data_hash,
        spend_inputs,
        reference_inputs,
        outputs,
        required_signers,
        required_observers,
        mint_assets,
        mint_policies,
        vkey_witnesses,
        witness_key_hashes,
        witness_key_set,
        script_witnesses,
        redeemers,
        redeemer_witness_hash: envelope.field_hashes[8],
        requires_plutus_evaluation,
        held_output_fault,
    };

    // --- Phase A after decode (`validatePhaseAAfterDecode`) ---

    // 7. Compact binding: queued tx_id and optional L2 source value commitment must match
    // derived native envelope BEFORE Phases 3–7.
    if let Some(expected) = input.expected_tx_id {
        if expected != ledger_tx.tx_id {
            return Err(Rejection::new(
                expected,
                RejectCode::TxHashMismatch,
                Some(format!(
                    "queued tx_id {} != native {}",
                    hex::encode(expected),
                    hex::encode(ledger_tx.tx_id)
                )),
                ConsensusPhase::CompactBinding,
                None,
            ));
        }
    }
    if let Some(expected_src) = input.expected_l2_source_value {
        let actual_src = envelope.encode_l2_source_value();
        if actual_src.as_slice() != expected_src {
            return Err(Rejection::new(
                ledger_tx.tx_id,
                RejectCode::TxHashMismatch,
                Some("foreign transaction preimage source mismatch".to_string()),
                ConsensusPhase::CompactBinding,
                None,
            ));
        }
    }

    let tx_id = ledger_tx.tx_id;

    // 8. Consensus profile proof-fit bounds (normal non-projected txs).
    if !forced && !is_raw_projection && !params.skip_consensus_check {
        if let Some((code, detail)) =
            check_consensus_limits(&envelope, input.tx_cbor.len(), &ledger_tx)
        {
            return Err(Rejection::new(
                tx_id,
                code,
                Some(detail),
                ConsensusPhase::CanonicalDecode,
                None,
            ));
        }
    }

    // 9. Static ledger rules: network_id and min_fee.
    if let Some(net) = ledger_tx.network_id {
        if net != params.expected_network_id {
            return Err(Rejection::new(
                tx_id,
                RejectCode::NetworkIdMismatch,
                Some(format!("{net} != {}", params.expected_network_id)),
                ConsensusPhase::StaticLedgerRules,
                None,
            ));
        }
    }

    let ledger_size = (input.tx_cbor.len() as u128) + if forced { 1 } else { 0 };
    let min_fee = (params.min_fee_a as u128) * ledger_size + (params.min_fee_b as u128);
    if (ledger_tx.fee as u128) < min_fee {
        return Err(Rejection::new(
            tx_id,
            RejectCode::MinFee,
            Some(format!("{} < {min_fee}", ledger_tx.fee)),
            ConsensusPhase::StaticLedgerRules,
            None,
        ));
    }

    // 10. Input sets: non-empty spend inputs, descending merge duplicate check.
    if ledger_tx.spend_inputs.is_empty() {
        return Err(Rejection::new(
            tx_id,
            RejectCode::EmptyInputs,
            None,
            ConsensusPhase::InputSets,
            None,
        ));
    }
    if let Some((dup_key, first, second)) =
        run_input_set_merge(&ledger_tx.spend_inputs, &ledger_tx.reference_inputs)
    {
        let key_hex = hex::encode(dup_key);
        let detail = if first.0 != second.0 {
            format!("outref appears in both spend and reference inputs {key_hex}")
        } else if first.0 == 1 {
            format!("duplicate reference input {key_hex}")
        } else {
            key_hex
        };
        return Err(Rejection::new(
            tx_id,
            RejectCode::DuplicateInputInTx,
            Some(detail),
            ConsensusPhase::InputSets,
            Some(RejectSubject::DuplicateInput {
                first_field_index: first.0,
                first_item_index: first.1,
                second_field_index: second.0,
                second_item_index: second.1,
            }),
        ));
    }

    // 11. Validity interval format (`start >= end`).
    if let (Some(start), Some(end)) = (
        ledger_tx.validity_interval_start,
        ledger_tx.validity_interval_end,
    ) {
        if start >= end {
            return Err(Rejection::new(
                tx_id,
                RejectCode::InvalidValidityIntervalFormat,
                Some(format!("{start} >= {end}")),
                ConsensusPhase::InputSets,
                None,
            ));
        }
    }

    // 12. Required signers.
    for (idx, req_signer) in ledger_tx.required_signers.iter().enumerate() {
        if !ledger_tx.witness_key_set.contains(req_signer) {
            return Err(Rejection::new(
                tx_id,
                RejectCode::MissingRequiredWitness,
                Some(format!(
                    "missing witness for signer {}",
                    hex::encode(req_signer)
                )),
                ConsensusPhase::Signatures,
                Some(RejectSubject::RequiredSignerUnsigned { index: idx as u64 }),
            ));
        }
    }

    // 13. Ed25519 address witness signature verification in field-7 order.
    for wit in &ledger_tx.vkey_witnesses {
        if !verify_ledger_ed25519(&wit.vkey, &tx_id, &wit.signature) {
            return Err(Rejection::new(
                tx_id,
                RejectCode::InvalidSignature,
                Some(format!("invalid native vkey witness #{}", wit.index)),
                ConsensusPhase::Signatures,
                Some(RejectSubject::AddressWitnessSignatureInvalid {
                    index: wit.index as u64,
                }),
            ));
        }
    }

    // 14. Witness scripts (field-6 order): native scripts evaluate, Plutus scripts decode.
    for wit in &ledger_tx.script_witnesses {
        if wit.malformed_native {
            return Err(Rejection::new(
                tx_id,
                RejectCode::InvalidFieldType,
                Some(format!(
                    "script witness {} is not a canonical native script",
                    wit.index
                )),
                ConsensusPhase::PhaseANativeScripts,
                Some(RejectSubject::WitnessNativeScriptMalformed {
                    index: wit.index as u64,
                }),
            ));
        }
        if wit.language != ScriptLanguage::NativeCardano {
            if let PlutusDecodeOutcome::Refused { class, bit_offset } =
                classify_stored_plutus_script(wit.language as u8, wit.script_bytes)
            {
                return Err(Rejection::new(
                    tx_id,
                    RejectCode::ScriptProgramEncoding,
                    Some(format!(
                        "Plutus script decode refused class {class} at bit {bit_offset}"
                    )),
                    ConsensusPhase::PhaseANativeScripts,
                    Some(RejectSubject::PlutusScriptUndecodable {
                        item_kind: 0,
                        index: wit.index as u64,
                        refusal_class: class as u64,
                    }),
                ));
            }
            continue;
        }
        let native = wit
            .native_script
            .as_ref()
            .expect("decoded NativeCardano witness has AST");
        if !verify_native_script(
            native,
            ledger_tx.validity_interval_start,
            ledger_tx.validity_interval_end,
            &ledger_tx.witness_key_set,
        ) {
            return Err(Rejection::new(
                tx_id,
                RejectCode::NativeScriptInvalid,
                Some(format!(
                    "native script verification failed for script index {}",
                    wit.index
                )),
                ConsensusPhase::PhaseANativeScripts,
                Some(RejectSubject::WitnessNativeScriptFalse {
                    index: wit.index as u64,
                }),
            ));
        }
    }

    if let Some(fault) = held_script_fault {
        return Err(script_item_rejection(tx_id, fault));
    }

    // 15. Required observers strict ascending order & uniqueness.
    for idx in 1..ledger_tx.required_observers.len() {
        if ledger_tx.required_observers[idx - 1] >= ledger_tx.required_observers[idx] {
            return Err(Rejection::new(
                tx_id,
                RejectCode::InvalidFieldType,
                Some(format!(
                    "required observers must be strictly ordered and unique at index {idx}"
                )),
                ConsensusPhase::PhaseAScriptPreconditions,
                Some(RejectSubject::ObserverOrderInvalid { index: idx as u64 }),
            ));
        }
    }

    // 16. Script evaluation preconditions.
    if ledger_tx.requires_plutus_evaluation {
        if ledger_tx.script_integrity_hash == EMPTY_NULL_ROOT {
            return Err(Rejection::new(
                tx_id,
                RejectCode::InvalidFieldType,
                Some("missing script_integrity_hash for plutus witness bundle".to_string()),
                ConsensusPhase::PhaseAScriptPreconditions,
                Some(RejectSubject::ScriptIntegrityHashMissing),
            ));
        }
        if !ledger_tx.required_observers.is_empty() && ledger_tx.network_id.is_none() {
            return Err(Rejection::new(
                tx_id,
                RejectCode::InvalidFieldType,
                Some(
                    "network_id is required when plutus witness bundles use required observers"
                        .to_string(),
                ),
                ConsensusPhase::PhaseAScriptPreconditions,
                Some(RejectSubject::ObserversForbiddenOnUntaggedNetwork),
            ));
        }
    }

    // 17. Declared ExUnits cap (normal transactions only).
    if !forced {
        let mut total_mem: u128 = 0;
        let mut total_steps: u128 = 0;
        for red in &ledger_tx.redeemers {
            total_mem += red.mem as u128;
            total_steps += red.steps as u128;
        }
        if total_mem > MAX_TX_EXECUTION_MEM as u128 || total_steps > MAX_TX_EXECUTION_CPU as u128 {
            return Err(Rejection::new(
                tx_id,
                RejectCode::TxExUnits,
                Some(format!(
                    "declared ex-units mem={total_mem} steps={total_steps} exceed the per-tx cap mem={MAX_TX_EXECUTION_MEM} steps={MAX_TX_EXECUTION_CPU}"
                )),
                ConsensusPhase::PhaseAScriptPreconditions,
                None,
            ));
        }
    }

    let requires_local_script_discovery = !ledger_tx.script_witnesses.is_empty()
        || !ledger_tx.redeemers.is_empty()
        || !ledger_tx.required_observers.is_empty()
        || !ledger_tx.mint_assets.is_empty()
        || ledger_tx.outputs.iter().any(|o| o.address.protected)
        || ledger_tx.held_output_fault.is_some();

    Ok(ValidatedPhaseATx {
        ledger_tx,
        requires_local_script_discovery,
    })
}

/// Runs Phase A stateless validation across a batch of transactions in parallel
/// using the supplied Rayon thread pool, preserving exact input order.
pub fn validate_batch_stateless<'a>(
    pool: &rayon::ThreadPool,
    inputs: &[StatelessTxInput<'a>],
    params: StatelessParams,
) -> Vec<Result<ValidatedPhaseATx<'a>, Rejection>> {
    if inputs.len() <= 4 {
        return inputs
            .iter()
            .map(|&inp| validate_phase_a_single(inp, params))
            .collect();
    }
    pool.install(|| {
        inputs
            .par_iter()
            .map(|&inp| validate_phase_a_single(inp, params))
            .collect()
    })
}

/// Parses a packed binary batch of transactions (`packed_txs`).
/// Wire format:
///   `u32 LE count`
///   repeat `count`:
///     `u8 flags` (bit 0 = is_forced, bit 1 = has_expected_tx_id)
///     if bit 1: `[u8; 32] expected_tx_id`
///     `u32 LE cbor_len`
///     `[u8; cbor_len] tx_cbor`
pub fn unpack_tx_batch(packed: &[u8]) -> Result<Vec<StatelessTxInput<'_>>, String> {
    if packed.len() < 4 {
        return Err("packed_txs truncated (missing count)".to_string());
    }
    let count = u32::from_le_bytes(packed[0..4].try_into().unwrap()) as usize;
    let mut cursor = 4usize;
    let mut out = Vec::with_capacity(count.min(200_000));
    for i in 0..count {
        let flags = *packed
            .get(cursor)
            .ok_or_else(|| format!("packed_txs[{i}] truncated at flags"))?;
        cursor += 1;
        let source_kind = if (flags & 1) != 0 {
            SourceKind::Forced
        } else {
            SourceKind::Normal
        };
        let expected_tx_id = if (flags & 2) != 0 {
            let end = cursor + 32;
            if end > packed.len() {
                return Err(format!("packed_txs[{i}] truncated at expected_tx_id"));
            }
            let arr: [u8; 32] = packed[cursor..end].try_into().unwrap();
            cursor = end;
            Some(arr)
        } else {
            None
        };
        if cursor + 4 > packed.len() {
            return Err(format!("packed_txs[{i}] truncated at cbor_len"));
        }
        let cbor_len = u32::from_le_bytes(packed[cursor..cursor + 4].try_into().unwrap()) as usize;
        cursor += 4;
        let end = cursor
            .checked_add(cbor_len)
            .ok_or_else(|| format!("packed_txs[{i}] cbor_len overflow"))?;
        if end > packed.len() {
            return Err(format!("packed_txs[{i}] truncated at tx_cbor"));
        }
        out.push(StatelessTxInput {
            source_kind,
            expected_tx_id,
            expected_l2_source_value: None,
            tx_cbor: &packed[cursor..end],
        });
        cursor = end;
    }
    if cursor != packed.len() {
        return Err(format!(
            "packed_txs has trailing bytes ({cursor} != {})",
            packed.len()
        ));
    }
    Ok(out)
}

/// Extracts spend/reference out-refs and output count for a batch of transactions
/// using CBOR framing only (zero hashing, zero Ed25519, zero witness/output decode).
pub fn extract_batch_outrefs(pool: &rayon::ThreadPool, inputs: &[StatelessTxInput<'_>]) -> Vec<u8> {
    let extracted: Vec<Result<(Vec<[u8; 38]>, Vec<[u8; 38]>, u32), _>> = if inputs.len() <= 64 {
        inputs
            .iter()
            .map(|inp| extract_tx_outrefs(inp.tx_cbor, inp.source_kind))
            .collect()
    } else {
        pool.install(|| {
            inputs
                .par_iter()
                .map(|inp| extract_tx_outrefs(inp.tx_cbor, inp.source_kind))
                .collect()
        })
    };

    let mut out = Vec::with_capacity(4 + extracted.len() * 64);
    out.extend_from_slice(&(extracted.len() as u32).to_le_bytes());
    for res in extracted {
        match res {
            Ok((spend, reference, output_count)) => {
                out.push(0);
                out.extend_from_slice(&(spend.len() as u32).to_le_bytes());
                out.extend_from_slice(&(reference.len() as u32).to_le_bytes());
                out.extend_from_slice(&output_count.to_le_bytes());
                for outref in &spend {
                    out.extend_from_slice(outref);
                }
                for outref in &reference {
                    out.extend_from_slice(outref);
                }
            }
            Err(_) => {
                out.push(1);
            }
        }
    }
    out
}

/// Serializes stateless batch results into a compact binary buffer.
pub fn pack_stateless_results(
    results: &[Result<ValidatedPhaseATx<'_>, Rejection>],
    include_outrefs: bool,
) -> Vec<u8> {
    let mut out = Vec::with_capacity(4 + results.len() * 60);
    out.extend_from_slice(&(results.len() as u32).to_le_bytes());
    for res in results {
        match res {
            Ok(valid) => {
                out.push(0); // accepted
                out.extend_from_slice(&valid.ledger_tx.tx_id);
                out.extend_from_slice(&valid.ledger_tx.fee.to_le_bytes());
                let mut flags = 0u8;
                if valid.requires_local_script_discovery {
                    flags |= 1;
                }
                if valid.ledger_tx.held_output_fault.is_some() {
                    flags |= 2;
                }
                if valid.ledger_tx.validity_interval_end.is_some() {
                    flags |= 4;
                }
                out.push(flags);
                if let Some(end) = valid.ledger_tx.validity_interval_end {
                    out.extend_from_slice(&end.to_le_bytes());
                }
                out.extend_from_slice(&(valid.ledger_tx.spend_inputs.len() as u32).to_le_bytes());
                out.extend_from_slice(
                    &(valid.ledger_tx.reference_inputs.len() as u32).to_le_bytes(),
                );
                out.extend_from_slice(&(valid.ledger_tx.outputs.len() as u32).to_le_bytes());
                if include_outrefs {
                    for outref in &valid.ledger_tx.spend_inputs {
                        out.extend_from_slice(outref);
                    }
                    for outref in &valid.ledger_tx.reference_inputs {
                        out.extend_from_slice(outref);
                    }
                }
            }
            Err(rej) => {
                out.push(1); // rejected
                out.extend_from_slice(&rej.tx_id);
                rej.encode_wire(&mut out);
            }
        }
    }
    out
}
