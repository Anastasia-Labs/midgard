//! Full parallel canonical V1 block replay engine (`replay_block_native`).
//!
//! Stage 1 decodes and checks each event in parallel. Stage 2 resolves
//! inputs against one ordered overlay. Forced orders and complete replay
//! decide scripts before applying a change. Only fail-fast normal replay
//! can apply speculative changes and run scripts in parallel in stage 3.
//! A rejected transaction and its suffix never escape that mode as accepted.

use std::sync::Arc;

use ahash::AHashMap;
use rayon::prelude::*;

use crate::reject::Rejection;
use crate::stateful::{
    prepare_tx_stateful, CommittedSummary, PreparedTxStateful, ScriptExUnits, StatefulParams,
    UtxoEntry,
};
use crate::stateless::{
    validate_phase_a_single, StatelessParams, StatelessTxInput, ValidatedPhaseATx,
};
use crate::tx_v1::{encode_outref_38, DecodedLedgerTx, SourceKind};

#[derive(Debug, Clone, Copy)]
pub struct BlockReplayEventInput<'a> {
    pub source_kind: SourceKind,
    pub expected_tx_id: Option<[u8; 32]>,
    pub expected_l2_source_value: Option<&'a [u8]>,
    pub tx_cbor: &'a [u8],
}

/// Unpacks `ordered_events` binary buffer.
/// Wire format:
///   `u32 LE count`
///   repeat `count`:
///     `u8 flags` (bit 0 = is_forced, bit 1 = has_expected_tx_id, bit 2 = has_expected_l2_source_value)
///     if bit 1: `[u8; 32] expected_tx_id`
///     if bit 2: `u32 LE src_len` + `[u8; src_len] expected_l2_source_value`
///     `u32 LE cbor_len` + `[u8; cbor_len] tx_cbor`
pub fn unpack_block_events(packed: &[u8]) -> Result<Vec<BlockReplayEventInput<'_>>, String> {
    if packed.len() < 4 {
        return Err("ordered_events truncated (missing count)".to_string());
    }
    let count = u32::from_le_bytes(packed[0..4].try_into().unwrap()) as usize;
    let mut cursor = 4usize;
    let mut out = Vec::with_capacity(count.min(300_000));
    for i in 0..count {
        let flags = *packed
            .get(cursor)
            .ok_or_else(|| format!("ordered_events[{i}] truncated at flags"))?;
        cursor += 1;
        let source_kind = if (flags & 1) != 0 {
            SourceKind::Forced
        } else {
            SourceKind::Normal
        };
        let expected_tx_id = if (flags & 2) != 0 {
            if cursor + 32 > packed.len() {
                return Err(format!("ordered_events[{i}] truncated at expected_tx_id"));
            }
            let arr: [u8; 32] = packed[cursor..cursor + 32].try_into().unwrap();
            cursor += 32;
            Some(arr)
        } else {
            None
        };
        let expected_l2_source_value = if (flags & 4) != 0 {
            if cursor + 4 > packed.len() {
                return Err(format!("ordered_events[{i}] truncated at src_len"));
            }
            let src_len =
                u32::from_le_bytes(packed[cursor..cursor + 4].try_into().unwrap()) as usize;
            cursor += 4;
            let end = cursor
                .checked_add(src_len)
                .ok_or_else(|| format!("ordered_events[{i}] src_len overflow"))?;
            if end > packed.len() {
                return Err(format!("ordered_events[{i}] truncated at source_value"));
            }
            let slice = &packed[cursor..end];
            cursor = end;
            Some(slice)
        } else {
            None
        };
        if cursor + 4 > packed.len() {
            return Err(format!("ordered_events[{i}] truncated at cbor_len"));
        }
        let cbor_len = u32::from_le_bytes(packed[cursor..cursor + 4].try_into().unwrap()) as usize;
        cursor += 4;
        let end = cursor
            .checked_add(cbor_len)
            .ok_or_else(|| format!("ordered_events[{i}] cbor_len overflow"))?;
        if end > packed.len() {
            return Err(format!("ordered_events[{i}] truncated at tx_cbor"));
        }
        out.push(BlockReplayEventInput {
            source_kind,
            expected_tx_id,
            expected_l2_source_value,
            tx_cbor: &packed[cursor..end],
        });
        cursor = end;
    }
    if cursor != packed.len() {
        return Err(format!(
            "ordered_events has trailing bytes ({cursor} != {})",
            packed.len()
        ));
    }
    Ok(out)
}

#[derive(Debug, Clone)]
pub enum EventVerdict {
    Accepted {
        tx_id: [u8; 32],
        fee: u64,
        script_ex_units: Vec<ScriptExUnits>,
    },
    Rejected {
        rejection: Rejection,
    },
    CekUnavailable {
        tx_id: [u8; 32],
    },
}

// A panic during setup or decoding still loses the whole native reply.
// Only an interrupted CEK run can stand in for the ordered evaluator's attempt.
fn evaluate_event(
    tx_id: [u8; 32],
    execute: impl FnOnce() -> Result<Vec<ScriptExUnits>, Rejection> + std::panic::UnwindSafe,
) -> Result<Vec<ScriptExUnits>, EventVerdict> {
    match std::panic::catch_unwind(execute) {
        Ok(result) => result.map_err(|rejection| EventVerdict::Rejected { rejection }),
        Err(payload) if payload.is::<crate::CekPanic>() => {
            Err(EventVerdict::CekUnavailable { tx_id })
        }
        Err(payload) => std::panic::resume_unwind(payload),
    }
}

#[derive(Debug, Clone)]
pub struct StepDelta {
    pub event_index: usize,
    pub deleted_outrefs: Vec<[u8; 38]>,
    pub inserted_utxos: Vec<([u8; 38], Vec<u8>)>,
}

pub struct BlockReplayResult {
    /// True when every Normal event was Accepted (Forced events may be Accepted or Rejected).
    pub block_ok: bool,
    /// First failing Normal event index, if `!block_ok`.
    pub first_normal_fault_index: Option<usize>,
    /// Per-event verdicts up to completion (or up to and including `first_normal_fault_index`).
    pub verdicts: Vec<(usize, EventVerdict)>,
    pub total_fees: u64,
    pub total_cpu: u64,
    pub total_mem: u64,
    /// Net UTxO deletions across the block.
    pub net_deleted_outrefs: Vec<Vec<u8>>,
    /// Net UTxO upserts across the block.
    pub net_upserted_utxos: Vec<(Vec<u8>, Vec<u8>)>,
    /// Optional per-event deltas (for step-by-step MPF root verification).
    pub step_deltas: Vec<StepDelta>,
}

#[derive(Debug, Clone, Copy)]
pub struct BlockReplayOptions {
    pub include_net_deltas: bool,
    pub include_step_deltas: bool,
    /// If true, stops immediately on the first rejected Normal event (matching `replayBlockEvents`).
    /// If false, evaluates every event in sequence (no-op on rejected events).
    pub fail_fast_on_normal_reject: bool,
}

impl Default for BlockReplayOptions {
    fn default() -> Self {
        Self {
            include_net_deltas: true,
            include_step_deltas: false,
            fail_fast_on_normal_reject: true,
        }
    }
}

fn apply_accepted_tx_delta(
    idx: usize,
    tx: &DecodedLedgerTx,
    overlay: &mut AHashMap<[u8; 38], Option<UtxoEntry>>,
    step_deltas: &mut Vec<StepDelta>,
    include_step_deltas: bool,
) {
    let mut del = if include_step_deltas {
        Vec::with_capacity(tx.spend_inputs.len())
    } else {
        Vec::new()
    };
    let mut ins = if include_step_deltas {
        Vec::with_capacity(tx.outputs.len())
    } else {
        Vec::new()
    };
    for &outref in &tx.spend_inputs {
        overlay.insert(outref, None);
        if include_step_deltas {
            del.push(outref);
        }
    }
    for (out_idx, output) in tx.outputs.iter().enumerate() {
        if let Ok(idx16) = u16::try_from(out_idx) {
            let outref = encode_outref_38(&tx.tx_id, idx16);
            let arc_out = Arc::new(output.clone());
            overlay.insert(outref, Some(UtxoEntry::Decoded(arc_out)));
            if include_step_deltas {
                ins.push((outref, output.raw_cbor.clone()));
            }
        }
    }
    if include_step_deltas {
        step_deltas.push(StepDelta {
            event_index: idx,
            deleted_outrefs: del,
            inserted_utxos: ins,
        });
    }
}

/// Runs full parallel canonical V1 block replay across `events` over `pre_state_utxos`.
pub fn replay_block_native(
    pool: &rayon::ThreadPool,
    events: &[BlockReplayEventInput<'_>],
    pre_state_utxos: &AHashMap<Vec<u8>, UtxoEntry>,
    params: StatefulParams,
    options: BlockReplayOptions,
) -> BlockReplayResult {
    replay_impl(pool, events, pre_state_utxos, params, options, None)
}

/// Only a normal inclusion commits an accepted verdict. This result includes
/// pending work and must never be used to establish script validity.
pub(crate) fn prepare_committed_normal_import(
    pool: &rayon::ThreadPool,
    events: &[BlockReplayEventInput<'_>],
    pre_state_utxos: &AHashMap<Vec<u8>, UtxoEntry>,
    params: StatefulParams,
) -> Result<Vec<u8>, String> {
    if params.skip_consensus_check
        || !params.enforce_script_budget
        || params.coins_per_utxo_byte != crate::tx_v1::DEFAULT_COINS_PER_UTXO_BYTE
        || events.iter().any(|event| {
            event.source_kind != SourceKind::Normal
                || event.expected_tx_id.is_none()
                || event.expected_l2_source_value.is_none()
        })
    {
        return Err("committed import requires strictly bound normal inclusions".into());
    }
    let mut pending = Vec::new();
    let result = replay_impl(
        pool,
        events,
        pre_state_utxos,
        params,
        BlockReplayOptions {
            include_net_deltas: false,
            include_step_deltas: true,
            fail_fast_on_normal_reject: true,
        },
        Some(&mut pending),
    );
    let mut bytes = b"MGIC".to_vec();
    bytes.extend_from_slice(&(pending.len() as u32).to_le_bytes());
    for (index, summary) in pending {
        bytes.extend_from_slice(&(index as u32).to_le_bytes());
        bytes.extend_from_slice(&summary.runs.to_le_bytes());
        bytes.extend_from_slice(&summary.cpu.to_le_bytes());
        bytes.extend_from_slice(&summary.bytes.to_le_bytes());
        bytes.extend_from_slice(&(summary.hashes.len() as u32).to_le_bytes());
        for hash in summary.hashes {
            bytes.extend_from_slice(&hash);
        }
    }
    Ok(append_replay_result(bytes, &result))
}

fn replay_impl(
    pool: &rayon::ThreadPool,
    events: &[BlockReplayEventInput<'_>],
    pre_state_utxos: &AHashMap<Vec<u8>, UtxoEntry>,
    params: StatefulParams,
    options: BlockReplayOptions,
    mut pending: Option<&mut Vec<(usize, CommittedSummary)>>,
) -> BlockReplayResult {
    let n = events.len();
    if n == 0 {
        return BlockReplayResult {
            block_ok: true,
            first_normal_fault_index: None,
            verdicts: Vec::new(),
            total_fees: 0,
            total_cpu: 0,
            total_mem: 0,
            net_deleted_outrefs: Vec::new(),
            net_upserted_utxos: Vec::new(),
            step_deltas: Vec::new(),
        };
    }

    let stateless_params = StatelessParams {
        expected_network_id: params.expected_network_id,
        min_fee_a: params.min_fee_a,
        min_fee_b: params.min_fee_b,
        skip_consensus_check: params.skip_consensus_check,
    };

    // --- Stage 1: Embarrassingly parallel Phase A + Phase 2 CompactBinding L2 source check ---
    let run_stage1 = |event: &BlockReplayEventInput<'_>| -> Result<ValidatedPhaseATx, Rejection> {
        validate_phase_a_single(
            StatelessTxInput {
                source_kind: event.source_kind,
                expected_tx_id: event.expected_tx_id,
                expected_l2_source_value: event.expected_l2_source_value,
                tx_cbor: event.tx_cbor,
            },
            stateless_params,
        )
    };

    let stage1: Vec<Result<ValidatedPhaseATx, Rejection>> = if n <= 4 {
        events.iter().map(run_stage1).collect()
    } else {
        pool.install(|| events.par_iter().map(run_stage1).collect())
    };

    // --- Stage 2: Linear scan resolving inputs, checking sync rules, mutating overlay ---
    // Overlay tracks mutations over `pre_state_utxos`:
    //   Some(entry) => currently live in ledger
    //   None        => deleted (absent from ledger)
    let mut overlay: AHashMap<[u8; 38], Option<UtxoEntry>> =
        AHashMap::with_capacity(n.saturating_mul(2).min(500_000));

    let mut verdicts: Vec<Option<EventVerdict>> = vec![None; n];
    let mut deferred = Vec::new();
    let mut step_deltas: Vec<StepDelta> = if options.include_step_deltas {
        Vec::with_capacity(n)
    } else {
        Vec::new()
    };

    let mut first_normal_fault_index: Option<usize> = None;

    for (idx, phase_a) in stage1.iter().enumerate() {
        let is_forced = events[idx].source_kind == SourceKind::Forced;
        let valid = match phase_a {
            Ok(v) => v,
            Err(rej) => {
                verdicts[idx] = Some(EventVerdict::Rejected {
                    rejection: rej.clone(),
                });
                if !is_forced {
                    first_normal_fault_index.get_or_insert(idx);
                    if options.fail_fast_on_normal_reject {
                        break;
                    }
                }
                continue;
            }
        };

        let tx = &valid.ledger_tx;
        let mut summary = CommittedSummary::default();
        let prepared = match prepare_tx_stateful(
            tx,
            |outref| match overlay.get(outref) {
                Some(Some(entry)) => Some(entry.clone()),
                Some(None) => None,
                None => pre_state_utxos.get(outref.as_slice()).cloned(),
            },
            |_outref| false, // Sequential replay: spent outputs are already removed from `overlay`.
            params,
            pending.as_ref().map(|_| &mut summary),
        ) {
            Ok(p) => p,
            Err(rej) => {
                verdicts[idx] = Some(EventVerdict::Rejected { rejection: rej });
                if !is_forced {
                    first_normal_fault_index.get_or_insert(idx);
                    if options.fail_fast_on_normal_reject {
                        break;
                    }
                }
                continue;
            }
        };

        let script_ex_units = if !prepared.has_scripts() {
            if let Some(rejection) = prepared.pending_fault {
                verdicts[idx] = Some(EventVerdict::Rejected { rejection });
                if !is_forced {
                    first_normal_fault_index.get_or_insert(idx);
                    if options.fail_fast_on_normal_reject {
                        break;
                    }
                }
                continue;
            }
            if summary.runs > 0 {
                pending
                    .as_deref_mut()
                    .expect("committed import summaries")
                    .push((idx, summary));
            }
            Vec::new()
        } else if !is_forced && options.fail_fast_on_normal_reject {
            // A known later fault stops the prefix, but a script may still
            // establish an earlier reason. Do not apply this transaction.
            let stop = prepared.pending_fault.is_some();
            deferred.push((idx, tx.tx_id, prepared));
            if stop {
                break;
            }
            Vec::new()
        } else {
            let execute = || prepared.execute(tx.tx_id);
            let result = if options.fail_fast_on_normal_reject {
                execute().map_err(|rejection| EventVerdict::Rejected { rejection })
            } else {
                evaluate_event(tx.tx_id, execute)
            };
            match result {
                Ok(units) => units,
                Err(verdict) => {
                    verdicts[idx] = Some(verdict);
                    if !is_forced {
                        first_normal_fault_index.get_or_insert(idx);
                    }
                    continue;
                }
            }
        };
        apply_accepted_tx_delta(
            idx,
            tx,
            &mut overlay,
            &mut step_deltas,
            options.include_step_deltas,
        );
        verdicts[idx] = Some(EventVerdict::Accepted {
            tx_id: tx.tx_id,
            fee: tx.fee,
            script_ex_units,
        });
    }

    // Only fail-fast normal events can have outstanding scripts. Their
    // outcomes are merged in event order before truncating the prefix.
    if !deferred.is_empty() {
        let eval_one = |(idx, tx_id, prepared): (usize, [u8; 32], PreparedTxStateful)| {
            (idx, prepared.execute(tx_id))
        };
        let script_outcomes: Vec<_> = if deferred.len() <= 2 {
            deferred.into_iter().map(eval_one).collect()
        } else {
            pool.install(|| deferred.into_par_iter().map(eval_one).collect())
        };

        for (idx, outcome) in script_outcomes {
            match outcome {
                Ok(units) => {
                    if let Some(EventVerdict::Accepted {
                        script_ex_units, ..
                    }) = &mut verdicts[idx]
                    {
                        *script_ex_units = units;
                    }
                }
                Err(rej) => {
                    verdicts[idx] = Some(EventVerdict::Rejected { rejection: rej });
                    first_normal_fault_index =
                        Some(first_normal_fault_index.map_or(idx, |prev| prev.min(idx)));
                }
            }
        }
    }

    let block_ok = first_normal_fault_index.is_none();

    // If a fail-fast fault occurred at an earlier index than optimistic Stage 2 walked,
    // truncate verdicts & step_deltas at `first_normal_fault_index` so reported results
    // match sequential fail-fast execution deterministically.
    let mut final_verdicts = Vec::with_capacity(n);
    let mut total_fees: u64 = 0;
    let mut total_cpu: u64 = 0;
    let mut total_mem: u64 = 0;
    let stop_after = if options.fail_fast_on_normal_reject {
        first_normal_fault_index
    } else {
        None
    };

    for (idx, opt_v) in verdicts.into_iter().enumerate() {
        let Some(v) = opt_v else {
            break;
        };
        if let EventVerdict::Accepted {
            fee,
            ref script_ex_units,
            ..
        } = v
        {
            total_fees = total_fees.saturating_add(fee);
            for u in script_ex_units {
                total_cpu = total_cpu.saturating_add(u.cpu);
                total_mem = total_mem.saturating_add(u.mem);
            }
        }
        final_verdicts.push((idx, v));
        if stop_after == Some(idx) {
            break;
        }
    }

    if let Some(fault_idx) = stop_after {
        step_deltas.retain(|d| d.event_index < fault_idx);
    }

    // Compute net UTxO deltas when block succeeded and requested.
    let (mut net_deleted_outrefs, mut net_upserted_utxos) = (Vec::new(), Vec::new());
    if block_ok && options.include_net_deltas {
        for (outref, maybe_entry) in overlay {
            match maybe_entry {
                None => {
                    if pre_state_utxos.contains_key(outref.as_slice()) {
                        net_deleted_outrefs.push(outref.to_vec());
                    }
                }
                Some(entry) => {
                    net_upserted_utxos.push((outref.to_vec(), entry.raw_bytes().to_vec()));
                }
            }
        }
        net_deleted_outrefs.sort();
        net_upserted_utxos.sort_by(|a, b| a.0.cmp(&b.0));
    }

    BlockReplayResult {
        block_ok,
        first_normal_fault_index,
        verdicts: final_verdicts,
        total_fees,
        total_cpu,
        total_mem,
        net_deleted_outrefs,
        net_upserted_utxos,
        step_deltas,
    }
}

/// Packs `BlockReplayResult` into compact binary wire format.
pub fn pack_block_replay_result(res: &BlockReplayResult) -> Vec<u8> {
    append_replay_result(Vec::with_capacity(64 + res.verdicts.len() * 48), res)
}

fn append_replay_result(mut out: Vec<u8>, res: &BlockReplayResult) -> Vec<u8> {
    out.push(u8::from(res.block_ok));
    let fault_idx = res
        .first_normal_fault_index
        .map(|i| i as u32)
        .unwrap_or(u32::MAX);
    out.extend_from_slice(&fault_idx.to_le_bytes());
    out.extend_from_slice(&res.total_fees.to_le_bytes());
    out.extend_from_slice(&res.total_cpu.to_le_bytes());
    out.extend_from_slice(&res.total_mem.to_le_bytes());
    out.extend_from_slice(&(res.verdicts.len() as u32).to_le_bytes());

    for (event_index, verdict) in &res.verdicts {
        out.extend_from_slice(&(*event_index as u32).to_le_bytes());
        match verdict {
            EventVerdict::Accepted {
                tx_id,
                fee,
                script_ex_units,
            } => {
                out.push(0);
                out.extend_from_slice(tx_id);
                out.extend_from_slice(&fee.to_le_bytes());
                out.extend_from_slice(&(script_ex_units.len() as u32).to_le_bytes());
                for u in script_ex_units {
                    out.extend_from_slice(&u.cpu.to_le_bytes());
                    out.extend_from_slice(&u.mem.to_le_bytes());
                }
            }
            EventVerdict::CekUnavailable { tx_id } => {
                out.push(2);
                out.extend_from_slice(tx_id);
            }
            EventVerdict::Rejected { rejection } => {
                out.push(1);
                out.extend_from_slice(&rejection.tx_id);
                rejection.encode_wire(&mut out);
            }
        }
    }

    // Net deltas
    out.extend_from_slice(&(res.net_deleted_outrefs.len() as u32).to_le_bytes());
    for k in &res.net_deleted_outrefs {
        out.extend_from_slice(&(k.len() as u16).to_le_bytes());
        out.extend_from_slice(k);
    }
    out.extend_from_slice(&(res.net_upserted_utxos.len() as u32).to_le_bytes());
    for (k, v) in &res.net_upserted_utxos {
        out.extend_from_slice(&(k.len() as u16).to_le_bytes());
        out.extend_from_slice(k);
        out.extend_from_slice(&(v.len() as u32).to_le_bytes());
        out.extend_from_slice(v);
    }

    // Step deltas
    out.extend_from_slice(&(res.step_deltas.len() as u32).to_le_bytes());
    for step in &res.step_deltas {
        out.extend_from_slice(&(step.event_index as u32).to_le_bytes());
        out.extend_from_slice(&(step.deleted_outrefs.len() as u32).to_le_bytes());
        for k in &step.deleted_outrefs {
            out.extend_from_slice(k);
        }
        out.extend_from_slice(&(step.inserted_utxos.len() as u32).to_le_bytes());
        for (k, v) in &step.inserted_utxos {
            out.extend_from_slice(k);
            out.extend_from_slice(&(v.len() as u32).to_le_bytes());
            out.extend_from_slice(v);
        }
    }

    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::panic::catch_unwind;

    #[test]
    fn only_the_cek_call_can_produce_an_unavailable_event() {
        let tx_id = [7; 32];
        let result = evaluate_event(tx_id, || {
            crate::run_cek(|| panic!("interrupted during execution"))
        });
        assert!(matches!(result, Err(EventVerdict::CekUnavailable { tx_id: id }) if id == tx_id));

        // Neither a missing context nor a panicking decoder proves an attempt.
        let preparation = evaluate_event(tx_id, || {
            Err(Rejection::new(
                tx_id,
                crate::reject::RejectCode::PlutusEvaluationUnavailable,
                Some("UPLC native evaluator panicked".into()),
                crate::reject::ConsensusPhase::Cek,
                None,
            ))
        });
        assert!(matches!(preparation, Err(EventVerdict::Rejected { .. })));
        assert!(catch_unwind(|| {
            evaluate_event(tx_id, || panic!("interrupted during preparation"))
        })
        .is_err());
    }
}
