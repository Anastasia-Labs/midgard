//! Coarse-grained batched N-API bindings for `@al-ft/midgard-mempool-native`.

use std::panic::{catch_unwind, AssertUnwindSafe};
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Arc, Mutex, OnceLock};

use ahash::AHashMap;
use napi::bindgen_prelude::{BigInt, Buffer, Result as NapiResult, Uint8Array};
use napi::{Env, JsObject};
use napi_derive::napi;

use crate::crc32c::crc32c;
use crate::engine::MempoolEngine;
use crate::types::{
    BatchSelectionOptions, DagConfig, EngineConfig, EngineError, HeaderHash, OrderMode, SyncMode,
    TxId, WalConfig,
};
use crate::wire::{
    decode_admit_batch, decode_foreign_reconcile, decode_outref_list, decode_utxo_list,
    encode_admit_result, encode_eviction_result, encode_foreign_reconcile_result,
    encode_selected_batch, WAL_SEGMENT_VERSION,
};

static NEXT_HANDLE: AtomicU32 = AtomicU32::new(1);
static HANDLES: OnceLock<Mutex<AHashMap<u32, Arc<MempoolEngine>>>> = OnceLock::new();

fn handles() -> &'static Mutex<AHashMap<u32, Arc<MempoolEngine>>> {
    HANDLES.get_or_init(|| Mutex::new(AHashMap::new()))
}

fn get_engine(handle: u32) -> NapiResult<Arc<MempoolEngine>> {
    let guard = handles().lock().unwrap_or_else(|e| e.into_inner());
    guard.get(&handle).cloned().ok_or_else(|| {
        napi::Error::from_reason(format!("Invalid or closed mempool handle {handle}"))
    })
}

fn map_err(err: EngineError) -> napi::Error {
    napi::Error::from_reason(err.to_string())
}

fn bigint_to_u64(val: BigInt, field: &str) -> NapiResult<u64> {
    let (sign, num, lossless) = val.get_u64();
    if sign || !lossless {
        return Err(napi::Error::from_reason(format!(
            "{field} must be a non-negative 64-bit unsigned integer"
        )));
    }
    Ok(num)
}

fn opt_bigint_to_u64(val: Option<BigInt>, default: u64, field: &str) -> NapiResult<u64> {
    match val {
        Some(v) => bigint_to_u64(v, field),
        None => Ok(default),
    }
}

fn bytes_to_hex(bytes: &[u8]) -> String {
    const HEX: &[u8; 16] = b"0123456789abcdef";
    let mut out = String::with_capacity(bytes.len() * 2);
    for &b in bytes {
        out.push(HEX[(b >> 4) as usize] as char);
        out.push(HEX[(b & 0x0F) as usize] as char);
    }
    out
}

#[napi(object)]
pub struct JsOpenConfig {
    #[napi(js_name = "walDir")]
    pub wal_dir: String,
    #[napi(js_name = "segmentMaxBytes")]
    pub segment_max_bytes: Option<BigInt>,
    #[napi(js_name = "groupCommitWindowUs")]
    pub group_commit_window_us: Option<u32>,
    #[napi(js_name = "groupCommitMaxBytes")]
    pub group_commit_max_bytes: Option<u32>,
    #[napi(js_name = "groupCommitMaxRecords")]
    pub group_commit_max_records: Option<u32>,
    #[napi(js_name = "syncMode")]
    pub sync_mode: Option<String>,
    #[napi(js_name = "requireBaseUtxos")]
    pub require_base_utxos: Option<bool>,
    #[napi(js_name = "weightPerByte")]
    pub weight_per_byte: Option<BigInt>,
    #[napi(js_name = "memUnitsPerWeight")]
    pub mem_units_per_weight: Option<BigInt>,
    #[napi(js_name = "stepsPerWeight")]
    pub steps_per_weight: Option<BigInt>,
}

#[napi(object)]
pub struct JsOpenResult {
    pub handle: u32,
    #[napi(js_name = "committedThroughSeq")]
    pub committed_through_seq: BigInt,
    #[napi(js_name = "committedHeaderHash")]
    pub committed_header_hash: Buffer,
    #[napi(js_name = "recoveredTxCount")]
    pub recovered_tx_count: BigInt,
    #[napi(js_name = "recoveredWalRecords")]
    pub recovered_wal_records: BigInt,
    #[napi(js_name = "truncatedTailBytes")]
    pub truncated_tail_bytes: BigInt,
    #[napi(js_name = "nextAcceptSeq")]
    pub next_accept_seq: BigInt,
    #[napi(js_name = "durableHeadSeq")]
    pub durable_head_seq: BigInt,
    #[napi(js_name = "segmentCount")]
    pub segment_count: u32,
}

#[napi(object)]
pub struct JsAdvanceWatermarkResult {
    #[napi(js_name = "committedThroughSeq")]
    pub committed_through_seq: BigInt,
    #[napi(js_name = "retiredTxCount")]
    pub retired_tx_count: BigInt,
    #[napi(js_name = "remainingPendingCount")]
    pub remaining_pending_count: BigInt,
}

#[napi(object)]
pub struct JsSelectionOptions {
    pub order: Option<String>,
    #[napi(js_name = "maxTxs")]
    pub max_txs: Option<u32>,
    #[napi(js_name = "maxBytes")]
    pub max_bytes: Option<BigInt>,
    #[napi(js_name = "maxExUnitsMem")]
    pub max_ex_units_mem: Option<BigInt>,
    #[napi(js_name = "maxExUnitsSteps")]
    pub max_ex_units_steps: Option<BigInt>,
    #[napi(js_name = "includeUndurable")]
    pub include_undurable: Option<bool>,
    #[napi(js_name = "includeCbor")]
    pub include_cbor: Option<bool>,
}

#[napi(object)]
pub struct JsWalRangeResult {
    pub frames: Buffer,
    #[napi(js_name = "recordCount")]
    pub record_count: u32,
    #[napi(js_name = "firstSeq")]
    pub first_seq: BigInt,
    #[napi(js_name = "lastSeq")]
    pub last_seq: BigInt,
    #[napi(js_name = "nextAfterSeq")]
    pub next_after_seq: BigInt,
    #[napi(js_name = "durableHeadSeq")]
    pub durable_head_seq: BigInt,
    #[napi(js_name = "committedThroughSeq")]
    pub committed_through_seq: BigInt,
    #[napi(js_name = "hasMore")]
    pub has_more: bool,
}

#[napi(object)]
pub struct JsPruneWalResult {
    #[napi(js_name = "unlinkedSegments")]
    pub unlinked_segments: u32,
    #[napi(js_name = "reclaimedBytes")]
    pub reclaimed_bytes: BigInt,
    #[napi(js_name = "remainingSegments")]
    pub remaining_segments: u32,
    #[napi(js_name = "oldestRetainedSeq")]
    pub oldest_retained_seq: BigInt,
}

#[napi(object)]
pub struct JsDiagnosticsResult {
    #[napi(js_name = "pendingTxCount")]
    pub pending_tx_count: BigInt,
    #[napi(js_name = "pendingTxBytes")]
    pub pending_tx_bytes: BigInt,
    #[napi(js_name = "uncommittedUtxoCount")]
    pub uncommitted_utxo_count: BigInt,
    #[napi(js_name = "spentBaseOutrefCount")]
    pub spent_base_outref_count: BigInt,
    #[napi(js_name = "spentUncommittedOutrefCount")]
    pub spent_uncommitted_outref_count: BigInt,
    #[napi(js_name = "baseUtxoCount")]
    pub base_utxo_count: BigInt,
    #[napi(js_name = "nextAcceptSeq")]
    pub next_accept_seq: BigInt,
    #[napi(js_name = "durableHeadSeq")]
    pub durable_head_seq: BigInt,
    #[napi(js_name = "committedThroughSeq")]
    pub committed_through_seq: BigInt,
    #[napi(js_name = "committedHeaderHashHex")]
    pub committed_header_hash_hex: String,
    #[napi(js_name = "segmentCount")]
    pub segment_count: u32,
    #[napi(js_name = "activeSegmentId")]
    pub active_segment_id: BigInt,
    #[napi(js_name = "activeSegmentBytes")]
    pub active_segment_bytes: BigInt,
    #[napi(js_name = "totalWalBytes")]
    pub total_wal_bytes: BigInt,
    #[napi(js_name = "totalFsyncs")]
    pub total_fsyncs: BigInt,
    #[napi(js_name = "totalGroupCommittedRecords")]
    pub total_group_committed_records: BigInt,
    #[napi(js_name = "totalGroupCommittedBytes")]
    pub total_group_committed_bytes: BigInt,
    #[napi(js_name = "lastFsyncLatencyUs")]
    pub last_fsync_latency_us: BigInt,
    #[napi(js_name = "maxFsyncLatencyUs")]
    pub max_fsync_latency_us: BigInt,
    #[napi(js_name = "totalEvictedTxs")]
    pub total_evicted_txs: BigInt,
    #[napi(js_name = "totalForeignIncludedTxs")]
    pub total_foreign_included_txs: BigInt,
    #[napi(js_name = "totalForeignConflictedTxs")]
    pub total_foreign_conflicted_txs: BigInt,
}

fn parse_selection_options(opts: Option<JsSelectionOptions>) -> NapiResult<BatchSelectionOptions> {
    let mut out = BatchSelectionOptions::default();
    let Some(opts) = opts else {
        return Ok(out);
    };
    if let Some(order) = opts.order {
        out.order = match order.as_str() {
            "accept_seq" => OrderMode::AcceptSeq,
            "ancestor_fee_rate" => OrderMode::AncestorFeeRate,
            other => {
                return Err(napi::Error::from_reason(format!(
                    "Unsupported order mode: {other}"
                )));
            }
        };
    }
    if let Some(max_txs) = opts.max_txs {
        out.max_txs = max_txs as usize;
    }
    out.max_bytes = opt_bigint_to_u64(opts.max_bytes, u64::MAX, "maxBytes")?;
    out.max_ex_units_mem = opt_bigint_to_u64(opts.max_ex_units_mem, u64::MAX, "maxExUnitsMem")?;
    out.max_ex_units_steps =
        opt_bigint_to_u64(opts.max_ex_units_steps, u64::MAX, "maxExUnitsSteps")?;
    if let Some(v) = opts.include_undurable {
        out.include_undurable = v;
    }
    if let Some(v) = opts.include_cbor {
        out.include_cbor = v;
    }
    Ok(out)
}

#[napi(js_name = "nativeSelfTest")]
pub fn native_self_test() -> NapiResult<String> {
    let check = crc32c(b"123456789");
    if check != 0xE306_9283 {
        return Err(napi::Error::from_reason(format!(
            "CRC32C self-test failed: got {check:#010x}"
        )));
    }
    Ok(format!(
        "{{\"status\":\"pass\",\"walVersion\":{WAL_SEGMENT_VERSION},\"crc32cCheck\":\"0x{check:08x}\"}}"
    ))
}

#[napi(js_name = "open")]
pub fn open(
    config: JsOpenConfig,
    base_utxos_packed: Option<Uint8Array>,
) -> NapiResult<JsOpenResult> {
    let mut wal = WalConfig::new(config.wal_dir);
    if let Some(v) = config.segment_max_bytes {
        wal.segment_max_bytes = bigint_to_u64(v, "segmentMaxBytes")?;
    }
    if let Some(v) = config.group_commit_window_us {
        wal.group_commit_window_us = u64::from(v);
    }
    if let Some(v) = config.group_commit_max_bytes {
        wal.group_commit_max_bytes = v as usize;
    }
    if let Some(v) = config.group_commit_max_records {
        wal.group_commit_max_records = v as usize;
    }
    if let Some(mode) = config.sync_mode {
        wal.sync_mode = match mode.as_str() {
            "fdatasync" => SyncMode::Fdatasync,
            "fsync" => SyncMode::Fsync,
            "nosync" => SyncMode::NoSync,
            other => {
                return Err(napi::Error::from_reason(format!(
                    "Unsupported syncMode: {other}"
                )));
            }
        };
    }

    let mut dag = DagConfig::default();
    if let Some(v) = config.require_base_utxos {
        dag.require_base_utxos = v;
    }
    if let Some(v) = config.weight_per_byte {
        dag.weight_per_byte = bigint_to_u64(v, "weightPerByte")?;
    }
    if let Some(v) = config.mem_units_per_weight {
        dag.mem_units_per_weight = bigint_to_u64(v, "memUnitsPerWeight")?;
    }
    if let Some(v) = config.steps_per_weight {
        dag.steps_per_weight = bigint_to_u64(v, "stepsPerWeight")?;
    }

    let initial_base = match base_utxos_packed {
        Some(buf) => decode_utxo_list(buf.as_ref()).map_err(map_err)?,
        None => Vec::new(),
    };

    let (engine, summary) = catch_unwind(AssertUnwindSafe(|| {
        let no_lookup: Option<&fn(&[u8]) -> bool> = None;
        MempoolEngine::open_with_recovery(EngineConfig { wal, dag }, initial_base, no_lookup)
    }))
    .map_err(|_| napi::Error::from_reason("MempoolEngine::open panicked"))?
    .map_err(map_err)?;

    let handle = NEXT_HANDLE.fetch_add(1, Ordering::Relaxed);
    {
        let mut guard = handles().lock().unwrap_or_else(|e| e.into_inner());
        guard.insert(handle, engine);
    }

    Ok(JsOpenResult {
        handle,
        committed_through_seq: BigInt::from(summary.committed_through_seq),
        committed_header_hash: Buffer::from(summary.committed_header_hash.to_vec()),
        recovered_tx_count: BigInt::from(summary.recovered_tx_count),
        recovered_wal_records: BigInt::from(summary.recovered_wal_records),
        truncated_tail_bytes: BigInt::from(summary.truncated_tail_bytes),
        next_accept_seq: BigInt::from(summary.next_accept_seq),
        durable_head_seq: BigInt::from(summary.durable_head_seq),
        segment_count: summary.segment_count,
    })
}

#[napi(js_name = "admitBatchAsync")]
pub fn admit_batch_async(env: Env, handle: u32, batch_packed: Uint8Array) -> NapiResult<JsObject> {
    let engine = get_engine(handle)?;
    let (all_or_nothing, txs) = decode_admit_batch(batch_packed.as_ref()).map_err(map_err)?;
    let (deferred, promise) = env.create_deferred::<Buffer, _>()?;

    let enqueue_res = catch_unwind(AssertUnwindSafe(|| {
        engine.admit_batch_with_callback(
            txs,
            all_or_nothing,
            Box::new(move |res| match res {
                Ok(outcome) => {
                    let encoded = encode_admit_result(&outcome);
                    deferred.resolve(move |_| Ok(Buffer::from(encoded)));
                }
                Err(msg) => deferred.reject(napi::Error::from_reason(msg)),
            }),
        )
    }))
    .map_err(|_| napi::Error::from_reason("admitBatchAsync panicked"))?;

    if let Err(err) = enqueue_res {
        return Err(map_err(err));
    }
    Ok(promise)
}

#[napi(js_name = "advanceWatermarkAsync")]
pub fn advance_watermark_async(
    env: Env,
    handle: u32,
    wal_end_seq: BigInt,
    header_hash: Uint8Array,
) -> NapiResult<JsObject> {
    let engine = get_engine(handle)?;
    let seq = bigint_to_u64(wal_end_seq, "walEndSeq")?;
    let hash_bytes = header_hash.as_ref();
    if hash_bytes.len() != 28 {
        return Err(napi::Error::from_reason(format!(
            "headerHash must be 28 bytes, got {}",
            hash_bytes.len()
        )));
    }
    let mut hash: HeaderHash = [0u8; 28];
    hash.copy_from_slice(hash_bytes);

    let (deferred, promise) = env.create_deferred::<JsAdvanceWatermarkResult, _>()?;
    let enqueue_res = catch_unwind(AssertUnwindSafe(|| {
        engine.advance_committed_watermark_with_callback(
            seq,
            hash,
            Box::new(move |res| match res {
                Ok(summary) => {
                    let out = JsAdvanceWatermarkResult {
                        committed_through_seq: BigInt::from(summary.committed_through_seq),
                        retired_tx_count: BigInt::from(summary.retired_tx_count),
                        remaining_pending_count: BigInt::from(summary.remaining_pending_count),
                    };
                    deferred.resolve(move |_| Ok(out));
                }
                Err(msg) => deferred.reject(napi::Error::from_reason(msg)),
            }),
        )
    }))
    .map_err(|_| napi::Error::from_reason("advanceWatermarkAsync panicked"))?;

    if let Err(err) = enqueue_res {
        return Err(map_err(err));
    }
    Ok(promise)
}

#[napi(js_name = "reconcileForeignBlock")]
pub fn reconcile_foreign_block(handle: u32, payload_packed: Uint8Array) -> NapiResult<Buffer> {
    let engine = get_engine(handle)?;
    let (included, conflicts, produced_base) =
        decode_foreign_reconcile(payload_packed.as_ref()).map_err(map_err)?;
    let res = catch_unwind(AssertUnwindSafe(|| {
        engine.reconcile_foreign_block(&included, &conflicts, produced_base)
    }))
    .map_err(|_| napi::Error::from_reason("reconcileForeignBlock panicked"))?
    .map_err(map_err)?;
    Ok(Buffer::from(encode_foreign_reconcile_result(&res)))
}

#[napi(js_name = "peekCausalBatch")]
pub fn peek_causal_batch(handle: u32, options: Option<JsSelectionOptions>) -> NapiResult<Buffer> {
    let engine = get_engine(handle)?;
    let opts = parse_selection_options(options)?;
    let selected = catch_unwind(AssertUnwindSafe(|| engine.peek_causal_batch(opts)))
        .map_err(|_| napi::Error::from_reason("peekCausalBatch panicked"))?
        .map_err(map_err)?;
    Ok(Buffer::from(encode_selected_batch(&selected)))
}

#[napi(js_name = "drainOrdered")]
pub fn drain_ordered(handle: u32, options: Option<JsSelectionOptions>) -> NapiResult<Buffer> {
    let engine = get_engine(handle)?;
    let opts = parse_selection_options(options)?;
    let selected = catch_unwind(AssertUnwindSafe(|| engine.drain_ordered(opts)))
        .map_err(|_| napi::Error::from_reason("drainOrdered panicked"))?
        .map_err(map_err)?;
    Ok(Buffer::from(encode_selected_batch(&selected)))
}

#[napi(js_name = "readWalRange")]
pub fn read_wal_range(
    handle: u32,
    after_seq: BigInt,
    max_bytes: u32,
    max_records: u32,
) -> NapiResult<JsWalRangeResult> {
    let engine = get_engine(handle)?;
    let after = bigint_to_u64(after_seq, "afterSeq")?;
    let res = catch_unwind(AssertUnwindSafe(|| {
        engine.read_wal_range(after, max_bytes as usize, max_records as usize)
    }))
    .map_err(|_| napi::Error::from_reason("readWalRange panicked"))?
    .map_err(map_err)?;
    Ok(JsWalRangeResult {
        frames: Buffer::from(res.frames),
        record_count: res.record_count,
        first_seq: BigInt::from(res.first_seq),
        last_seq: BigInt::from(res.last_seq),
        next_after_seq: BigInt::from(res.next_after_seq),
        durable_head_seq: BigInt::from(res.durable_head_seq),
        committed_through_seq: BigInt::from(res.committed_through_seq),
        has_more: res.has_more,
    })
}

#[napi(js_name = "pruneWalThrough")]
pub fn prune_wal_through(handle: u32, through_seq: BigInt) -> NapiResult<JsPruneWalResult> {
    let engine = get_engine(handle)?;
    let seq = bigint_to_u64(through_seq, "throughSeq")?;
    let res = catch_unwind(AssertUnwindSafe(|| engine.prune_wal_through(seq)))
        .map_err(|_| napi::Error::from_reason("pruneWalThrough panicked"))?
        .map_err(map_err)?;
    Ok(JsPruneWalResult {
        unlinked_segments: res.unlinked_segments,
        reclaimed_bytes: BigInt::from(res.reclaimed_bytes),
        remaining_segments: res.remaining_segments,
        oldest_retained_seq: BigInt::from(res.oldest_retained_seq),
    })
}

#[napi(js_name = "evictLowestFee")]
pub fn evict_lowest_fee(
    handle: u32,
    max_tx_count: u32,
    target_free_bytes: Option<BigInt>,
) -> NapiResult<Buffer> {
    let engine = get_engine(handle)?;
    let target_bytes = opt_bigint_to_u64(target_free_bytes, 0, "targetFreeBytes")?;
    let res = catch_unwind(AssertUnwindSafe(|| {
        engine.evict_lowest_fee_subtree(max_tx_count as usize, target_bytes)
    }))
    .map_err(|_| napi::Error::from_reason("evictLowestFee panicked"))?
    .map_err(map_err)?;
    Ok(Buffer::from(encode_eviction_result(&res)))
}

#[napi(js_name = "seedBaseUtxos")]
pub fn seed_base_utxos(handle: u32, utxos_packed: Uint8Array) -> NapiResult<u32> {
    let engine = get_engine(handle)?;
    let utxos = decode_utxo_list(utxos_packed.as_ref()).map_err(map_err)?;
    let count = engine.seed_base_utxos(utxos).map_err(map_err)?;
    Ok(count as u32)
}

#[napi(js_name = "applyBaseDelta")]
pub fn apply_base_delta(
    handle: u32,
    spent_packed: Uint8Array,
    produced_packed: Uint8Array,
) -> NapiResult<()> {
    let engine = get_engine(handle)?;
    let spent = decode_outref_list(spent_packed.as_ref()).map_err(map_err)?;
    let produced = decode_utxo_list(produced_packed.as_ref()).map_err(map_err)?;
    engine.apply_base_delta(&spent, produced).map_err(map_err)
}

#[napi(js_name = "hasTx")]
pub fn has_tx(handle: u32, tx_id: Uint8Array) -> NapiResult<bool> {
    let engine = get_engine(handle)?;
    let bytes = tx_id.as_ref();
    if bytes.len() != 32 {
        return Err(napi::Error::from_reason("txId must be 32 bytes"));
    }
    let mut id: TxId = [0u8; 32];
    id.copy_from_slice(bytes);
    engine.has_tx(&id).map_err(map_err)
}

#[napi(js_name = "getLiveUtxo")]
pub fn get_live_utxo(handle: u32, outref: Uint8Array) -> NapiResult<Option<Buffer>> {
    let engine = get_engine(handle)?;
    let found = engine.get_live_utxo(outref.as_ref()).map_err(map_err)?;
    Ok(found.map(Buffer::from))
}

#[napi(js_name = "diagnostics")]
pub fn diagnostics(handle: u32) -> NapiResult<JsDiagnosticsResult> {
    let engine = get_engine(handle)?;
    let d = engine.diagnostics().map_err(map_err)?;
    Ok(JsDiagnosticsResult {
        pending_tx_count: BigInt::from(d.pending_tx_count),
        pending_tx_bytes: BigInt::from(d.pending_tx_bytes),
        uncommitted_utxo_count: BigInt::from(d.uncommitted_utxo_count),
        spent_base_outref_count: BigInt::from(d.spent_base_outref_count),
        spent_uncommitted_outref_count: BigInt::from(d.spent_uncommitted_outref_count),
        base_utxo_count: BigInt::from(d.base_utxo_count),
        next_accept_seq: BigInt::from(d.next_accept_seq),
        durable_head_seq: BigInt::from(d.durable_head_seq),
        committed_through_seq: BigInt::from(d.committed_through_seq),
        committed_header_hash_hex: bytes_to_hex(&d.committed_header_hash),
        segment_count: d.segment_count,
        active_segment_id: BigInt::from(d.active_segment_id),
        active_segment_bytes: BigInt::from(d.active_segment_bytes),
        total_wal_bytes: BigInt::from(d.total_wal_bytes),
        total_fsyncs: BigInt::from(d.total_fsyncs),
        total_group_committed_records: BigInt::from(d.total_group_committed_records),
        total_group_committed_bytes: BigInt::from(d.total_group_committed_bytes),
        last_fsync_latency_us: BigInt::from(d.last_fsync_latency_us),
        max_fsync_latency_us: BigInt::from(d.max_fsync_latency_us),
        total_evicted_txs: BigInt::from(d.total_evicted_txs),
        total_foreign_included_txs: BigInt::from(d.total_foreign_included_txs),
        total_foreign_conflicted_txs: BigInt::from(d.total_foreign_conflicted_txs),
    })
}

#[napi(js_name = "close")]
pub fn close(handle: u32) -> NapiResult<()> {
    let removed = {
        let mut guard = handles().lock().unwrap_or_else(|e| e.into_inner());
        guard.remove(&handle)
    };
    if let Some(engine) = removed {
        engine.close();
    }
    Ok(())
}
