//! Unified `MempoolEngine` coordinating the single-writer causal DAG with the
//! group-committed segmented WAL, crash recovery, L1 reconciliation, and diagnostics.

use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

use ahash::AHashSet;

use crate::dag::CausalMempoolDag;
use crate::types::{
    AdmitBatchOutcome, AdvanceWatermarkSummary, BatchSelectionOptions, EngineConfig,
    EngineDiagnostics, EngineError, EvictionResult, ForeignReconcileResult, HeaderHash,
    OpenSummary, OutRef, OutputBytes, PruneWalResult, SelectedTx, SyncMode, TxId, TxInput,
    WalRangeReadResult, WalRecord,
};
use crate::wal::{CompletionCallback, FrameKind, FrameMeta, WalHandle, WriteRequest};
use crate::wire::{
    encode_append_tx_from_input_into, encode_evict_frame_into, encode_watermark_frame_into,
};

struct EngineCore {
    dag: CausalMempoolDag,
    committed_through_seq: u64,
    committed_header_hash: HeaderHash,
    total_evicted_txs: u64,
    total_foreign_included_txs: u64,
    total_foreign_conflicted_txs: u64,
}

pub struct MempoolEngine {
    core: Mutex<EngineCore>,
    wal: WalHandle,
    sync_mode: SyncMode,
    closed: AtomicBool,
    // Serializes watermark updates so committed_through_seq stays strictly monotonic.
    watermark_lock: Mutex<u64>,
    // Tracked for fast lock-free diagnostics / sanity checks.
    last_assigned_seq: AtomicU64,
}

impl MempoolEngine {
    /// Opens (or recovers) the WAL and reconstructs the causal DAG.
    ///
    /// - `initial_base_utxos`: optional committed base UTxOs to seed before replay.
    /// - `base_utxo_lookup`: optional predicate for filtering WAL replay against an
    ///   external committed base ledger state (e.g. Task 01 MPF store).
    pub fn open_with_recovery<F>(
        config: EngineConfig,
        initial_base_utxos: Vec<(OutRef, OutputBytes)>,
        base_utxo_lookup: Option<&F>,
    ) -> Result<(Arc<Self>, OpenSummary), EngineError>
    where
        F: Fn(&[u8]) -> bool,
    {
        let sync_mode = config.wal.sync_mode;
        let recovery = WalHandle::open(config.wal)?;
        let mut dag = CausalMempoolDag::new(config.dag);
        if !initial_base_utxos.is_empty() {
            dag.seed_base_utxos(initial_base_utxos);
        }

        // Pass 1: collect all evicted accept_seqs so replacement txs admitted after
        // eviction replay cleanly without colliding with evicted ancestors.
        let mut evicted_seqs: AHashSet<u64> = AHashSet::new();
        for rec in &recovery.records {
            if let WalRecord::Evict { accept_seqs } = rec {
                for &s in accept_seqs {
                    evicted_seqs.insert(s);
                }
            }
        }

        // Pass 2: replay all AppendTx records strictly past `committed_through_seq`.
        let mut recovered_tx_count = 0u64;
        let recovered_wal_records = recovery.records.len() as u64;
        for rec in recovery.records {
            if let WalRecord::AppendTx(append_tx) = rec {
                if append_tx.accept_seq <= recovery.committed_through_seq {
                    continue;
                }
                if evicted_seqs.contains(&append_tx.accept_seq) {
                    continue;
                }
                if dag.replay_wal_tx(append_tx, base_utxo_lookup)? {
                    recovered_tx_count += 1;
                }
            }
        }

        let min_next = recovery
            .max_seen_accept_seq
            .max(recovery.committed_through_seq)
            .saturating_add(1);
        dag.set_min_next_accept_seq(min_next);

        let next_accept_seq = dag.next_accept_seq();
        let durable_head_seq = recovery.wal.durable_head_seq();
        let summary = OpenSummary {
            committed_through_seq: recovery.committed_through_seq,
            committed_header_hash: recovery.committed_header_hash,
            recovered_tx_count,
            recovered_wal_records,
            truncated_tail_bytes: recovery.truncated_tail_bytes,
            next_accept_seq,
            durable_head_seq,
            segment_count: recovery.segment_count,
        };

        let engine = Arc::new(Self {
            core: Mutex::new(EngineCore {
                dag,
                committed_through_seq: recovery.committed_through_seq,
                committed_header_hash: recovery.committed_header_hash,
                total_evicted_txs: 0,
                total_foreign_included_txs: 0,
                total_foreign_conflicted_txs: 0,
            }),
            wal: recovery.wal,
            sync_mode,
            closed: AtomicBool::new(false),
            watermark_lock: Mutex::new(recovery.committed_through_seq),
            last_assigned_seq: AtomicU64::new(next_accept_seq.saturating_sub(1)),
        });

        Ok((engine, summary))
    }

    pub fn open(config: EngineConfig) -> Result<(Arc<Self>, OpenSummary), EngineError> {
        let no_lookup: Option<&fn(&[u8]) -> bool> = None;
        Self::open_with_recovery(config, Vec::new(), no_lookup)
    }

    fn ensure_open(&self) -> Result<(), EngineError> {
        if self.closed.load(Ordering::Acquire) {
            return Err(EngineError::Closed);
        }
        Ok(())
    }

    /// Admits a batch into the single-writer DAG and enqueues its WAL frames into
    /// the group-commit durability engine. Invokes `on_durable` ONLY AFTER `fdatasync`
    /// completes (or immediately if zero txs were accepted).
    pub fn admit_batch_with_callback(
        &self,
        txs: Vec<TxInput>,
        all_or_nothing: bool,
        on_durable: Box<dyn FnOnce(Result<AdmitBatchOutcome, String>) + Send + 'static>,
    ) -> Result<(), EngineError> {
        self.ensure_open()?;

        let outcome = {
            let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
            let (outcome, accepted) = core.dag.admit_batch(txs, all_or_nothing);
            if accepted.is_empty() {
                outcome
            } else {
                let mut frames = Vec::with_capacity(accepted.len() * 256);
                let mut metas = Vec::with_capacity(accepted.len());
                for (seq, tx) in &accepted {
                    let offset = frames.len();
                    encode_append_tx_from_input_into(&mut frames, *seq, tx);
                    let frame_len = frames.len() - offset;
                    metas.push(FrameMeta {
                        offset_in_buf: offset,
                        frame_len,
                        kind: FrameKind::AppendTx { accept_seq: *seq },
                    });
                }
                self.last_assigned_seq
                    .store(outcome.last_accept_seq, Ordering::Release);
                let outcome_for_cb = outcome.clone();
                let cb: CompletionCallback = Box::new(move |res| match res {
                    Ok(()) => on_durable(Ok(outcome_for_cb)),
                    Err(err) => on_durable(Err(err)),
                });
                let req = WriteRequest {
                    frames,
                    metas,
                    urgent: false,
                    on_complete: Some(cb),
                };
                // Enqueue while still holding `core` lock so WAL frame sequence order
                // is guaranteed strictly monotonic across concurrent callers.
                self.wal.enqueue(req)?;
                return Ok(());
            }
        };

        on_durable(Ok(outcome));
        Ok(())
    }

    /// Blocking convenience wrapper around `admit_batch_with_callback` that returns
    /// ONLY AFTER the WAL group-commit `fdatasync` succeeds.
    pub fn admit_batch_sync(
        &self,
        txs: Vec<TxInput>,
        all_or_nothing: bool,
    ) -> Result<AdmitBatchOutcome, EngineError> {
        self.ensure_open()?;

        let (outcome, req_opt) = {
            let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
            let (outcome, accepted) = core.dag.admit_batch(txs, all_or_nothing);
            if accepted.is_empty() {
                (outcome, None)
            } else {
                let mut frames = Vec::with_capacity(accepted.len() * 256);
                let mut metas = Vec::with_capacity(accepted.len());
                for (seq, tx) in &accepted {
                    let offset = frames.len();
                    encode_append_tx_from_input_into(&mut frames, *seq, tx);
                    let frame_len = frames.len() - offset;
                    metas.push(FrameMeta {
                        offset_in_buf: offset,
                        frame_len,
                        kind: FrameKind::AppendTx { accept_seq: *seq },
                    });
                }
                self.last_assigned_seq
                    .store(outcome.last_accept_seq, Ordering::Release);
                let signal = Arc::new((
                    Mutex::new(None::<Result<(), String>>),
                    std::sync::Condvar::new(),
                ));
                let signal_clone = Arc::clone(&signal);
                let req = WriteRequest {
                    frames,
                    metas,
                    urgent: false,
                    on_complete: Some(Box::new(move |res| {
                        let (lock, cvar) = &*signal_clone;
                        let mut slot = lock.lock().unwrap_or_else(|e| e.into_inner());
                        *slot = Some(res);
                        cvar.notify_one();
                    })),
                };
                self.wal.enqueue(req)?;
                (outcome, Some(signal))
            }
        };

        if let Some(signal) = req_opt {
            let (lock, cvar) = &*signal;
            let mut slot = lock.lock().unwrap_or_else(|e| e.into_inner());
            while slot.is_none() {
                slot = cvar.wait(slot).unwrap_or_else(|e| e.into_inner());
            }
            if let Err(msg) = slot.take().unwrap() {
                return Err(EngineError::Poisoned(msg));
            }
        }
        Ok(outcome)
    }

    /// Persists an own-block `Watermark(wal_end_seq, header_hash)` durably to the WAL
    /// and retires all pending DAG transactions with `accept_seq <= wal_end_seq` while
    /// keeping newer chained descendants valid and anchored to the new base.
    pub fn advance_committed_watermark_sync(
        &self,
        wal_end_seq: u64,
        header_hash: HeaderHash,
    ) -> Result<AdvanceWatermarkSummary, EngineError> {
        self.ensure_open()?;
        let mut frames = Vec::with_capacity(64);
        encode_watermark_frame_into(&mut frames, wal_end_seq, &header_hash);
        let frame_len = frames.len();

        let signal = Arc::new((
            Mutex::new(None::<Result<(), String>>),
            std::sync::Condvar::new(),
        ));
        let signal_clone = Arc::clone(&signal);
        {
            let mut queued_wm = self
                .watermark_lock
                .lock()
                .unwrap_or_else(|e| e.into_inner());
            if wal_end_seq < *queued_wm {
                return Err(EngineError::InvalidArgument(format!(
                    "watermark {wal_end_seq} is behind current committed_through_seq {}",
                    *queued_wm
                )));
            }
            let req = WriteRequest {
                frames,
                metas: vec![FrameMeta {
                    offset_in_buf: 0,
                    frame_len,
                    kind: FrameKind::Watermark {
                        committed_through_seq: wal_end_seq,
                        header_hash,
                    },
                }],
                urgent: true,
                on_complete: Some(Box::new(move |res| {
                    let (lock, cvar) = &*signal_clone;
                    let mut slot = lock.lock().unwrap_or_else(|e| e.into_inner());
                    *slot = Some(res);
                    cvar.notify_one();
                })),
            };
            self.wal.enqueue(req)?;
            *queued_wm = wal_end_seq;
        }

        {
            let (lock, cvar) = &*signal;
            let mut slot = lock.lock().unwrap_or_else(|e| e.into_inner());
            while slot.is_none() {
                slot = cvar.wait(slot).unwrap_or_else(|e| e.into_inner());
            }
            if let Err(msg) = slot.take().unwrap() {
                return Err(EngineError::Poisoned(msg));
            }
        }

        let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        let retired_tx_count = core.dag.advance_committed_watermark(wal_end_seq);
        if wal_end_seq >= core.committed_through_seq {
            core.committed_through_seq = wal_end_seq;
            core.committed_header_hash = header_hash;
        }
        core.dag
            .set_min_next_accept_seq(wal_end_seq.saturating_add(1));

        Ok(AdvanceWatermarkSummary {
            committed_through_seq: core.committed_through_seq,
            retired_tx_count,
            remaining_pending_count: core.dag.len() as u64,
        })
    }

    /// Non-blocking callback variant of `advance_committed_watermark` for N-API async.
    pub fn advance_committed_watermark_with_callback(
        self: &Arc<Self>,
        wal_end_seq: u64,
        header_hash: HeaderHash,
        on_done: Box<dyn FnOnce(Result<AdvanceWatermarkSummary, String>) + Send + 'static>,
    ) -> Result<(), EngineError> {
        self.ensure_open()?;
        let mut frames = Vec::with_capacity(64);
        encode_watermark_frame_into(&mut frames, wal_end_seq, &header_hash);
        let frame_len = frames.len();
        let engine = Arc::clone(self);

        let mut queued_wm = self
            .watermark_lock
            .lock()
            .unwrap_or_else(|e| e.into_inner());
        if wal_end_seq < *queued_wm {
            return Err(EngineError::InvalidArgument(format!(
                "watermark {wal_end_seq} is behind current committed_through_seq {}",
                *queued_wm
            )));
        }

        let req = WriteRequest {
            frames,
            metas: vec![FrameMeta {
                offset_in_buf: 0,
                frame_len,
                kind: FrameKind::Watermark {
                    committed_through_seq: wal_end_seq,
                    header_hash,
                },
            }],
            urgent: true,
            on_complete: Some(Box::new(move |res| match res {
                Ok(()) => {
                    let mut core = engine.core.lock().unwrap_or_else(|e| e.into_inner());
                    let retired_tx_count = core.dag.advance_committed_watermark(wal_end_seq);
                    if wal_end_seq >= core.committed_through_seq {
                        core.committed_through_seq = wal_end_seq;
                        core.committed_header_hash = header_hash;
                    }
                    core.dag
                        .set_min_next_accept_seq(wal_end_seq.saturating_add(1));
                    let summary = AdvanceWatermarkSummary {
                        committed_through_seq: core.committed_through_seq,
                        retired_tx_count,
                        remaining_pending_count: core.dag.len() as u64,
                    };
                    on_done(Ok(summary));
                }
                Err(err) => on_done(Err(err)),
            })),
        };
        self.wal.enqueue(req)?;
        *queued_wm = wal_end_seq;
        Ok(())
    }

    pub fn reconcile_foreign_block(
        &self,
        included_tx_ids: &[TxId],
        conflict_spent_outrefs: &[OutRef],
        produced_base_utxos: Vec<(OutRef, OutputBytes)>,
    ) -> Result<ForeignReconcileResult, EngineError> {
        self.ensure_open()?;
        let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        let (result, removed_seqs) = core.dag.reconcile_foreign_block(
            included_tx_ids,
            conflict_spent_outrefs,
            produced_base_utxos,
        )?;
        core.total_foreign_included_txs += result.included_removed.len() as u64;
        core.total_foreign_conflicted_txs += result.conflicted_evicted.len() as u64;

        if !removed_seqs.is_empty() {
            let max_evicted_seq = removed_seqs.iter().copied().max().unwrap_or(0);
            let mut frames = Vec::with_capacity(32 + removed_seqs.len() * 8);
            encode_evict_frame_into(&mut frames, &removed_seqs);
            let frame_len = frames.len();
            // Queued in exact order before any subsequent replacement tx admission.
            self.wal.enqueue(WriteRequest {
                frames,
                metas: vec![FrameMeta {
                    offset_in_buf: 0,
                    frame_len,
                    kind: FrameKind::Evict { max_evicted_seq },
                }],
                urgent: false,
                on_complete: None,
            })?;
        }
        Ok(result)
    }

    pub fn evict_lowest_fee_subtree(
        &self,
        max_tx_count: usize,
        target_free_bytes: u64,
    ) -> Result<EvictionResult, EngineError> {
        self.ensure_open()?;
        let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        let result = core
            .dag
            .evict_lowest_fee_subtree(max_tx_count, target_free_bytes);
        core.total_evicted_txs += result.evicted.len() as u64;

        if !result.evicted.is_empty() {
            let seqs: Vec<u64> = result.evicted.iter().map(|(seq, _)| *seq).collect();
            let max_evicted_seq = seqs.iter().copied().max().unwrap_or(0);
            let mut frames = Vec::with_capacity(32 + seqs.len() * 8);
            encode_evict_frame_into(&mut frames, &seqs);
            let frame_len = frames.len();
            self.wal.enqueue(WriteRequest {
                frames,
                metas: vec![FrameMeta {
                    offset_in_buf: 0,
                    frame_len,
                    kind: FrameKind::Evict { max_evicted_seq },
                }],
                urgent: false,
                on_complete: None,
            })?;
        }
        Ok(result)
    }

    pub fn peek_causal_batch(
        &self,
        opts: BatchSelectionOptions,
    ) -> Result<Vec<SelectedTx>, EngineError> {
        self.ensure_open()?;
        let durable = self.wal.durable_head_seq();
        let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        Ok(core.dag.peek_causal_batch(opts, durable))
    }

    pub fn drain_ordered(
        &self,
        opts: BatchSelectionOptions,
    ) -> Result<Vec<SelectedTx>, EngineError> {
        self.ensure_open()?;
        let durable = self.wal.durable_head_seq();
        let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        Ok(core.dag.drain_ordered(opts, durable))
    }

    pub fn read_wal_range(
        &self,
        after_seq: u64,
        max_bytes: usize,
        max_records: usize,
    ) -> Result<WalRangeReadResult, EngineError> {
        self.ensure_open()?;
        self.wal.read_from_seq(after_seq, max_bytes, max_records)
    }

    /// O(1) WAL segment compaction. Refuses to prune beyond `committed_through_seq`
    /// so unconfirmed recovery records are never deleted prematurely.
    pub fn prune_wal_through(&self, through_seq: u64) -> Result<PruneWalResult, EngineError> {
        self.ensure_open()?;
        let committed = {
            let core = self.core.lock().unwrap_or_else(|e| e.into_inner());
            core.committed_through_seq
        };
        if through_seq > committed {
            return Err(EngineError::InvalidArgument(format!(
                "cannot prune through seq {through_seq} beyond committed_through_seq {committed}"
            )));
        }
        self.wal.prune_through_seq(through_seq, self.sync_mode)
    }

    pub fn seed_base_utxos(&self, utxos: Vec<(OutRef, OutputBytes)>) -> Result<usize, EngineError> {
        self.ensure_open()?;
        let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        Ok(core.dag.seed_base_utxos(utxos))
    }

    pub fn apply_base_delta(
        &self,
        spent: &[OutRef],
        produced: Vec<(OutRef, OutputBytes)>,
    ) -> Result<(), EngineError> {
        self.ensure_open()?;
        let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        core.dag.apply_base_delta(spent, produced);
        Ok(())
    }

    pub fn has_tx(&self, tx_id: &TxId) -> Result<bool, EngineError> {
        self.ensure_open()?;
        let core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        Ok(core.dag.has_tx(tx_id))
    }

    pub fn get_live_utxo(&self, outref: &[u8]) -> Result<Option<Vec<u8>>, EngineError> {
        self.ensure_open()?;
        let core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        Ok(core.dag.get_live_utxo(outref).map(|b| b.to_vec()))
    }

    pub fn verify_dag_invariants(&self) -> Result<(), String> {
        let mut core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        core.dag.verify_invariants()
    }

    pub fn diagnostics(&self) -> Result<EngineDiagnostics, EngineError> {
        self.ensure_open()?;
        let wal_m = self.wal.metrics();
        let core = self.core.lock().unwrap_or_else(|e| e.into_inner());
        Ok(EngineDiagnostics {
            pending_tx_count: core.dag.len() as u64,
            pending_tx_bytes: core.dag.total_tx_bytes(),
            uncommitted_utxo_count: core.dag.uncommitted_utxo_count() as u64,
            spent_base_outref_count: core.dag.spent_base_outref_count() as u64,
            spent_uncommitted_outref_count: core.dag.spent_uncommitted_outref_count() as u64,
            base_utxo_count: core.dag.base_utxo_count() as u64,
            next_accept_seq: core.dag.next_accept_seq(),
            durable_head_seq: wal_m.durable_head_seq,
            committed_through_seq: core.committed_through_seq,
            committed_header_hash: core.committed_header_hash,
            segment_count: wal_m.segment_count,
            active_segment_id: wal_m.active_segment_id,
            active_segment_bytes: wal_m.active_segment_bytes,
            total_wal_bytes: wal_m.total_wal_bytes,
            total_fsyncs: wal_m.total_fsyncs,
            total_group_committed_records: wal_m.total_group_committed_records,
            total_group_committed_bytes: wal_m.total_group_committed_bytes,
            last_fsync_latency_us: wal_m.last_fsync_latency_us,
            max_fsync_latency_us: wal_m.max_fsync_latency_us,
            total_evicted_txs: core.total_evicted_txs,
            total_foreign_included_txs: core.total_foreign_included_txs,
            total_foreign_conflicted_txs: core.total_foreign_conflicted_txs,
        })
    }

    pub fn close(&self) {
        if self.closed.swap(true, Ordering::AcqRel) {
            return;
        }
        self.wal.close();
    }
}

impl Drop for MempoolEngine {
    fn drop(&mut self) {
        self.close();
    }
}
