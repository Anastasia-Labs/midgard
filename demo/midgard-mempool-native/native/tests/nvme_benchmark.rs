use std::sync::Arc;
use std::thread;
use std::time::Instant;

use midgard_mempool_native::engine::MempoolEngine;
use midgard_mempool_native::types::{
    EngineConfig, OutRef, OutputBytes, SyncMode, TxId, TxInput, SUBMIT_SOURCE_NATIVE,
};

fn make_tx_id(seed: u64) -> TxId {
    let mut id = [0u8; 32];
    id[0..8].copy_from_slice(&seed.to_le_bytes());
    id[8..16].copy_from_slice(&seed.wrapping_mul(0x9E37_79B9_7F4A_7C15).to_le_bytes());
    id[16..24].copy_from_slice(&(seed ^ 0xA5A5_5A5A_1234_5678).to_le_bytes());
    id[24..32].copy_from_slice(&seed.rotate_left(17).to_le_bytes());
    id
}

fn make_outref(tx_seed: u64, index: u32) -> OutRef {
    let mut buf = Vec::with_capacity(36);
    buf.extend_from_slice(&make_tx_id(tx_seed));
    buf.extend_from_slice(&index.to_le_bytes());
    buf.into_boxed_slice()
}

fn make_output(seed: u64) -> OutputBytes {
    let mut buf = vec![0xA1u8; 48];
    buf[0..8].copy_from_slice(&seed.to_le_bytes());
    buf.into_boxed_slice()
}

fn make_tx(seed: u64, fee: u64, spent: Vec<OutRef>) -> TxInput {
    let mut cbor = vec![0x84u8; 320];
    cbor[0..8].copy_from_slice(&seed.to_le_bytes());
    TxInput {
        submit_source: SUBMIT_SOURCE_NATIVE,
        fee,
        ex_units_mem: 0,
        ex_units_steps: 0,
        tx_id: make_tx_id(seed),
        tx_cbor: cbor.into_boxed_slice(),
        spent_outrefs: spent,
        produced_outputs: vec![
            (make_outref(seed, 0), make_output(seed * 2)),
            (make_outref(seed, 1), make_output(seed * 2 + 1)),
        ],
    }
}

#[test]
fn group_commit_real_fdatasync_coalescing_functional() {
    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    cfg.wal.sync_mode = SyncMode::Fdatasync;
    cfg.wal.segment_max_bytes = 16 * 1024 * 1024;
    cfg.wal.group_commit_window_us = 2_000;
    cfg.wal.group_commit_max_records = 1_024;
    cfg.wal.group_commit_max_bytes = 2 * 1024 * 1024;

    let (engine, _) = MempoolEngine::open(cfg.clone()).unwrap();

    let worker_count: u64 = 8;
    let batches_per_worker: u64 = 12;
    let txs_per_batch: u64 = 32;
    let total_txs = worker_count * batches_per_worker * txs_per_batch; // 3,072 durable chained txs

    let mut handles = Vec::new();
    for worker_id in 0..worker_count {
        let eng = Arc::clone(&engine);
        handles.push(thread::spawn(move || {
            let mut prev_outref = make_outref(800_000_000 + worker_id, 0);
            for b in 0..batches_per_worker {
                let mut batch = Vec::with_capacity(txs_per_batch as usize);
                for i in 0..txs_per_batch {
                    let seed = (worker_id + 1) * 500_000 + b * txs_per_batch + i + 1;
                    let tx = make_tx(seed, 250 + i, vec![prev_outref.clone()]);
                    prev_outref = make_outref(seed, 0);
                    batch.push(tx);
                }
                let outcome = eng.admit_batch_sync(batch, true).unwrap();
                assert_eq!(outcome.accepted_count as u64, txs_per_batch);
            }
        }));
    }

    for h in handles {
        h.join().unwrap();
    }

    let diag = engine.diagnostics().unwrap();
    assert_eq!(diag.pending_tx_count, total_txs);
    assert!(diag.total_fsyncs > 0, "must execute real fdatasyncs");
    let avg_txs_per_fsync = total_txs as f64 / diag.total_fsyncs as f64;
    assert!(
        avg_txs_per_fsync > txs_per_batch as f64,
        "expected concurrent batches to coalesce per fdatasync (avg={avg_txs_per_fsync:.1}, batch={txs_per_batch})"
    );
    engine.verify_dag_invariants().unwrap();
    engine.close();

    // Reopen from disk and confirm 100% of durably acknowledged txs recover.
    let (reopened, summary) = MempoolEngine::open(cfg).unwrap();
    assert_eq!(summary.recovered_tx_count, total_txs);
    assert_eq!(summary.truncated_tail_bytes, 0);
    reopened.verify_dag_invariants().unwrap();
    reopened.close();
}

#[test]
#[ignore = "Dedicated-NVMe wall-clock latency gate; run with -- --ignored --nocapture"]
fn nvme_group_commit_real_fdatasync_throughput_and_p99_latency() {
    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    cfg.wal.sync_mode = SyncMode::Fdatasync;
    cfg.wal.segment_max_bytes = 64 * 1024 * 1024;
    cfg.wal.group_commit_window_us = 2_000;
    cfg.wal.group_commit_max_records = 1_024;
    cfg.wal.group_commit_max_bytes = 2 * 1024 * 1024;

    let (engine, _) = MempoolEngine::open(cfg).unwrap();

    // Warm up segment file and writer thread before starting the steady-state timer.
    let warmup = engine
        .admit_batch_sync(
            vec![make_tx(888_888_888, 100, vec![make_outref(888_888_880, 0)])],
            true,
        )
        .unwrap();
    assert_eq!(warmup.accepted_count, 1);

    let worker_count: u64 = 8;
    let batches_per_worker: u64 = 100;
    let txs_per_batch: u64 = 64;
    let total_txs = worker_count * batches_per_worker * txs_per_batch; // 51,200 durable chained txs

    let start = Instant::now();
    let mut handles = Vec::new();
    for worker_id in 0..worker_count {
        let eng = Arc::clone(&engine);
        handles.push(thread::spawn(move || {
            let mut latencies_us = Vec::with_capacity(batches_per_worker as usize);
            let mut prev_outref = make_outref(900_000_000 + worker_id, 0);
            for b in 0..batches_per_worker {
                let mut batch = Vec::with_capacity(txs_per_batch as usize);
                for i in 0..txs_per_batch {
                    let seed = (worker_id + 1) * 1_000_000 + b * txs_per_batch + i + 1;
                    let tx = make_tx(seed, 250 + i, vec![prev_outref.clone()]);
                    prev_outref = make_outref(seed, 0);
                    batch.push(tx);
                }
                let t0 = Instant::now();
                let outcome = eng.admit_batch_sync(batch, true).unwrap();
                let elapsed_us = t0.elapsed().as_micros() as u64;
                assert_eq!(outcome.accepted_count as u64, txs_per_batch);
                latencies_us.push(elapsed_us);
            }
            latencies_us
        }));
    }

    let mut all_latencies_us: Vec<u64> = Vec::new();
    for h in handles {
        all_latencies_us.extend(h.join().unwrap());
    }
    let wall_secs = start.elapsed().as_secs_f64();
    let tps = (total_txs as f64) / wall_secs;

    all_latencies_us.sort_unstable();
    let p50_ms = all_latencies_us[all_latencies_us.len() / 2] as f64 / 1000.0;
    let p95_ms = all_latencies_us[(all_latencies_us.len() * 95) / 100] as f64 / 1000.0;
    let p99_ms = all_latencies_us[(all_latencies_us.len() * 99) / 100] as f64 / 1000.0;
    let max_ms = *all_latencies_us.last().unwrap() as f64 / 1000.0;
    let diag = engine.diagnostics().unwrap();

    eprintln!(
        "[NVMe fdatasync Rust bench] total_txs={total_txs} wall={wall_secs:.3}s durable_tps={tps:.0} \
         p50={p50_ms:.2}ms p95={p95_ms:.2}ms p99={p99_ms:.2}ms max={max_ms:.2}ms \
         fsyncs={} max_fsync={:.2}ms avg_txs_per_fsync={:.1}",
        diag.total_fsyncs,
        diag.max_fsync_latency_us as f64 / 1000.0,
        total_txs as f64 / diag.total_fsyncs.max(1) as f64
    );

    assert_eq!(diag.pending_tx_count, total_txs + 1);
    assert!(diag.total_fsyncs > 0, "must have executed real fdatasyncs");
    assert!(
        tps >= 15_000.0,
        "durable TPS {tps:.0} fell below 15,000 TPS gate"
    );
    assert!(
        p99_ms < 15.0,
        "durable commit p99 latency {p99_ms:.2} ms exceeded 15 ms gate"
    );
    engine.close();
}
