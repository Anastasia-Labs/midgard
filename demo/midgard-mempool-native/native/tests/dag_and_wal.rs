use std::collections::{HashMap, HashSet};
use std::fs::{self, OpenOptions};
use std::io::{Seek, SeekFrom, Write};

use midgard_mempool_native::engine::MempoolEngine;
use midgard_mempool_native::types::{
    AdmitStatus, BatchSelectionOptions, EngineConfig, EngineError, OrderMode, OutRef, OutputBytes,
    SyncMode, TxId, TxInput, WalRecord, SUBMIT_SOURCE_NATIVE, SUBMIT_SOURCE_PEER,
};
use midgard_mempool_native::wal::segment_filename;
use midgard_mempool_native::wire::{
    decode_wal_record_payload, encode_evict_frames_chunked_into, parse_frame_header,
    verify_frame_crc, MAX_BATCH_TXS, MAX_RECONCILE_IO_ITEMS, RECORD_TYPE_APPEND_TX,
    RECORD_TYPE_EVICT, WAL_FRAME_HEADER_BYTES,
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

fn make_tx(
    seed: u64,
    fee: u64,
    cbor_len: usize,
    spent: Vec<OutRef>,
    produced_count: u32,
) -> TxInput {
    let mut cbor = vec![0x84u8; cbor_len.max(16)];
    cbor[0..8].copy_from_slice(&seed.to_le_bytes());
    let mut produced = Vec::with_capacity(produced_count as usize);
    for idx in 0..produced_count {
        produced.push((
            make_outref(seed, idx),
            make_output(seed * 100 + u64::from(idx)),
        ));
    }
    TxInput {
        submit_source: SUBMIT_SOURCE_NATIVE,
        fee,
        ex_units_mem: 0,
        ex_units_steps: 0,
        tx_id: make_tx_id(seed),
        tx_cbor: cbor.into_boxed_slice(),
        spent_outrefs: spent,
        produced_outputs: produced,
    }
}

fn assert_topological(selected: &[midgard_mempool_native::types::SelectedTx]) {
    let mut seen: HashSet<u64> = HashSet::with_capacity(selected.len());
    for tx in selected {
        for &parent in &tx.parent_seqs {
            assert!(
                seen.contains(&parent),
                "child seq {} emitted before parent seq {}",
                tx.accept_seq,
                parent
            );
        }
        assert!(seen.insert(tx.accept_seq), "duplicate seq in selection");
    }
}

#[test]
fn deep_chain_depth_50_ordering_and_mid_chain_watermark() {
    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    cfg.wal.group_commit_window_us = 500;
    cfg.dag.require_base_utxos = true;

    let base_outref = make_outref(999_000, 0);
    let (engine, _) = MempoolEngine::open_with_recovery(
        cfg,
        vec![(base_outref.clone(), make_output(999_000))],
        None::<&fn(&[u8]) -> bool>,
    )
    .unwrap();

    // Build a depth-50 chain across multiple batches (some intra-batch, some cross-batch).
    let mut prev_outref = base_outref;
    for chunk_start in (1u64..=50).step_by(5) {
        let mut batch = Vec::new();
        for i in chunk_start..(chunk_start + 5) {
            // Give deeper children progressively higher fees so CPFP ordering is stressed.
            let tx = make_tx(i, i * 100, 200, vec![prev_outref.clone()], 1);
            prev_outref = make_outref(i, 0);
            batch.push(tx);
        }
        let outcome = engine.admit_batch_sync(batch, true).unwrap();
        assert_eq!(outcome.accepted_count, 5);
        assert_eq!(outcome.rejected_count, 0);
        engine.verify_dag_invariants().unwrap();
    }

    let by_seq = engine
        .peek_causal_batch(BatchSelectionOptions {
            order: OrderMode::AcceptSeq,
            max_txs: 100,
            ..Default::default()
        })
        .unwrap();
    assert_eq!(by_seq.len(), 50);
    assert_topological(&by_seq);
    for (idx, tx) in by_seq.iter().enumerate() {
        assert_eq!(tx.accept_seq, (idx + 1) as u64);
    }

    let by_fee = engine
        .peek_causal_batch(BatchSelectionOptions {
            order: OrderMode::AncestorFeeRate,
            max_txs: 100,
            ..Default::default()
        })
        .unwrap();
    assert_eq!(by_fee.len(), 50);
    assert_topological(&by_fee);

    // Advance own-block committed watermark through depth 25.
    let header_hash = [0xABu8; 28];
    let wm = engine
        .advance_committed_watermark_sync(25, header_hash)
        .unwrap();
    assert_eq!(wm.committed_through_seq, 25);
    assert_eq!(wm.retired_tx_count, 25);
    assert_eq!(wm.remaining_pending_count, 25);
    engine.verify_dag_invariants().unwrap();

    // Seq 26 must now have zero pending parents (anchored directly to committed base U25).
    let remaining = engine
        .peek_causal_batch(BatchSelectionOptions {
            order: OrderMode::AcceptSeq,
            max_txs: 100,
            ..Default::default()
        })
        .unwrap();
    assert_eq!(remaining.len(), 25);
    assert_eq!(remaining[0].accept_seq, 26);
    assert!(remaining[0].parent_seqs.is_empty());
    assert_topological(&remaining);

    // Attempting to double-spend U25 (committed in base, still spent by pending seq 26) MUST fail.
    let evil_tx = make_tx(9_999, 50_000, 200, vec![make_outref(25, 0)], 1);
    let evil_res = engine.admit_batch_sync(vec![evil_tx], false).unwrap();
    assert_eq!(evil_res.accepted_count, 0);
    assert_eq!(evil_res.results[0].status, AdmitStatus::DoubleSpend);
    engine.verify_dag_invariants().unwrap();

    // Reopen from disk and confirm watermark + remaining 25 chained txs survive intact.
    engine.close();
    let mut reopen_cfg = EngineConfig::new(dir.path());
    reopen_cfg.wal.group_commit_window_us = 500;
    let (reopened, summary) = MempoolEngine::open(reopen_cfg).unwrap();
    assert_eq!(summary.committed_through_seq, 25);
    assert_eq!(summary.committed_header_hash, header_hash);
    assert_eq!(summary.recovered_tx_count, 25);
    reopened.verify_dag_invariants().unwrap();
    let after_reopen = reopened
        .peek_causal_batch(BatchSelectionOptions::default())
        .unwrap();
    assert_eq!(after_reopen.len(), 25);
    assert_eq!(after_reopen[0].accept_seq, 26);
    assert_eq!(after_reopen[24].accept_seq, 50);
    assert_topological(&after_reopen);
    reopened.close();
}

#[test]
fn diamond_dag_cpfp_ordering_exunits_weight_and_cascading_eviction() {
    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    cfg.wal.group_commit_window_us = 200;
    let (engine, _) = MempoolEngine::open(cfg).unwrap();

    // Diamond: A (low fee 10) -> B (10) & C (10) -> D (high CPFP fee 10_000).
    let tx_a = make_tx(1, 10, 100, vec![make_outref(1000, 0)], 2);
    let tx_b = make_tx(2, 10, 100, vec![make_outref(1, 0)], 1);
    let tx_c = make_tx(3, 10, 100, vec![make_outref(1, 1)], 1);
    let tx_d = make_tx(
        4,
        10_000,
        100,
        vec![make_outref(2, 0), make_outref(3, 0)],
        1,
    );

    // Medium standalone tx M (fee 500, size 100 => rate 5.0).
    // Diamond total rate = 10_030 / 400 = 25.075 > 5.0!
    let tx_m = make_tx(5, 500, 100, vec![make_outref(1001, 0)], 1);

    // Heavy Plutus script spam tx S (same 100 bytes, fee 1000, but 10M mem + 5B steps):
    // weight = 100 + 10_000 + 5_000 = 15_100 => rate = 1000 / 15_100 = 0.066!
    let mut tx_script_spam = make_tx(6, 1_000, 100, vec![make_outref(1002, 0)], 1);
    tx_script_spam.ex_units_mem = 10_000_000;
    tx_script_spam.ex_units_steps = 5_000_000_000;

    // High-fee parent P2 (fee 2000) with ultra-low child C2 (fee 5).
    let tx_p2 = make_tx(7, 2_000, 100, vec![make_outref(1003, 0)], 1);
    let tx_c2 = make_tx(8, 5, 100, vec![make_outref(7, 0)], 1);

    // Low-fee parent P3 (fee 10) with modest child C3 (fee 20) => desc_rate(P3) = 30/200 = 0.15 < desc_rate(C3) = 20/100 = 0.20.
    let tx_p3 = make_tx(9, 10, 100, vec![make_outref(1004, 0)], 1);
    let tx_c3 = make_tx(10, 20, 100, vec![make_outref(9, 0)], 1);

    let out = engine
        .admit_batch_sync(
            vec![
                tx_a,
                tx_b,
                tx_c,
                tx_d,
                tx_m,
                tx_script_spam,
                tx_p2,
                tx_c2,
                tx_p3,
                tx_c3,
            ],
            true,
        )
        .unwrap();
    assert_eq!(out.accepted_count, 10);
    engine.verify_dag_invariants().unwrap();

    // Check CPFP ancestor fee-rate ordering:
    // Top package MUST be diamond {A, B, C, D} (rate 25.075), then P2 (rate 20.0), then M (rate 5.0)!
    let ordered = engine
        .peek_causal_batch(BatchSelectionOptions {
            order: OrderMode::AncestorFeeRate,
            max_txs: 10,
            ..Default::default()
        })
        .unwrap();
    assert_eq!(ordered.len(), 10);
    assert_topological(&ordered);

    let top4: Vec<u64> = ordered[0..4].iter().map(|t| t.accept_seq).collect();
    assert_eq!(top4[0], 1, "A must precede B, C, D");
    assert_eq!(top4[3], 4, "D must come after B and C");
    assert_eq!(ordered[4].accept_seq, 7, "P2 (rate 20) must follow diamond");
    assert_eq!(ordered[5].accept_seq, 5, "M (rate 5) must follow P2");

    // Eviction 1: lowest descendant rate is C2 (fee 5 / weight 100 = 0.05).
    // Evicting C2 MUST preserve high-fee parent P2 and restore P2's output!
    let ev1 = engine.evict_lowest_fee_subtree(1, 0).unwrap();
    assert_eq!(ev1.evicted.len(), 1);
    assert_eq!(ev1.evicted[0].0, 8);
    assert!(engine.has_tx(&make_tx_id(7)).unwrap());
    assert!(engine.get_live_utxo(&make_outref(7, 0)).unwrap().is_some());
    engine.verify_dag_invariants().unwrap();

    // Eviction 2: next lowest is script spam tx 6 (rate 1000 / 15100 = 0.066).
    let ev2 = engine.evict_lowest_fee_subtree(1, 0).unwrap();
    assert_eq!(ev2.evicted.len(), 1);
    assert_eq!(ev2.evicted[0].0, 6);
    engine.verify_dag_invariants().unwrap();

    // Eviction 3: next lowest is P3 (desc_rate 0.15 < C3 0.20) -> MUST cascade evict BOTH P3 and C3!
    let ev3 = engine.evict_lowest_fee_subtree(1, 0).unwrap();
    let ev3_seqs: HashSet<u64> = ev3.evicted.iter().map(|(s, _)| *s).collect();
    assert_eq!(ev3_seqs, HashSet::from([9, 10]));
    engine.verify_dag_invariants().unwrap();

    // Verify replacement tx spending P3's freed base input survives WAL crash/reopen!
    let replacement = make_tx(11, 8_000, 100, vec![make_outref(1004, 0)], 1);
    let rep_res = engine.admit_batch_sync(vec![replacement], true).unwrap();
    assert_eq!(rep_res.accepted_count, 1);
    let rep_seq = rep_res.first_accept_seq;
    engine.verify_dag_invariants().unwrap();

    engine.close();
    let mut reopen_cfg = EngineConfig::new(dir.path());
    reopen_cfg.wal.group_commit_window_us = 200;
    let (reopened, _) = MempoolEngine::open(reopen_cfg).unwrap();
    reopened.verify_dag_invariants().unwrap();
    assert!(reopened.has_tx(&make_tx_id(11)).unwrap());
    assert!(!reopened.has_tx(&make_tx_id(9)).unwrap());
    assert!(!reopened.has_tx(&make_tx_id(10)).unwrap());
    assert!(!reopened.has_tx(&make_tx_id(8)).unwrap());
    assert!(reopened.has_tx(&make_tx_id(7)).unwrap());
    assert_eq!(
        reopened
            .peek_causal_batch(BatchSelectionOptions::default())
            .unwrap()
            .last()
            .unwrap()
            .accept_seq,
        rep_seq
    );
    reopened.close();
}

#[test]
fn foreign_block_reconcile_partial_inclusion_and_conflict_cascade() {
    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    cfg.wal.group_commit_window_us = 200;
    cfg.dag.require_base_utxos = true;

    let base_utxos = vec![
        (make_outref(5000, 0), make_output(5000)), // Chain A
        (make_outref(5001, 0), make_output(5001)), // Chain B
        (make_outref(5002, 0), make_output(5002)), // Chain C
        (make_outref(5003, 0), make_output(5003)), // Chain D
    ];
    let (engine, _) =
        MempoolEngine::open_with_recovery(cfg, base_utxos, None::<&fn(&[u8]) -> bool>).unwrap();

    // Chain A: A1(1) -> A2(2) -> A3(3)
    let a1 = make_tx(1, 500, 120, vec![make_outref(5000, 0)], 1);
    let a2 = make_tx(2, 500, 120, vec![make_outref(1, 0)], 1);
    let a3 = make_tx(3, 500, 120, vec![make_outref(2, 0)], 1);
    // Chain B: B1(4) -> B2(5) -> B3(6) -> B4(7)
    let b1 = make_tx(4, 500, 120, vec![make_outref(5001, 0)], 1);
    let b2 = make_tx(5, 500, 120, vec![make_outref(4, 0)], 1);
    let b3 = make_tx(6, 500, 120, vec![make_outref(5, 0)], 1);
    let b4 = make_tx(7, 500, 120, vec![make_outref(6, 0)], 1);
    // Chain C: C1(8) -> C2(9)
    let c1 = make_tx(8, 500, 120, vec![make_outref(5002, 0)], 1);
    let c2 = make_tx(9, 500, 120, vec![make_outref(8, 0)], 1);
    // Chain D: D1(10) -> D2(11)
    let d1 = make_tx(10, 500, 120, vec![make_outref(5003, 0)], 1);
    let d2 = make_tx(11, 500, 120, vec![make_outref(10, 0)], 1);

    let res = engine
        .admit_batch_sync(vec![a1, a2, a3, b1, b2, b3, b4, c1, c2, d1, d2], true)
        .unwrap();
    assert_eq!(res.accepted_count, 11);
    engine.verify_dag_invariants().unwrap();

    // Foreign block:
    // - includes A1 and C1 (and passes ALL outrefs spent by the foreign block, including A1's and C1's inputs!)
    // - spends B1's base input (5001) via a competing foreign tx -> MUST cascade evict B1, B2, B3, B4!
    // - spends C1's output (8, 0) via another foreign tx -> MUST evict C2 while C1 is retired as included!
    let reconcile = engine
        .reconcile_foreign_block(
            &[make_tx_id(1), make_tx_id(8)],
            &[
                make_outref(5000, 0), // spent by included A1 (must NOT falsely conflict A2/A3!)
                make_outref(5002, 0), // spent by included C1
                make_outref(5001, 0), // conflict with B1 -> cascades B1..B4
                make_outref(8, 0),    // conflict with C2 on C1's newly committed output!
            ],
            vec![(make_outref(8888, 0), make_output(8888))],
        )
        .unwrap();
    engine.verify_dag_invariants().unwrap();

    let included: HashSet<TxId> = reconcile.included_removed.into_iter().collect();
    assert_eq!(included, HashSet::from([make_tx_id(1), make_tx_id(8)]));

    let conflicted: HashSet<TxId> = reconcile.conflicted_evicted.into_iter().collect();
    assert_eq!(
        conflicted,
        HashSet::from([
            make_tx_id(4),
            make_tx_id(5),
            make_tx_id(6),
            make_tx_id(7),
            make_tx_id(9),
        ])
    );
    assert_eq!(reconcile.surviving_count, 4); // A2, A3, D1, D2

    let surviving = engine
        .peek_causal_batch(BatchSelectionOptions::default())
        .unwrap();
    let surviving_ids: Vec<TxId> = surviving.iter().map(|t| t.tx_id).collect();
    assert_eq!(
        surviving_ids,
        vec![make_tx_id(2), make_tx_id(3), make_tx_id(10), make_tx_id(11)]
    );
    assert!(surviving[0].parent_seqs.is_empty()); // A2 now anchored to committed A1 output
    assert_eq!(surviving[1].parent_seqs, vec![2]); // A3 still child of A2
    assert_topological(&surviving);
    engine.close();

    // Now test fresh recovery from WAL against the new L1 committed base UTxO lookup
    // (simulating crash right after foreign block landed, BEFORE any Evict was even needed):
    let post_foreign_base: HashSet<Vec<u8>> = HashSet::from([
        make_outref(1, 0).to_vec(),    // A1 output committed on L1
        make_outref(5003, 0).to_vec(), // D1 base input still unspent on L1
        make_outref(8888, 0).to_vec(), // foreign tx output
    ]);
    let mut cfg2 = EngineConfig::new(dir.path());
    cfg2.wal.group_commit_window_us = 200;
    cfg2.dag.require_base_utxos = true;
    let lookup = |outref: &[u8]| post_foreign_base.contains(outref);
    let (recovered, _) =
        MempoolEngine::open_with_recovery(cfg2, Vec::new(), Some(&lookup)).unwrap();
    recovered.verify_dag_invariants().unwrap();
    let rec_txs = recovered
        .peek_causal_batch(BatchSelectionOptions::default())
        .unwrap();
    assert_eq!(
        rec_txs.iter().map(|t| t.tx_id).collect::<Vec<_>>(),
        vec![make_tx_id(2), make_tx_id(3), make_tx_id(10), make_tx_id(11)]
    );
    recovered.close();
}

#[test]
fn atomic_batch_all_or_nothing_and_partial_rejection_no_pollution() {
    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    cfg.wal.group_commit_window_us = 200;
    cfg.dag.require_base_utxos = true;

    let (engine, _) = MempoolEngine::open_with_recovery(
        cfg,
        vec![
            (make_outref(100, 0), make_output(100)),
            (make_outref(101, 0), make_output(101)),
        ],
        None::<&fn(&[u8]) -> bool>,
    )
    .unwrap();

    // All-or-nothing batch with 1 valid tx + 1 missing-input tx => MUST admit 0 txs!
    let good = make_tx(1, 100, 100, vec![make_outref(100, 0)], 1);
    let bad = make_tx(2, 100, 100, vec![make_outref(999, 0)], 1);
    let res = engine
        .admit_batch_sync(vec![good.clone(), bad], true)
        .unwrap();
    assert_eq!(res.accepted_count, 0);
    assert_eq!(res.rejected_count, 2);
    assert_eq!(res.results[0].status, AdmitStatus::BatchAborted);
    assert_eq!(res.results[1].status, AdmitStatus::MissingInput);
    assert!(!engine.has_tx(&make_tx_id(1)).unwrap());
    engine.verify_dag_invariants().unwrap();

    // Per-tx atomic mode: good1 accepted, double-spend rejected, duplicate rejected, good2 accepted.
    let double_spend = make_tx(3, 100, 100, vec![make_outref(100, 0)], 1);
    let dup_good = make_tx(1, 100, 100, vec![make_outref(101, 0)], 1);
    let good2 = make_tx(4, 100, 100, vec![make_outref(101, 0)], 1);
    let res2 = engine
        .admit_batch_sync(vec![good, double_spend, dup_good, good2], false)
        .unwrap();
    assert_eq!(res2.accepted_count, 2);
    assert_eq!(res2.rejected_count, 2);
    assert_eq!(res2.results[0].status, AdmitStatus::Accepted);
    assert_eq!(res2.results[1].status, AdmitStatus::DoubleSpend);
    assert_eq!(res2.results[2].status, AdmitStatus::DuplicateTx);
    assert_eq!(res2.results[3].status, AdmitStatus::Accepted);
    engine.verify_dag_invariants().unwrap();
    engine.close();
}

#[test]
fn torn_tail_truncation_cursor_reads_and_o1_segment_pruning() {
    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    cfg.wal.segment_max_bytes = 4 * 1024; // Small segments to force many rotations
    cfg.wal.group_commit_window_us = 200;

    let (engine, _) = MempoolEngine::open(cfg.clone()).unwrap();

    // Admit 200 txs (~60 KiB total => ~15 rotated segments!).
    let mut all_tx_ids: HashMap<u64, TxId> = HashMap::new();
    for batch_idx in 0u64..20 {
        let mut batch = Vec::new();
        for i in 0u64..10 {
            let seed = batch_idx * 10 + i + 1;
            let mut tx = make_tx(
                seed,
                100 + seed,
                220,
                vec![make_outref(10_000 + seed, 0)],
                1,
            );
            tx.submit_source = if seed % 2 == 0 {
                SUBMIT_SOURCE_PEER
            } else {
                SUBMIT_SOURCE_NATIVE
            };
            all_tx_ids.insert(seed, tx.tx_id);
            batch.push(tx);
        }
        let res = engine.admit_batch_sync(batch, true).unwrap();
        assert_eq!(res.accepted_count, 10);
    }

    let diag = engine.diagnostics().unwrap();
    assert!(
        diag.segment_count >= 10,
        "expected >= 10 segments, got {}",
        diag.segment_count
    );

    // Cursor range reads across all segments with small page limits.
    let mut cursor = 0u64;
    let mut streamed_seqs = Vec::new();
    loop {
        let page = engine.read_wal_range(cursor, 2048, 17).unwrap();
        let mut pos = 0usize;
        while pos < page.frames.len() {
            let hdr = parse_frame_header(&page.frames[pos..pos + WAL_FRAME_HEADER_BYTES]).unwrap();
            let p_start = pos + WAL_FRAME_HEADER_BYTES;
            let p_end = p_start + hdr.payload_len;
            assert!(verify_frame_crc(
                &page.frames[pos..p_start],
                &page.frames[p_start..p_end],
                hdr.stored_crc
            ));
            assert_eq!(hdr.record_type, RECORD_TYPE_APPEND_TX);
            let WalRecord::AppendTx(rec) =
                decode_wal_record_payload(hdr.record_type, &page.frames[p_start..p_end]).unwrap()
            else {
                panic!("expected AppendTx");
            };
            assert_eq!(all_tx_ids[&rec.accept_seq], rec.tx_id);
            streamed_seqs.push(rec.accept_seq);
            pos = p_end;
        }
        cursor = page.next_after_seq;
        if !page.has_more {
            break;
        }
    }
    assert_eq!(streamed_seqs, (1u64..=200).collect::<Vec<_>>());

    // Advance watermark to seq 150 and verify O(1) segment pruning.
    let wm_hash = [0xCDu8; 28];
    assert!(
        engine.prune_wal_through(150).is_err(),
        "must refuse prune past watermark"
    );
    engine
        .advance_committed_watermark_sync(150, wm_hash)
        .unwrap();
    let prune = engine.prune_wal_through(150).unwrap();
    assert!(
        prune.unlinked_segments >= 5,
        "expected multiple unlinked segments, got {}",
        prune.unlinked_segments
    );
    assert!(prune.reclaimed_bytes > 0);
    assert!(prune.remaining_segments >= 1);

    let active_seg_id = engine.diagnostics().unwrap().active_segment_id;
    engine.close();

    // Simulate torn tail on active segment: append partial corrupt frame + corrupt trailing segment!
    let active_path = dir.path().join(segment_filename(active_seg_id));
    {
        let mut f = OpenOptions::new().append(true).open(&active_path).unwrap();
        // Write valid magic + bogus payload + flipped CRC bytes (simulating mid-write SIGKILL).
        f.write_all(&[
            0x31, 0x43, 0x45, 0x52, 0x01, 0, 0, 0, 40, 0, 0, 0, 0xDE, 0xAD, 0xBE, 0xEF,
        ])
        .unwrap();
        f.write_all(&[0xFFu8; 17]).unwrap(); // truncated payload!
        f.sync_data().unwrap();
    }

    // Reopen MUST cleanly truncate the 33-byte torn tail and recover watermark + seqs 151..=200!
    let (reopened, summary) = MempoolEngine::open(cfg.clone()).unwrap();
    assert_eq!(summary.truncated_tail_bytes, 33);
    assert_eq!(summary.committed_through_seq, 150);
    assert_eq!(summary.committed_header_hash, wm_hash);
    assert_eq!(summary.recovered_tx_count, 50);
    reopened.verify_dag_invariants().unwrap();
    let rec = reopened
        .peek_causal_batch(BatchSelectionOptions::default())
        .unwrap();
    assert_eq!(
        rec.iter().map(|t| t.accept_seq).collect::<Vec<_>>(),
        (151u64..=200).collect::<Vec<_>>()
    );

    // Subsequent reopen after truncation must see 0 truncated bytes.
    reopened.close();
    let (reopened2, summary2) = MempoolEngine::open(cfg.clone()).unwrap();
    assert_eq!(summary2.truncated_tail_bytes, 0);
    assert_eq!(summary2.recovered_tx_count, 50);
    reopened2.close();

    // Corrupting a CLOSED non-tail segment MUST fail closed with Corruption!
    let mut seg_files: Vec<_> = fs::read_dir(dir.path())
        .unwrap()
        .map(|e| e.unwrap().path())
        .collect();
    seg_files.sort();
    assert!(seg_files.len() >= 2);
    {
        let mut closed_seg = OpenOptions::new()
            .read(true)
            .write(true)
            .open(&seg_files[0])
            .unwrap();
        closed_seg.seek(SeekFrom::Start(85)).unwrap();
        closed_seg.write_all(&[0xFF, 0xFE, 0xFD, 0xFC]).unwrap();
        closed_seg.sync_data().unwrap();
    }
    let err = MempoolEngine::open(cfg)
        .err()
        .expect("must reject corrupt closed segment");
    assert!(
        err.to_string().contains("corruption")
            || err.to_string().contains("Corruption")
            || err.to_string().contains("CRC32C"),
        "unexpected error: {err}"
    );
}

#[test]
fn prune_preserves_evict_only_segment_until_evicted_seq_is_committed() {
    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    // Calibrated so 50 txs (385 B/frame) + 64 B header = 19,314 B <= 19,320 B:
    // Seg 1: AppendTx(1..=50), Seg 2: AppendTx(51..=100),
    // Seg 3: Evict([75]) + Watermark(50) (zero AppendTx records),
    // Seg 4: AppendTx(101) replacing tx 75 on the same base input.
    cfg.wal.segment_max_bytes = 19_320;
    cfg.wal.group_commit_window_us = 200;

    let (engine, _) = MempoolEngine::open(cfg.clone()).unwrap();

    // Segment 1: seqs 1..=50 (fee = 1_000)
    let mut seg1_batch = Vec::with_capacity(50);
    for seed in 1u64..=50 {
        seg1_batch.push(make_tx(
            seed,
            1_000,
            160,
            vec![make_outref(20_000 + seed, 0)],
            1,
        ));
    }
    assert_eq!(
        engine
            .admit_batch_sync(seg1_batch, true)
            .unwrap()
            .accepted_count,
        50
    );
    assert_eq!(engine.diagnostics().unwrap().segment_count, 1);

    // Segment 2: seqs 51..=100; give seq 75 the lowest fee so eviction targets ONLY seq 75.
    let mut seg2_batch = Vec::with_capacity(50);
    for seed in 51u64..=100 {
        let fee = if seed == 75 { 10 } else { 1_000 };
        seg2_batch.push(make_tx(
            seed,
            fee,
            160,
            vec![make_outref(20_000 + seed, 0)],
            1,
        ));
    }
    assert_eq!(
        engine
            .admit_batch_sync(seg2_batch, true)
            .unwrap()
            .accepted_count,
        50
    );
    assert_eq!(engine.diagnostics().unwrap().segment_count, 2);

    // Evicting tx 75 overflows Segment 2 (19,114 + 28 > 19,120) -> lands in Segment 3.
    let ev = engine.evict_lowest_fee_subtree(1, 0).unwrap();
    assert_eq!(ev.evicted.len(), 1);
    assert_eq!(ev.evicted[0].0, 75);

    // Watermark(50) flushes Evict([75]) + Watermark(50) into Segment 3 (still zero AppendTx!).
    let wm50_hash = [0x50u8; 28];
    engine
        .advance_committed_watermark_sync(50, wm50_hash)
        .unwrap();
    assert_eq!(engine.diagnostics().unwrap().segment_count, 3);

    // Replacement tx 101 spends tx 75's freed base input and rotates to Segment 4.
    let replacement = make_tx(101, 5_000, 19_200, vec![make_outref(20_075, 0)], 1);
    let rep_res = engine.admit_batch_sync(vec![replacement], true).unwrap();
    assert_eq!(rep_res.accepted_count, 1);
    assert_eq!(rep_res.first_accept_seq, 101);
    assert_eq!(engine.diagnostics().unwrap().segment_count, 4);

    // Pruning through seq 50 MUST unlink ONLY Segment 1 — never Segment 3 out of order!
    let prune50 = engine.prune_wal_through(50).unwrap();
    assert_eq!(prune50.unlinked_segments, 1);
    assert_eq!(prune50.remaining_segments, 3);
    assert!(!dir.path().join(segment_filename(1)).exists());
    assert!(dir.path().join(segment_filename(2)).exists());
    assert!(dir.path().join(segment_filename(3)).exists());
    assert!(dir.path().join(segment_filename(4)).exists());

    // Close and reopen: tx 75 MUST stay evicted and replacement tx 101 MUST recover intact!
    engine.close();
    let (reopened, summary) = MempoolEngine::open(cfg.clone()).unwrap();
    assert_eq!(summary.committed_through_seq, 50);
    assert_eq!(summary.committed_header_hash, wm50_hash);
    assert!(!reopened.has_tx(&make_tx_id(75)).unwrap());
    assert!(reopened.has_tx(&make_tx_id(101)).unwrap());
    // 49 surviving txs from 51..=100 (excluding 75) + replacement tx 101 = 50 pending txs.
    assert_eq!(summary.recovered_tx_count, 50);
    reopened.verify_dag_invariants().unwrap();

    // Re-pruning through 50 after reopen must STILL retain Segments 2, 3, and 4.
    let prune50_again = reopened.prune_wal_through(50).unwrap();
    assert_eq!(prune50_again.unlinked_segments, 0);
    assert_eq!(prune50_again.remaining_segments, 3);

    // Once watermark advances through 100 (>= 75), Segments 2 AND 3 prune cleanly together,
    // leaving Segment 4 (holding AppendTx(101)) and Segment 5 (active Watermark(100)).
    reopened
        .advance_committed_watermark_sync(100, [0xA0u8; 28])
        .unwrap();
    let prune100 = reopened.prune_wal_through(100).unwrap();
    assert_eq!(prune100.unlinked_segments, 2);
    assert_eq!(prune100.remaining_segments, 2);
    assert!(!dir.path().join(segment_filename(2)).exists());
    assert!(!dir.path().join(segment_filename(3)).exists());
    assert!(dir.path().join(segment_filename(4)).exists());
    assert!(dir.path().join(segment_filename(5)).exists());
    assert!(reopened.has_tx(&make_tx_id(101)).unwrap());
    reopened.verify_dag_invariants().unwrap();
    reopened.close();
}

#[test]
fn large_batch_limits_and_chunked_evict_frames_roundtrip() {
    assert_eq!(MAX_BATCH_TXS, 250_000);
    assert_eq!(MAX_RECONCILE_IO_ITEMS, 1_000_000);
    assert_eq!(BatchSelectionOptions::default().max_txs, 150_000);

    // 1. Multi-frame chunking when evicting > MAX_BATCH_TXS entries.
    let seqs: Vec<u64> = (1..=(MAX_BATCH_TXS as u64 + 17)).collect();
    let mut frames = Vec::new();
    let spans = encode_evict_frames_chunked_into(&mut frames, &seqs);
    assert_eq!(spans.len(), 2);
    assert_eq!(spans[0].2, MAX_BATCH_TXS as u64);
    assert_eq!(spans[1].2, MAX_BATCH_TXS as u64 + 17);

    let mut decoded_seqs = Vec::with_capacity(seqs.len());
    for (offset, frame_len, _) in spans {
        let slice = &frames[offset..offset + frame_len];
        let hdr = parse_frame_header(slice).unwrap();
        assert_eq!(hdr.record_type, RECORD_TYPE_EVICT);
        let payload = &slice[WAL_FRAME_HEADER_BYTES..WAL_FRAME_HEADER_BYTES + hdr.payload_len];
        assert!(verify_frame_crc(
            &slice[..WAL_FRAME_HEADER_BYTES],
            payload,
            hdr.stored_crc
        ));
        match decode_wal_record_payload(hdr.record_type, payload).unwrap() {
            WalRecord::Evict { accept_seqs } => {
                assert!(accept_seqs.len() <= MAX_BATCH_TXS);
                decoded_seqs.extend(accept_seqs);
            }
            other => panic!("expected Evict record, got {other:?}"),
        }
    }
    assert_eq!(decoded_seqs, seqs);

    // 2. End-to-end >100k batch admit, default-limit selection, eviction, and WAL recovery.
    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    cfg.wal.sync_mode = SyncMode::NoSync;
    cfg.wal.group_commit_window_us = 0;

    let count = 105_000usize;
    let mut batch = Vec::with_capacity(count);
    for i in 1..=(count as u64) {
        batch.push(make_tx(
            i,
            1_000,
            16,
            vec![make_outref(1_000_000 + i, 0)],
            0,
        ));
    }

    let (engine, _) = MempoolEngine::open(cfg.clone()).unwrap();
    let admit = engine.admit_batch_sync(batch, true).unwrap();
    assert_eq!(admit.accepted_count as usize, count);

    let selected = engine
        .peek_causal_batch(BatchSelectionOptions {
            include_cbor: false,
            ..BatchSelectionOptions::default()
        })
        .unwrap();
    assert_eq!(selected.len(), count);

    let evicted = engine.evict_lowest_fee_subtree(count, 0).unwrap();
    assert_eq!(evicted.evicted.len(), count);
    assert_eq!(evicted.remaining_count, 0);
    engine.close();

    let (reopened, summary) = MempoolEngine::open(cfg).unwrap();
    assert_eq!(summary.recovered_tx_count, 0);
    assert_eq!(reopened.diagnostics().unwrap().pending_tx_count, 0);
    reopened.close();
}

#[cfg(unix)]
#[test]
fn wal_poison_failure_leaves_dag_unmutated() {
    use std::os::unix::fs::PermissionsExt;

    let dir = tempfile::tempdir().unwrap();
    let mut cfg = EngineConfig::new(dir.path());
    cfg.wal.sync_mode = SyncMode::NoSync;
    cfg.wal.group_commit_window_us = 0;
    cfg.wal.segment_max_bytes = 512;

    let (engine, _) = MempoolEngine::open(cfg).unwrap();
    let tx1 = make_tx(1, 500, 100, vec![make_outref(10_001, 0)], 1);
    let tx1_id = tx1.tx_id;
    assert_eq!(
        engine
            .admit_batch_sync(vec![tx1], true)
            .unwrap()
            .accepted_count,
        1
    );

    // Make WAL dir read-only so the next segment rotation fails and poisons the WAL.
    fs::set_permissions(dir.path(), fs::Permissions::from_mode(0o555)).unwrap();

    // Trigger rotation (>512 bytes) -> writer poisons the WAL.
    let tx_trigger = make_tx(2, 500, 500, vec![make_outref(10_002, 0)], 1);
    let trigger_res = engine.admit_batch_sync(vec![tx_trigger], true);
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        assert!(matches!(trigger_res, Err(EngineError::Poisoned(_))));

        // Now WAL is poisoned: subsequent mutations MUST fail BEFORE mutating core.dag.
        let diag_before = engine.diagnostics().unwrap();
        let tx3 = make_tx(3, 500, 100, vec![make_outref(10_003, 0)], 1);
        let tx3_id = tx3.tx_id;
        assert!(matches!(
            engine.admit_batch_sync(vec![tx3], true),
            Err(EngineError::Poisoned(_))
        ));
        assert!(!engine.has_tx(&tx3_id).unwrap());

        assert!(matches!(
            engine.reconcile_foreign_block(&[tx1_id], &[], Vec::new()),
            Err(EngineError::Poisoned(_))
        ));
        assert!(engine.has_tx(&tx1_id).unwrap());

        assert!(matches!(
            engine.evict_lowest_fee_subtree(1, 0),
            Err(EngineError::Poisoned(_))
        ));
        assert!(engine.has_tx(&tx1_id).unwrap());

        let diag_after = engine.diagnostics().unwrap();
        assert_eq!(diag_after.pending_tx_count, diag_before.pending_tx_count);
        assert_eq!(diag_after.next_accept_seq, diag_before.next_accept_seq);
        assert_eq!(diag_after.total_evicted_txs, diag_before.total_evicted_txs);
        engine.verify_dag_invariants().unwrap();
    }));

    // Always restore directory permissions so TempDir cleans up.
    let _ = fs::set_permissions(dir.path(), fs::Permissions::from_mode(0o755));
    engine.close();
    if let Err(payload) = result {
        std::panic::resume_unwind(payload);
    }
}
