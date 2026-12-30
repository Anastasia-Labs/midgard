mod common;

use std::time::{Duration, Instant};

use common::{encode_stream, fresh_temp_dir, OwnerClient};
use midgard_mpf_event_flat_wasm::{phas::build_phas_root, EMPTY_ROOT};

fn key_of(i: u64) -> [u8; 32] {
    let mut out = [0u8; 32];
    out[24..].copy_from_slice(&i.to_be_bytes());
    out
}

fn val_of(i: u64) -> [u8; 64] {
    let mut out = [0x55u8; 64];
    out[0..8].copy_from_slice(&i.to_le_bytes());
    out
}

struct Batch {
    elapsed: Duration,
    apply_ms: u128,
    proof_ms: u64,
    mutation_ms: u64,
    promote_ms: u128,
    kv_ms: u64,
    candidate: [u8; 32],
    event_count: u32,
    last_root: Option<[u8; 32]>,
    tip_epoch: u64,
    written: u32,
    retired: u32,
}

fn apply_and_promote(client: &mut OwnerClient, root: [u8; 32], stream: &[u8]) -> Batch {
    let total = Instant::now();
    let (kind, generation) = client.request(7, &root);
    assert_eq!(kind, 8);
    let id = &generation[..16];
    let mut request = id.to_vec();
    request.extend_from_slice(stream);

    let apply = Instant::now();
    let (kind, applied) = client.request(9, &request);
    assert_eq!(kind, 10);
    let apply_ms = apply.elapsed().as_millis();
    let (payload, timings) = applied.split_at(applied.len() - 16);
    let candidate = payload[16..48].try_into().unwrap();
    let event_count = u32::from_le_bytes(payload[80..84].try_into().unwrap());
    let last_root = payload[84..]
        .get(..event_count as usize * 32)
        .and_then(|roots| roots.last_chunk())
        .copied();
    let proof_ms = u64::from_le_bytes(timings[..8].try_into().unwrap()) / 1_000_000;
    let mutation_ms = u64::from_le_bytes(timings[8..].try_into().unwrap()) / 1_000_000;

    let promote = Instant::now();
    let mut promo = id.to_vec();
    promo.extend_from_slice(&0u64.to_le_bytes());
    let (kind, promoted) = client.request(29, &promo);
    assert_eq!(kind, 30);
    let promote_ms = promote.elapsed().as_millis();
    Batch {
        elapsed: total.elapsed(),
        apply_ms,
        proof_ms,
        mutation_ms,
        promote_ms,
        candidate,
        event_count,
        last_root,
        tip_epoch: u64::from_le_bytes(promoted[32..40].try_into().unwrap()),
        written: u32::from_le_bytes(promoted[40..44].try_into().unwrap()),
        retired: u32::from_le_bytes(promoted[44..48].try_into().unwrap()),
        kv_ms: u64::from_le_bytes(promoted[48..56].try_into().unwrap()) / 1_000_000,
    }
}

fn self_rss_hwm_mib() -> (Option<u64>, Option<u64>) {
    let Ok(status) = std::fs::read_to_string("/proc/self/status") else {
        return (None, None);
    };
    let parse = |prefix: &str| {
        status.lines().find_map(|line| {
            let rest = line.strip_prefix(prefix)?;
            let kib = rest.split_whitespace().next()?.parse::<u64>().ok()?;
            Some(kib / 1024)
        })
    };
    (parse("VmRSS:"), parse("VmHWM:"))
}

fn json_opt_u64(v: Option<u64>) -> String {
    v.map_or_else(|| "null".to_string(), |n| n.to_string())
}

#[test]
#[ignore]
fn bench_1m_utxo_400k_ops_and_3x_150k_phas_roots() {
    // Part 1: 3x 150,000-leaf Rayon PHAS root builds (target < 1.5 s total)
    let phas_data: Vec<Vec<([u8; 32], [u8; 64])>> = (0..3u64)
        .map(|t| {
            (0..150_000u64)
                .map(|i| (key_of(t * 1_000_000 + i), val_of(t * 1_000_000 + i)))
                .collect()
        })
        .collect();
    let phas_slices: Vec<Vec<(&[u8], &[u8])>> = phas_data
        .iter()
        .map(|v| {
            v.iter()
                .map(|(k, val)| (k.as_slice(), val.as_slice()))
                .collect()
        })
        .collect();

    let phas_start = Instant::now();
    let mut phas_roots = Vec::new();
    for slices in &phas_slices {
        let t = Instant::now();
        let root = build_phas_root(slices).unwrap();
        println!("PHAS 150k leaves: {} ms", t.elapsed().as_millis());
        phas_roots.push(root);
    }
    let phas_elapsed = phas_start.elapsed();
    let phas_total_ms = phas_elapsed.as_millis();
    let (phas_rss_mib, phas_hwm_mib) = self_rss_hwm_mib();
    println!("3x 150k PHAS roots total: {phas_total_ms} ms (gate < 1500 ms)");

    // Part 2: Seed 1,000,000 live UTxOs into Rust-owned fjall KV store
    let dir = fresh_temp_dir("bench-1m");

    // 2 GiB cache budget (realistic production node cache from memory-budget.ts)
    let mut client = OwnerClient::spawn(&dir, 2 * 1024 * 1024 * 1024);
    let (k, _) = client.request(3, &EMPTY_ROOT);
    assert_eq!(k, 6);

    let mut root = EMPTY_ROOT;
    let seed_start = Instant::now();
    for chunk in 0..5u64 {
        let start = chunk * 200_000;
        let ops: Vec<_> = (start..start + 200_000)
            .map(|i| (1u8, key_of(i), Some(val_of(i))))
            .collect();
        root = apply_and_promote(&mut client, root, &encode_stream(root, &[ops])).candidate;
    }
    println!(
        "Seeded 1,000,000 UTxOs in {} ms",
        seed_start.elapsed().as_millis()
    );

    // Part 3A: 400,000 MPF ops (200k deletes + 200k inserts) as a single batch event (warm cache)
    let ops_400k_single: Vec<(u8, [u8; 32], Option<[u8; 64]>)> = (0..200_000u64)
        .flat_map(|i| {
            [
                (2u8, key_of(i * 5), None),
                (1u8, key_of(1_000_000 + i), Some(val_of(1_000_000 + i))),
            ]
        })
        .collect();
    let single = apply_and_promote(&mut client, root, &encode_stream(root, &[ops_400k_single]));
    let total_single_ms = single.elapsed.as_millis();

    // Part 3B: 400,000 MPF ops (100,000 events x 4 ops/event) computing ALL 100k intermediate roots!
    let events_100k: Vec<Vec<(u8, [u8; 32], Option<[u8; 64]>)>> = (0..100_000u64)
        .map(|ev| {
            let del_a = (ev * 2) * 5 + 1;
            let del_b = (ev * 2 + 1) * 5 + 1;
            let ins_a = 1_200_000 + ev * 2;
            let ins_b = 1_200_000 + ev * 2 + 1;
            vec![
                (2u8, key_of(del_a), None),
                (2u8, key_of(del_b), None),
                (1u8, key_of(ins_a), Some(val_of(ins_a))),
                (1u8, key_of(ins_b), Some(val_of(ins_b))),
            ]
        })
        .collect();
    let events = apply_and_promote(
        &mut client,
        single.candidate,
        &encode_stream(single.candidate, &events_100k),
    );
    let total_100k_ms = events.elapsed.as_millis();

    let (k, diag) = client.request(17, &[]);
    assert_eq!(k, 18);
    let cached_mib = u64::from_le_bytes(diag[40..48].try_into().unwrap()) / (1024 * 1024);
    let rss_mib = u64::from_le_bytes(diag[72..80].try_into().unwrap()) / 1024;
    let hwm_mib = u64::from_le_bytes(diag[80..88].try_into().unwrap()) / 1024;
    println!("Diagnostics: cached={cached_mib}MiB rss={rss_mib}MiB hwm={hwm_mib}MiB");

    let tip_epoch_a = single.tip_epoch;
    let tip_epoch_b = events.tip_epoch;
    let t_prune = Instant::now();
    let (k, pr) = client.request(33, &tip_epoch_b.to_le_bytes());
    assert_eq!(k, 34);
    let deleted = u64::from_le_bytes(pr[0..8].try_into().unwrap());
    println!(
        "Prune before epoch {tip_epoch_b} (from {tip_epoch_a}): deleted={deleted} nodes in {} ms",
        t_prune.elapsed().as_millis()
    );

    client.shutdown();
    let _ = std::fs::remove_dir_all(&dir);

    // PHAS runs in-process before spawning the owner; owner batches share owner diagnostics.
    let emit = |workload: &str,
                operations: u32,
                elapsed: Duration,
                limit: u128,
                mem_scope: &str,
                mem_rss: Option<u64>,
                mem_hwm: Option<u64>,
                details: &str,
                valid: bool| {
        let duration_ms = elapsed.as_millis();
        let ops_per_sec = f64::from(operations) / elapsed.as_secs_f64();
        let status = if valid && duration_ms < limit {
            "passed"
        } else {
            "failed"
        };
        println!("{workload}: {ops_per_sec:.0} ops/s");
        println!(
            "VERIFY_PR_BENCH {{\"suite\":\"mpf-1m\",\"workload\":\"{workload}\",\
             \"operations\":{operations},\"samples\":1,\"durationMs\":{duration_ms},\
             \"throughput\":{{\"value\":{ops_per_sec},\"unit\":\"ops/s\"}},\
             \"latencyMs\":{{\"p50\":null,\"p95\":null,\"p99\":null}},\
             \"memory\":{{\"scope\":\"{mem_scope}\",\"rssMiB\":{},\"hwmMiB\":{}}},\
             {details}\"target\":{{\"metric\":\"durationMs\",\"operator\":\"<\",\"value\":{limit}}},\
             \"status\":\"{status}\"}}",
            json_opt_u64(mem_rss),
            json_opt_u64(mem_hwm),
        );
    };
    let valid_roots = phas_roots
        .iter()
        .enumerate()
        .all(|(i, root)| *root != EMPTY_ROOT && !phas_roots[..i].contains(root));
    emit(
        "phas-3x150k",
        450_000,
        phas_elapsed,
        1500,
        "process",
        phas_rss_mib,
        phas_hwm_mib,
        "",
        valid_roots,
    );
    let batches = [
        ("mpf-1m-single-batch", 1, root, &single),
        ("mpf-1m-100k-events", 100_000, single.candidate, &events),
    ];
    for (workload, count, base, batch) in batches {
        let events_per_sec = f64::from(count) / batch.elapsed.as_secs_f64();
        println!(
            "{workload}: {} ms, {events_per_sec:.2} events/s (apply={}ms [proof={}ms mut={}ms], promote={}ms [kv={}ms], written={}, retired={})",
            batch.elapsed.as_millis(), batch.apply_ms, batch.proof_ms, batch.mutation_ms,
            batch.promote_ms, batch.kv_ms, batch.written, batch.retired
        );
        let details = format!(
            r#""eventsPerSec":{events_per_sec},"breakdownMs":{{"apply":{},"proof":{},"mutation":{},"promote":{}}},"#,
            batch.apply_ms, batch.proof_ms, batch.mutation_ms, batch.promote_ms,
        );
        let valid = batch.written > 0
            && batch.retired > 0
            && batch.candidate != base
            && batch.event_count == count
            && batch.last_root == Some(batch.candidate)
            && deleted > 0
            && hwm_mib < 4096;
        emit(
            workload,
            400_000,
            batch.elapsed,
            2000,
            "owner",
            Some(rss_mib),
            Some(hwm_mib),
            &details,
            valid,
        );
    }

    assert!(valid_roots, "PHAS roots must be distinct and non-empty");
    for (workload, count, base, batch) in batches {
        assert_ne!(batch.candidate, base, "{workload}");
        assert!(batch.written > 0 && batch.retired > 0, "{workload}");
        assert_eq!(batch.event_count, count, "{workload}");
        assert_eq!(batch.last_root, Some(batch.candidate), "{workload}");
    }
    assert!(deleted > 0, "prune did not remove any retired nodes");
    assert!(hwm_mib < 4096, "owner HWM reached {hwm_mib} MiB");
    assert!(
        phas_total_ms < 1500,
        "3x 150k PHAS roots took {phas_total_ms} ms >= 1500 ms"
    );
    assert!(
        total_100k_ms < 2000,
        "1M UTxO + 100k four-operation events took {total_100k_ms} ms >= 2000 ms"
    );
    assert!(
        total_single_ms < 2000,
        "1M UTxO + 400k ops single-batch took {total_single_ms} ms >= 2000 ms"
    );
}
