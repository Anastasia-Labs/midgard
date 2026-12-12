mod common;

use std::time::Instant;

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
    let phas_total_ms = phas_start.elapsed().as_millis();
    println!("3x 150k PHAS roots total: {phas_total_ms} ms (gate < 1500 ms)");
    assert!(
        phas_total_ms < 1500,
        "3x 150k PHAS roots took {phas_total_ms} ms >= 1500 ms"
    );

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
        let stream = encode_stream(root, &[ops]);
        let (k, p) = client.request(7, &root);
        assert_eq!(k, 8);
        let gen_id: [u8; 16] = p[..16].try_into().unwrap();
        let mut req = gen_id.to_vec();
        req.extend_from_slice(&stream);
        let (k, p) = client.request(9, &req);
        assert_eq!(k, 10);
        let cand: [u8; 32] = p[16..48].try_into().unwrap();
        let mut promo = gen_id.to_vec();
        promo.extend_from_slice(&0u64.to_le_bytes());
        let (k, _) = client.request(29, &promo);
        assert_eq!(k, 30);
        root = cand;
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
    let stream_single = encode_stream(root, &[ops_400k_single]);
    let t_total = Instant::now();
    let (k, p) = client.request(7, &root);
    assert_eq!(k, 8);
    let gen_id: [u8; 16] = p[..16].try_into().unwrap();
    let mut req = gen_id.to_vec();
    req.extend_from_slice(&stream_single);
    let t_apply = Instant::now();
    let (k, p) = client.request(9, &req);
    assert_eq!(k, 10);
    let apply_ms = t_apply.elapsed().as_millis();
    let cand: [u8; 32] = p[16..48].try_into().unwrap();
    let proof_ms = u64::from_le_bytes(p[p.len() - 16..p.len() - 8].try_into().unwrap()) / 1_000_000;
    let mut_ms = u64::from_le_bytes(p[p.len() - 8..].try_into().unwrap()) / 1_000_000;

    let t_promo = Instant::now();
    let mut promo = gen_id.to_vec();
    promo.extend_from_slice(&0u64.to_le_bytes());
    let (k, pp) = client.request(29, &promo);
    assert_eq!(k, 30);
    let promo_ms = t_promo.elapsed().as_millis();
    let total_single_ms = t_total.elapsed().as_millis();
    let written = u32::from_le_bytes(pp[40..44].try_into().unwrap());
    let retired = u32::from_le_bytes(pp[44..48].try_into().unwrap());
    let kv_promo_ms = u64::from_le_bytes(pp[48..56].try_into().unwrap()) / 1_000_000;
    let tip_epoch_a = u64::from_le_bytes(pp[32..40].try_into().unwrap());
    root = cand;
    println!(
        "1M UTxO + 400k ops (1 batch event): total={}ms (apply={}ms [proof={}ms mut={}ms], promote={}ms [kv={}ms], written={}, retired={})",
        total_single_ms, apply_ms, proof_ms, mut_ms, promo_ms, kv_promo_ms, written, retired
    );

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
    let stream_100k = encode_stream(root, &events_100k);
    let t_total2 = Instant::now();
    let (k, p) = client.request(7, &root);
    assert_eq!(k, 8);
    let gen_id: [u8; 16] = p[..16].try_into().unwrap();
    let mut req = gen_id.to_vec();
    req.extend_from_slice(&stream_100k);
    let t_apply2 = Instant::now();
    let (k, p) = client.request(9, &req);
    assert_eq!(k, 10);
    let apply2_ms = t_apply2.elapsed().as_millis();
    assert_eq!(u32::from_le_bytes(p[80..84].try_into().unwrap()), 100_000);
    assert_eq!(&p[16..48], &p[84 + 99_999 * 32..84 + 100_000 * 32]);
    let proof2_ms =
        u64::from_le_bytes(p[p.len() - 16..p.len() - 8].try_into().unwrap()) / 1_000_000;
    let mut2_ms = u64::from_le_bytes(p[p.len() - 8..].try_into().unwrap()) / 1_000_000;

    let t_promo2 = Instant::now();
    let mut promo = gen_id.to_vec();
    promo.extend_from_slice(&0u64.to_le_bytes());
    let (k, pp) = client.request(29, &promo);
    assert_eq!(k, 30);
    let promo2_ms = t_promo2.elapsed().as_millis();
    let total_100k_ms = t_total2.elapsed().as_millis();
    let written2 = u32::from_le_bytes(pp[40..44].try_into().unwrap());
    let retired2 = u32::from_le_bytes(pp[44..48].try_into().unwrap());
    let tip_epoch_b = u64::from_le_bytes(pp[32..40].try_into().unwrap());
    println!(
        "1M UTxO + 400k ops (100k events x 4 ops): total={}ms (apply={}ms [proof={}ms mut={}ms], promote={}ms, written={}, retired={})",
        total_100k_ms, apply2_ms, proof2_ms, mut2_ms, promo2_ms, written2, retired2
    );

    // Check diagnostics + RSS + prune_before_epoch!
    let (k, diag) = client.request(17, &[]);
    assert_eq!(k, 18);
    let cached_mib = u64::from_le_bytes(diag[40..48].try_into().unwrap()) / (1024 * 1024);
    let rss_mib = u64::from_le_bytes(diag[72..80].try_into().unwrap()) / 1024;
    let hwm_mib = u64::from_le_bytes(diag[80..88].try_into().unwrap()) / 1024;
    println!("Diagnostics: cached={cached_mib}MiB rss={rss_mib}MiB hwm={hwm_mib}MiB");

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

    assert!(
        total_100k_ms < 2000,
        "1M UTxO + 100k four-operation events took {total_100k_ms} ms >= 2000 ms"
    );
    assert!(
        total_single_ms < 2000,
        "1M UTxO + 400k ops single-batch took {total_single_ms} ms >= 2000 ms"
    );
}
