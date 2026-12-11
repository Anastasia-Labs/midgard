use std::{
    io::{Read, Write},
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    time::Instant,
};

use blake2::{
    digest::{Update, VariableOutput},
    Blake2bVar,
};
use midgard_mpf_event_flat_wasm::{
    phas::build_phas_root, ABSOLUTE_MAX_EVENTS, ABSOLUTE_MAX_OPS, EMPTY_ROOT,
};

const RPC_MAGIC: [u8; 4] = *b"MGRP";
const RPC_SCHEMA: u16 = 2;
const RPC_DIGEST_DOMAIN: &[u8] = b"MIDGARD-MPF-OWNER-RPC-V2";

fn digest(parts: &[&[u8]]) -> [u8; 32] {
    let mut hasher = Blake2bVar::new(32).unwrap();
    for p in parts {
        hasher.update(p);
    }
    let mut out = [0u8; 32];
    hasher.finalize_variable(&mut out).unwrap();
    out
}

fn write_frame(
    writer: &mut impl Write,
    kind: u16,
    request_id: u64,
    epoch: [u8; 16],
    payload: &[u8],
) {
    let frame_bytes = 36 + payload.len() + 32;
    let mut buf = Vec::with_capacity(4 + frame_bytes);
    buf.extend_from_slice(&(frame_bytes as u32).to_le_bytes());
    buf.extend_from_slice(&RPC_MAGIC);
    buf.extend_from_slice(&RPC_SCHEMA.to_le_bytes());
    buf.extend_from_slice(&kind.to_le_bytes());
    buf.extend_from_slice(&request_id.to_le_bytes());
    buf.extend_from_slice(&epoch);
    buf.extend_from_slice(&(payload.len() as u32).to_le_bytes());
    buf.extend_from_slice(payload);
    let checksum = digest(&[RPC_DIGEST_DOMAIN, &buf[4..]]);
    buf.extend_from_slice(&checksum);
    writer.write_all(&buf).unwrap();
    writer.flush().unwrap();
}

fn read_frame(reader: &mut impl Read) -> (u16, u64, [u8; 16], Vec<u8>) {
    let mut len_buf = [0u8; 4];
    reader.read_exact(&mut len_buf).unwrap();
    let frame_bytes = u32::from_le_bytes(len_buf) as usize;
    let mut body = vec![0u8; frame_bytes];
    reader.read_exact(&mut body).unwrap();
    let kind = u16::from_le_bytes(body[6..8].try_into().unwrap());
    let req_id = u64::from_le_bytes(body[8..16].try_into().unwrap());
    let epoch: [u8; 16] = body[16..32].try_into().unwrap();
    let plen = u32::from_le_bytes(body[32..36].try_into().unwrap()) as usize;
    let payload = body[36..36 + plen].to_vec();
    (kind, req_id, epoch, payload)
}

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

fn encode_stream(base_root: [u8; 32], events: &[Vec<(u8, [u8; 32], Option<[u8; 64]>)>]) -> Vec<u8> {
    let op_count: usize = events.iter().map(Vec::len).sum();
    let mut body = Vec::with_capacity(events.len() * 4 + op_count * 72);
    for ev in events {
        body.extend_from_slice(&(ev.len() as u32).to_le_bytes());
        for (kind, key, val) in ev {
            body.push(*kind);
            body.extend_from_slice(&(32u16).to_le_bytes());
            let vbytes: &[u8] = val.as_ref().map(|v| v.as_slice()).unwrap_or(&[]);
            body.extend_from_slice(&(vbytes.len() as u32).to_le_bytes());
            body.extend_from_slice(key);
            body.extend_from_slice(vbytes);
        }
    }
    let mut out = Vec::with_capacity(92 + body.len());
    out.extend_from_slice(b"MEGO");
    out.extend_from_slice(&1u16.to_le_bytes());
    out.extend_from_slice(&0u16.to_le_bytes());
    for v in [
        events.len() as u32,
        op_count as u32,
        ABSOLUTE_MAX_EVENTS as u32,
        ABSOLUTE_MAX_OPS as u32,
        536_870_912u32,
    ] {
        out.extend_from_slice(&v.to_le_bytes());
    }
    out.extend_from_slice(&base_root);
    let d = digest(&[
        b"MIDGARD-MPF-ARCH-G-EVENTS-V1",
        &out[8..28],
        &base_root,
        &body,
    ]);
    out.extend_from_slice(&d);
    out.extend_from_slice(&body);
    out
}

struct Client {
    child: Child,
    epoch: [u8; 16],
    req_id: u64,
}

impl Client {
    fn spawn(db_path: &Path, cache_budget: u64) -> Self {
        let bin = env!("CARGO_BIN_EXE_architecture-g-owner");
        let mut child = Command::new(bin)
            .args(["--rpc", "--db", db_path.to_str().unwrap()])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .unwrap();
        let mut hello = vec![0x11u8; 32];
        hello.extend_from_slice(&cache_budget.to_le_bytes());
        write_frame(child.stdin.as_mut().unwrap(), 1, 1, [0; 16], &hello);
        let (kind, _, epoch, _) = read_frame(child.stdout.as_mut().unwrap());
        assert_eq!(kind, 2);
        Self {
            child,
            epoch,
            req_id: 1,
        }
    }

    fn req(&mut self, kind: u16, payload: &[u8]) -> (u16, Vec<u8>) {
        self.req_id += 1;
        write_frame(
            self.child.stdin.as_mut().unwrap(),
            kind,
            self.req_id,
            self.epoch,
            payload,
        );
        let (rk, _, _, rp) = read_frame(self.child.stdout.as_mut().unwrap());
        (rk, rp)
    }

    fn shutdown(mut self) {
        let (k, _) = self.req(21, &[]);
        assert_eq!(k, 22);
        assert!(self.child.wait().unwrap().success());
    }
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
    let dir: PathBuf =
        std::env::temp_dir().join(format!("midgard-bench-1m-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();

    // 2 GiB cache budget (realistic production node cache from memory-budget.ts)
    let mut client = Client::spawn(&dir, 2 * 1024 * 1024 * 1024);
    let (k, _) = client.req(3, &EMPTY_ROOT);
    assert_eq!(k, 6);

    let mut root = EMPTY_ROOT;
    let seed_start = Instant::now();
    for chunk in 0..5u64 {
        let start = chunk * 200_000;
        let ops: Vec<_> = (start..start + 200_000)
            .map(|i| (1u8, key_of(i), Some(val_of(i))))
            .collect();
        let stream = encode_stream(root, &[ops]);
        let (k, p) = client.req(7, &root);
        assert_eq!(k, 8);
        let gen_id: [u8; 16] = p[..16].try_into().unwrap();
        let mut req = gen_id.to_vec();
        req.extend_from_slice(&stream);
        let (k, p) = client.req(9, &req);
        assert_eq!(k, 10);
        let cand: [u8; 32] = p[16..48].try_into().unwrap();
        let mut promo = gen_id.to_vec();
        promo.extend_from_slice(&0u64.to_le_bytes());
        let (k, _) = client.req(29, &promo);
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
    let (k, p) = client.req(7, &root);
    assert_eq!(k, 8);
    let gen_id: [u8; 16] = p[..16].try_into().unwrap();
    let mut req = gen_id.to_vec();
    req.extend_from_slice(&stream_single);
    let t_apply = Instant::now();
    let (k, p) = client.req(9, &req);
    assert_eq!(k, 10);
    let apply_ms = t_apply.elapsed().as_millis();
    let cand: [u8; 32] = p[16..48].try_into().unwrap();
    let proof_ms = u64::from_le_bytes(p[p.len() - 16..p.len() - 8].try_into().unwrap()) / 1_000_000;
    let mut_ms = u64::from_le_bytes(p[p.len() - 8..].try_into().unwrap()) / 1_000_000;

    let t_promo = Instant::now();
    let mut promo = gen_id.to_vec();
    promo.extend_from_slice(&0u64.to_le_bytes());
    let (k, pp) = client.req(29, &promo);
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
    let (k, p) = client.req(7, &root);
    assert_eq!(k, 8);
    let gen_id: [u8; 16] = p[..16].try_into().unwrap();
    let mut req = gen_id.to_vec();
    req.extend_from_slice(&stream_100k);
    let t_apply2 = Instant::now();
    let (k, p) = client.req(9, &req);
    assert_eq!(k, 10);
    let apply2_ms = t_apply2.elapsed().as_millis();
    let proof2_ms =
        u64::from_le_bytes(p[p.len() - 16..p.len() - 8].try_into().unwrap()) / 1_000_000;
    let mut2_ms = u64::from_le_bytes(p[p.len() - 8..].try_into().unwrap()) / 1_000_000;

    let t_promo2 = Instant::now();
    let mut promo = gen_id.to_vec();
    promo.extend_from_slice(&0u64.to_le_bytes());
    let (k, pp) = client.req(29, &promo);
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
    let (k, diag) = client.req(17, &[]);
    assert_eq!(k, 18);
    let cached_mib = u64::from_le_bytes(diag[40..48].try_into().unwrap()) / (1024 * 1024);
    let rss_mib = u64::from_le_bytes(diag[72..80].try_into().unwrap()) / 1024;
    let hwm_mib = u64::from_le_bytes(diag[80..88].try_into().unwrap()) / 1024;
    println!("Diagnostics: cached={cached_mib}MiB rss={rss_mib}MiB hwm={hwm_mib}MiB");

    let t_prune = Instant::now();
    let (k, pr) = client.req(33, &tip_epoch_b.to_le_bytes());
    assert_eq!(k, 34);
    let deleted = u64::from_le_bytes(pr[0..8].try_into().unwrap());
    println!(
        "Prune before epoch {tip_epoch_b} (from {tip_epoch_a}): deleted={deleted} nodes in {} ms",
        t_prune.elapsed().as_millis()
    );

    client.shutdown();
    let _ = std::fs::remove_dir_all(&dir);

    assert!(
        total_single_ms < 2000,
        "1M UTxO + 400k ops single-batch took {total_single_ms} ms >= 2000 ms"
    );
}
