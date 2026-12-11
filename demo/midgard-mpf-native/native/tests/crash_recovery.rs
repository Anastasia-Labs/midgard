use std::{
    io::{Read, Write},
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    time::Duration,
};

use blake2::{
    digest::{Update, VariableOutput},
    Blake2bVar,
};
use midgard_mpf_event_flat_wasm::{
    inspect_db_root, storage::KvStore, ABSOLUTE_MAX_EVENTS, ABSOLUTE_MAX_OPS, EMPTY_ROOT,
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
) -> std::io::Result<()> {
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
    writer.write_all(&buf)?;
    writer.flush()
}

fn read_frame(reader: &mut impl Read) -> std::io::Result<(u16, u64, [u8; 16], Vec<u8>)> {
    let mut len_buf = [0u8; 4];
    reader.read_exact(&mut len_buf)?;
    let frame_bytes = u32::from_le_bytes(len_buf) as usize;
    let mut body = vec![0u8; frame_bytes];
    reader.read_exact(&mut body)?;
    let kind = u16::from_le_bytes(body[6..8].try_into().unwrap());
    let req_id = u64::from_le_bytes(body[8..16].try_into().unwrap());
    let epoch: [u8; 16] = body[16..32].try_into().unwrap();
    let plen = u32::from_le_bytes(body[32..36].try_into().unwrap()) as usize;
    let payload = body[36..36 + plen].to_vec();
    Ok((kind, req_id, epoch, payload))
}

fn encode_insert_stream(base_root: [u8; 32], start: u64, count: u64) -> Vec<u8> {
    let mut body = Vec::new();
    body.extend_from_slice(&(count as u32).to_le_bytes());
    for i in start..start + count {
        let mut key = vec![0u8; 32];
        key[24..].copy_from_slice(&i.to_be_bytes());
        let mut val = vec![0xab; 64];
        val[0..8].copy_from_slice(&i.to_le_bytes());
        body.push(1);
        body.extend_from_slice(&(key.len() as u16).to_le_bytes());
        body.extend_from_slice(&(val.len() as u32).to_le_bytes());
        body.extend_from_slice(&key);
        body.extend_from_slice(&val);
    }
    let mut out = Vec::new();
    out.extend_from_slice(b"MEGO");
    out.extend_from_slice(&1u16.to_le_bytes());
    out.extend_from_slice(&0u16.to_le_bytes());
    for v in [
        1u32,
        count as u32,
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

struct OwnerClient {
    child: Child,
    epoch: [u8; 16],
    req_id: u64,
}

impl OwnerClient {
    fn spawn(db_path: &Path, cache_budget: u64) -> Self {
        let bin = env!("CARGO_BIN_EXE_architecture-g-owner");
        let mut child = Command::new(bin)
            .args(["--rpc", "--db", db_path.to_str().unwrap()])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("spawn architecture-g-owner");
        let mut hello = vec![0x42u8; 32];
        hello.extend_from_slice(&cache_budget.to_le_bytes());
        write_frame(child.stdin.as_mut().unwrap(), 1, 1, [0; 16], &hello).unwrap();
        let (kind, _, epoch, ack) = read_frame(child.stdout.as_mut().unwrap()).unwrap();
        assert_eq!(kind, 2, "expected HelloAck");
        assert_eq!(ack.len(), 86);
        Self {
            child,
            epoch,
            req_id: 1,
        }
    }

    fn request(&mut self, kind: u16, payload: &[u8]) -> (u16, Vec<u8>) {
        self.req_id += 1;
        write_frame(
            self.child.stdin.as_mut().unwrap(),
            kind,
            self.req_id,
            self.epoch,
            payload,
        )
        .unwrap();
        let (reply_kind, _, _, reply_payload) =
            read_frame(self.child.stdout.as_mut().unwrap()).unwrap();
        (reply_kind, reply_payload)
    }

    fn send_only(&mut self, kind: u16, payload: &[u8]) {
        self.req_id += 1;
        let _ = write_frame(
            self.child.stdin.as_mut().unwrap(),
            kind,
            self.req_id,
            self.epoch,
            payload,
        );
    }

    fn kill_sigkill(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }

    fn shutdown(mut self) {
        let (k, _) = self.request(21, &[]);
        assert_eq!(k, 22);
        let status = self.child.wait().unwrap();
        assert!(status.success());
    }
}

fn fresh_temp_dir(label: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!(
        "midgard-crash-{label}-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

#[test]
fn sigkill_mid_promote_recovers_cleanly_to_last_durable_or_committed_root() {
    let dir = fresh_temp_dir("sigkill");
    let mut expected_root = EMPTY_ROOT;
    let mut next_key = 0u64;

    // Step 1: Seed 3 clean blocks via RPC and confirm ZERO NeedNodes!
    {
        let mut client = OwnerClient::spawn(&dir, 64 * 1024 * 1024);
        let (k, p) = client.request(3, &EMPTY_ROOT);
        assert_eq!(k, 6);
        assert_eq!(p, EMPTY_ROOT.to_vec());

        for _ in 0..3 {
            let (k, p) = client.request(7, &expected_root);
            assert_eq!(k, 8);
            let gen_id: [u8; 16] = p[..16].try_into().unwrap();

            let mut apply_payload = gen_id.to_vec();
            apply_payload.extend_from_slice(&encode_insert_stream(expected_root, next_key, 2_000));
            let (k, p) = client.request(9, &apply_payload);
            assert_eq!(
                k, 10,
                "KV-backed ApplyEvents must answer Applied directly (zero NeedNodes)"
            );
            let candidate: [u8; 32] = p[16..48].try_into().unwrap();

            let mut promo_payload = gen_id.to_vec();
            promo_payload.extend_from_slice(&0u64.to_le_bytes());
            let (k, p) = client.request(29, &promo_payload);
            assert_eq!(k, 30, "expected EpochPromoted");
            assert_eq!(&p[..32], &candidate);

            expected_root = candidate;
            next_key += 2_000;
        }
        client.shutdown();
    }

    assert_eq!(inspect_db_root(&dir).unwrap(), Some(expected_root));

    // Step 2: Repeatedly fork + apply 15,000 ops and send SIGKILL at varying
    // millisecond offsets while PromoteEpoch is flushing to disk!
    for round in 0..8u64 {
        let mut client = OwnerClient::spawn(&dir, 64 * 1024 * 1024);
        let (k, diag) = client.request(17, &[]);
        assert_eq!(k, 18);
        let current_root: [u8; 32] = diag[..32].try_into().unwrap();
        assert_eq!(current_root, expected_root);

        let (k, p) = client.request(7, &current_root);
        assert_eq!(k, 8);
        let gen_id: [u8; 16] = p[..16].try_into().unwrap();

        let mut apply_payload = gen_id.to_vec();
        apply_payload.extend_from_slice(&encode_insert_stream(current_root, next_key, 15_000));
        let (k, p) = client.request(9, &apply_payload);
        assert_eq!(k, 10);
        let candidate: [u8; 32] = p[16..48].try_into().unwrap();

        let mut promo_payload = gen_id.to_vec();
        promo_payload.extend_from_slice(&0u64.to_le_bytes());
        client.send_only(29, &promo_payload);

        // Sleep 0..14 ms so SIGKILL lands before, during, or right after WAL fsync!
        std::thread::sleep(Duration::from_millis(round * 2));
        client.kill_sigkill();

        // Recover: verify durable root is strictly either `current_root` or `candidate`,
        // and EVERY node in its closure is intact and hash-verified!
        let kv = KvStore::open(&dir, 32 * 1024 * 1024).unwrap();
        let recovered = kv.durable_root().unwrap();
        assert!(
            recovered == current_root || recovered == candidate,
            "round {round}: recovered unexpected root"
        );
        // Verify closure by walking all nodes under recovered root!
        let mut stack = vec![recovered];
        let mut seen = std::collections::HashSet::new();
        while let Some(h) = stack.pop() {
            if !seen.insert(h) {
                continue;
            }
            let node = kv
                .get_node(&h)
                .unwrap()
                .expect("closure node missing after SIGKILL");
            if let midgard_mpf_event_flat_wasm::Node::Branch { children, .. } = node {
                for c in children.iter().flatten() {
                    stack.push(*c);
                }
            }
        }
        assert!(
            seen.len() > 6_000,
            "closure must hold all live leaves/branches"
        );
        drop(kv);

        if recovered == candidate {
            expected_root = candidate;
            next_key += 15_000;
        }
    }

    // Step 3: Verify normal operation + witness generation + epoch prune works cleanly after SIGKILLs!
    {
        let mut client = OwnerClient::spawn(&dir, 64 * 1024 * 1024);
        let (k, diag) = client.request(17, &[]);
        assert_eq!(k, 18);
        assert_eq!(&diag[..32], &expected_root);

        // Generate a membership proof for key 0 directly from the recovered KV store!
        let mut w_req = Vec::new();
        w_req.extend_from_slice(&expected_root);
        w_req.push(1); // Membership
        let key0 = [0u8; 32];
        w_req.extend_from_slice(&(key0.len() as u32).to_le_bytes());
        w_req.extend_from_slice(&key0);
        let (k, wp) = client.request(39, &w_req);
        assert_eq!(k, 40, "expected WitnessProof");
        assert_eq!(wp[0], 1, "key 0 must be found");

        // Promote one final block cleanly.
        let (k, p) = client.request(7, &expected_root);
        assert_eq!(k, 8);
        let gen_id: [u8; 16] = p[..16].try_into().unwrap();
        let mut apply_payload = gen_id.to_vec();
        apply_payload.extend_from_slice(&encode_insert_stream(expected_root, next_key, 500));
        let (k, _) = client.request(9, &apply_payload);
        assert_eq!(k, 10);
        let mut promo_payload = gen_id.to_vec();
        promo_payload.extend_from_slice(&0u64.to_le_bytes());
        let (k, p) = client.request(29, &promo_payload);
        assert_eq!(k, 30);
        let tip_epoch = u64::from_le_bytes(p[32..40].try_into().unwrap());

        // Prune before tip_epoch cleanly.
        let (k, _) = client.request(33, &tip_epoch.to_le_bytes());
        assert_eq!(k, 34, "expected EpochPruned");

        client.shutdown();
    }

    let _ = std::fs::remove_dir_all(&dir);
}
