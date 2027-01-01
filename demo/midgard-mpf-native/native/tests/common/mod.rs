#![allow(dead_code)]

use std::{
    io::{Read, Write},
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
};

use blake2::{
    digest::{Update, VariableOutput},
    Blake2bVar,
};
use midgard_mpf_event_flat_wasm::{ABSOLUTE_MAX_EVENTS, ABSOLUTE_MAX_OPS};

const RPC_MAGIC: [u8; 4] = *b"MGRP";
const RPC_SCHEMA: u16 = 2;
const RPC_DIGEST_DOMAIN: &[u8] = b"MIDGARD-MPF-OWNER-RPC-V2";

pub fn digest(parts: &[&[u8]]) -> [u8; 32] {
    let mut hasher = Blake2bVar::new(32).unwrap();
    for p in parts {
        hasher.update(p);
    }
    let mut out = [0u8; 32];
    hasher.finalize_variable(&mut out).unwrap();
    out
}

pub fn write_frame(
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

pub fn read_frame(reader: &mut impl Read) -> std::io::Result<(u16, u64, [u8; 16], Vec<u8>)> {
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

pub fn encode_stream(
    base_root: [u8; 32],
    events: &[Vec<(u8, [u8; 32], Option<[u8; 64]>)>],
) -> Vec<u8> {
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

pub fn fresh_temp_dir(label: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!(
        "midgard-{label}-{}-{}",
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

pub struct OwnerClient {
    child: Child,
    epoch: [u8; 16],
    req_id: u64,
}

impl OwnerClient {
    pub fn spawn(db_path: &Path, cache_budget: u64) -> Self {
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

    pub fn request(&mut self, kind: u16, payload: &[u8]) -> (u16, Vec<u8>) {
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

    pub fn send_only(&mut self, kind: u16, payload: &[u8]) {
        self.req_id += 1;
        let _ = write_frame(
            self.child.stdin.as_mut().unwrap(),
            kind,
            self.req_id,
            self.epoch,
            payload,
        );
    }

    pub fn kill_sigkill(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }

    pub fn shutdown(mut self) {
        let (k, _) = self.request(21, &[]);
        assert_eq!(k, 22);
        let status = self.child.wait().unwrap();
        assert!(status.success());
    }
}
