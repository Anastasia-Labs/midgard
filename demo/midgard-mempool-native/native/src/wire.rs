//! Binary wire codecs for WAL segment headers, CRC32C-framed WAL records,
//! and coarse-grained batched N-API payloads.

use crate::crc32c::{crc32c, crc32c_append};
use crate::types::{
    AdmitBatchOutcome, EngineError, EvictionResult, ForeignReconcileResult, HeaderHash, OutRef,
    OutputBytes, SelectedTx, TxId, TxInput, WalAppendTx, WalRecord, SUBMIT_SOURCE_NATIVE,
    SUBMIT_SOURCE_PEER,
};

pub const WAL_SEGMENT_MAGIC: &[u8; 8] = b"MGWAL001";
pub const WAL_SEGMENT_VERSION: u32 = 1;
pub const WAL_SEGMENT_HEADER_BYTES: usize = 64;

pub const WAL_FRAME_MAGIC: u32 = 0x5245_4331; // "REC1" in LE
pub const WAL_FRAME_HEADER_BYTES: usize = 16;

pub const RECORD_TYPE_APPEND_TX: u8 = 1;
pub const RECORD_TYPE_WATERMARK: u8 = 2;
pub const RECORD_TYPE_EVICT: u8 = 3;

pub const MAX_RECORD_PAYLOAD_BYTES: usize = 16 * 1024 * 1024;
pub const MAX_BATCH_TXS: usize = 100_000;
pub const MAX_IO_ITEMS_PER_TX: usize = 65_536;

pub const BATCH_FLAG_ALL_OR_NOTHING: u8 = 1 << 0;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SegmentHeader {
    pub version: u32,
    pub segment_id: u64,
    pub base_committed_seq: u64,
    pub base_header_hash: HeaderHash,
    pub flags: u32,
}

pub fn encode_segment_header(header: &SegmentHeader) -> [u8; WAL_SEGMENT_HEADER_BYTES] {
    let mut out = [0u8; WAL_SEGMENT_HEADER_BYTES];
    out[0..8].copy_from_slice(WAL_SEGMENT_MAGIC);
    out[8..12].copy_from_slice(&header.version.to_le_bytes());
    out[12..20].copy_from_slice(&header.segment_id.to_le_bytes());
    out[20..28].copy_from_slice(&header.base_committed_seq.to_le_bytes());
    out[28..56].copy_from_slice(&header.base_header_hash);
    out[56..60].copy_from_slice(&header.flags.to_le_bytes());
    let checksum = crc32c(&out[0..60]);
    out[60..64].copy_from_slice(&checksum.to_le_bytes());
    out
}

pub fn decode_segment_header(bytes: &[u8]) -> Result<SegmentHeader, EngineError> {
    if bytes.len() < WAL_SEGMENT_HEADER_BYTES {
        return Err(EngineError::Corruption(format!(
            "truncated segment header: {} bytes",
            bytes.len()
        )));
    }
    if &bytes[0..8] != WAL_SEGMENT_MAGIC {
        return Err(EngineError::Corruption("invalid segment magic".to_string()));
    }
    let expected_crc = u32::from_le_bytes([bytes[60], bytes[61], bytes[62], bytes[63]]);
    let actual_crc = crc32c(&bytes[0..60]);
    if expected_crc != actual_crc {
        return Err(EngineError::Corruption(format!(
            "segment header CRC32C mismatch: expected {expected_crc:#010x}, got {actual_crc:#010x}"
        )));
    }
    let version = u32::from_le_bytes([bytes[8], bytes[9], bytes[10], bytes[11]]);
    if version != WAL_SEGMENT_VERSION {
        return Err(EngineError::Corruption(format!(
            "unsupported WAL version {version}"
        )));
    }
    let segment_id = u64::from_le_bytes(bytes[12..20].try_into().unwrap());
    let base_committed_seq = u64::from_le_bytes(bytes[20..28].try_into().unwrap());
    let mut base_header_hash = [0u8; 28];
    base_header_hash.copy_from_slice(&bytes[28..56]);
    let flags = u32::from_le_bytes(bytes[56..60].try_into().unwrap());
    Ok(SegmentHeader {
        version,
        segment_id,
        base_committed_seq,
        base_header_hash,
        flags,
    })
}

pub fn encode_append_tx_frame_into(out: &mut Vec<u8>, rec: &WalAppendTx) {
    let start = out.len();
    out.resize(start + WAL_FRAME_HEADER_BYTES, 0);

    out.extend_from_slice(&rec.accept_seq.to_le_bytes());
    out.push(rec.submit_source);
    out.extend_from_slice(&rec.fee.to_le_bytes());
    out.extend_from_slice(&rec.ex_units_mem.to_le_bytes());
    out.extend_from_slice(&rec.ex_units_steps.to_le_bytes());
    out.extend_from_slice(&rec.tx_id);
    out.extend_from_slice(&(rec.tx_cbor.len() as u32).to_le_bytes());
    out.extend_from_slice(&rec.tx_cbor);
    out.extend_from_slice(&(rec.spent_outrefs.len() as u32).to_le_bytes());
    for outref in &rec.spent_outrefs {
        out.extend_from_slice(&(outref.len() as u32).to_le_bytes());
        out.extend_from_slice(outref);
    }
    out.extend_from_slice(&(rec.produced_outputs.len() as u32).to_le_bytes());
    for (outref, output) in &rec.produced_outputs {
        out.extend_from_slice(&(outref.len() as u32).to_le_bytes());
        out.extend_from_slice(outref);
        out.extend_from_slice(&(output.len() as u32).to_le_bytes());
        out.extend_from_slice(output);
    }

    finalize_frame_header(out, start, RECORD_TYPE_APPEND_TX);
}

pub fn encode_append_tx_from_input_into(out: &mut Vec<u8>, accept_seq: u64, tx: &TxInput) {
    let start = out.len();
    out.resize(start + WAL_FRAME_HEADER_BYTES, 0);

    out.extend_from_slice(&accept_seq.to_le_bytes());
    out.push(tx.submit_source);
    out.extend_from_slice(&tx.fee.to_le_bytes());
    out.extend_from_slice(&tx.ex_units_mem.to_le_bytes());
    out.extend_from_slice(&tx.ex_units_steps.to_le_bytes());
    out.extend_from_slice(&tx.tx_id);
    out.extend_from_slice(&(tx.tx_cbor.len() as u32).to_le_bytes());
    out.extend_from_slice(&tx.tx_cbor);
    out.extend_from_slice(&(tx.spent_outrefs.len() as u32).to_le_bytes());
    for outref in &tx.spent_outrefs {
        out.extend_from_slice(&(outref.len() as u32).to_le_bytes());
        out.extend_from_slice(outref);
    }
    out.extend_from_slice(&(tx.produced_outputs.len() as u32).to_le_bytes());
    for (outref, output) in &tx.produced_outputs {
        out.extend_from_slice(&(outref.len() as u32).to_le_bytes());
        out.extend_from_slice(outref);
        out.extend_from_slice(&(output.len() as u32).to_le_bytes());
        out.extend_from_slice(output);
    }

    finalize_frame_header(out, start, RECORD_TYPE_APPEND_TX);
}

pub fn encode_watermark_frame_into(
    out: &mut Vec<u8>,
    committed_through_seq: u64,
    header_hash: &HeaderHash,
) {
    let start = out.len();
    out.resize(start + WAL_FRAME_HEADER_BYTES, 0);
    out.extend_from_slice(&committed_through_seq.to_le_bytes());
    out.extend_from_slice(header_hash);
    finalize_frame_header(out, start, RECORD_TYPE_WATERMARK);
}

pub fn encode_evict_frame_into(out: &mut Vec<u8>, accept_seqs: &[u64]) {
    let start = out.len();
    out.resize(start + WAL_FRAME_HEADER_BYTES, 0);
    out.extend_from_slice(&(accept_seqs.len() as u32).to_le_bytes());
    for &seq in accept_seqs {
        out.extend_from_slice(&seq.to_le_bytes());
    }
    finalize_frame_header(out, start, RECORD_TYPE_EVICT);
}

fn finalize_frame_header(buf: &mut [u8], start: usize, record_type: u8) {
    let payload_len = (buf.len() - start - WAL_FRAME_HEADER_BYTES) as u32;
    buf[start..start + 4].copy_from_slice(&WAL_FRAME_MAGIC.to_le_bytes());
    buf[start + 4] = record_type;
    buf[start + 5] = 0;
    buf[start + 6] = 0;
    buf[start + 7] = 0;
    buf[start + 8..start + 12].copy_from_slice(&payload_len.to_le_bytes());
    let header_crc = crc32c(&buf[start + 4..start + 12]);
    let total_crc = crc32c_append(header_crc, &buf[start + WAL_FRAME_HEADER_BYTES..]);
    buf[start + 12..start + 16].copy_from_slice(&total_crc.to_le_bytes());
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FrameHeaderError {
    Truncated,
    BadMagic,
    PayloadTooLarge(usize),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ParsedFrameHeader {
    pub record_type: u8,
    pub payload_len: usize,
    pub stored_crc: u32,
}

pub fn parse_frame_header(bytes: &[u8]) -> Result<ParsedFrameHeader, FrameHeaderError> {
    if bytes.len() < WAL_FRAME_HEADER_BYTES {
        return Err(FrameHeaderError::Truncated);
    }
    let magic = u32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]);
    if magic != WAL_FRAME_MAGIC {
        return Err(FrameHeaderError::BadMagic);
    }
    let record_type = bytes[4];
    let payload_len = u32::from_le_bytes([bytes[8], bytes[9], bytes[10], bytes[11]]) as usize;
    if payload_len > MAX_RECORD_PAYLOAD_BYTES {
        return Err(FrameHeaderError::PayloadTooLarge(payload_len));
    }
    let stored_crc = u32::from_le_bytes([bytes[12], bytes[13], bytes[14], bytes[15]]);
    Ok(ParsedFrameHeader {
        record_type,
        payload_len,
        stored_crc,
    })
}

pub fn verify_frame_crc(header_bytes: &[u8], payload: &[u8], stored_crc: u32) -> bool {
    let header_crc = crc32c(&header_bytes[4..12]);
    let actual = crc32c_append(header_crc, payload);
    actual == stored_crc
}

pub fn decode_wal_record_payload(
    record_type: u8,
    payload: &[u8],
) -> Result<WalRecord, EngineError> {
    let mut r = Cursor::new(payload);
    let record = match record_type {
        RECORD_TYPE_APPEND_TX => {
            let accept_seq = r.read_u64()?;
            let submit_source = r.read_u8()?;
            if submit_source != SUBMIT_SOURCE_NATIVE && submit_source != SUBMIT_SOURCE_PEER {
                return Err(EngineError::Corruption(format!(
                    "invalid submit_source {submit_source}"
                )));
            }
            let fee = r.read_u64()?;
            let ex_units_mem = r.read_u64()?;
            let ex_units_steps = r.read_u64()?;
            let tx_id = r.read_array::<32>()?;
            let tx_cbor = r.read_len_prefixed_box()?;
            let spent_count = r.read_u32()? as usize;
            if spent_count > MAX_IO_ITEMS_PER_TX {
                return Err(EngineError::Corruption("spent_count exceeds cap".into()));
            }
            let mut spent_outrefs = Vec::with_capacity(spent_count.min(256));
            for _ in 0..spent_count {
                spent_outrefs.push(r.read_len_prefixed_box()?);
            }
            let produced_count = r.read_u32()? as usize;
            if produced_count > MAX_IO_ITEMS_PER_TX {
                return Err(EngineError::Corruption("produced_count exceeds cap".into()));
            }
            let mut produced_outputs = Vec::with_capacity(produced_count.min(256));
            for _ in 0..produced_count {
                let outref = r.read_len_prefixed_box()?;
                let output = r.read_len_prefixed_box()?;
                produced_outputs.push((outref, output));
            }
            WalRecord::AppendTx(WalAppendTx {
                accept_seq,
                submit_source,
                fee,
                ex_units_mem,
                ex_units_steps,
                tx_id,
                tx_cbor,
                spent_outrefs,
                produced_outputs,
            })
        }
        RECORD_TYPE_WATERMARK => {
            let committed_through_seq = r.read_u64()?;
            let header_hash = r.read_array::<28>()?;
            WalRecord::Watermark {
                committed_through_seq,
                header_hash,
            }
        }
        RECORD_TYPE_EVICT => {
            let count = r.read_u32()? as usize;
            if count > MAX_BATCH_TXS {
                return Err(EngineError::Corruption("evict count exceeds cap".into()));
            }
            let mut accept_seqs = Vec::with_capacity(count.min(1024));
            for _ in 0..count {
                accept_seqs.push(r.read_u64()?);
            }
            WalRecord::Evict { accept_seqs }
        }
        other => {
            return Err(EngineError::Corruption(format!(
                "unknown WAL record type {other}"
            )));
        }
    };
    if r.remaining() != 0 {
        return Err(EngineError::Corruption(format!(
            "trailing {} bytes in WAL record payload",
            r.remaining()
        )));
    }
    Ok(record)
}

/// Fast-path peek of `accept_seq` from an `AppendTx` payload without allocating.
#[inline]
pub fn peek_append_tx_seq(payload: &[u8]) -> Option<u64> {
    if payload.len() < 8 {
        return None;
    }
    Some(u64::from_le_bytes(payload[0..8].try_into().ok()?))
}

// ============================================================================
// Coarse-grained batched N-API binary codecs
// ============================================================================

/// Batch input wire format:
/// `[batch_flags: u8][tx_count: u32 LE]` followed by `tx_count` entries:
/// `[submit_source: u8][fee: u64 LE][ex_units_mem: u64 LE][ex_units_steps: u64 LE]`
/// `[tx_id: 32B][tx_cbor_len: u32 LE][tx_cbor]`
/// `[spent_count: u32 LE]([len: u32 LE][outref])*`
/// `[produced_count: u32 LE]([outref_len: u32 LE][outref][output_len: u32 LE][output])*`
pub fn decode_admit_batch(bytes: &[u8]) -> Result<(bool, Vec<TxInput>), EngineError> {
    let mut r = Cursor::new(bytes);
    let flags = r.read_u8()?;
    let all_or_nothing = (flags & BATCH_FLAG_ALL_OR_NOTHING) != 0;
    let tx_count = r.read_u32()? as usize;
    if tx_count > MAX_BATCH_TXS {
        return Err(EngineError::InvalidArgument(format!(
            "batch tx_count {tx_count} exceeds max {MAX_BATCH_TXS}"
        )));
    }
    let mut txs = Vec::with_capacity(tx_count);
    for _ in 0..tx_count {
        let submit_source = r.read_u8()?;
        let fee = r.read_u64()?;
        let ex_units_mem = r.read_u64()?;
        let ex_units_steps = r.read_u64()?;
        let tx_id = r.read_array::<32>()?;
        let tx_cbor = r.read_len_prefixed_box()?;
        let spent_count = r.read_u32()? as usize;
        if spent_count > MAX_IO_ITEMS_PER_TX {
            return Err(EngineError::InvalidArgument(
                "spent_count exceeds cap".into(),
            ));
        }
        let mut spent_outrefs = Vec::with_capacity(spent_count.min(256));
        for _ in 0..spent_count {
            spent_outrefs.push(r.read_len_prefixed_box()?);
        }
        let produced_count = r.read_u32()? as usize;
        if produced_count > MAX_IO_ITEMS_PER_TX {
            return Err(EngineError::InvalidArgument(
                "produced_count exceeds cap".into(),
            ));
        }
        let mut produced_outputs = Vec::with_capacity(produced_count.min(256));
        for _ in 0..produced_count {
            let outref = r.read_len_prefixed_box()?;
            let output = r.read_len_prefixed_box()?;
            produced_outputs.push((outref, output));
        }
        txs.push(TxInput {
            submit_source,
            fee,
            ex_units_mem,
            ex_units_steps,
            tx_id,
            tx_cbor,
            spent_outrefs,
            produced_outputs,
        });
    }
    if r.remaining() != 0 {
        return Err(EngineError::InvalidArgument(format!(
            "admit batch has {} trailing bytes",
            r.remaining()
        )));
    }
    Ok((all_or_nothing, txs))
}

pub fn encode_admit_result(outcome: &AdmitBatchOutcome) -> Vec<u8> {
    let mut out = Vec::with_capacity(28 + outcome.results.len() * 9);
    out.extend_from_slice(&(outcome.results.len() as u32).to_le_bytes());
    out.extend_from_slice(&outcome.accepted_count.to_le_bytes());
    out.extend_from_slice(&outcome.rejected_count.to_le_bytes());
    out.extend_from_slice(&outcome.first_accept_seq.to_le_bytes());
    out.extend_from_slice(&outcome.last_accept_seq.to_le_bytes());
    for item in &outcome.results {
        out.push(item.status as u8);
        out.extend_from_slice(&item.accept_seq.to_le_bytes());
    }
    out
}

pub type ForeignReconcilePayload = (Vec<TxId>, Vec<OutRef>, Vec<(OutRef, OutputBytes)>);

pub fn decode_foreign_reconcile(bytes: &[u8]) -> Result<ForeignReconcilePayload, EngineError> {
    let mut r = Cursor::new(bytes);
    let included_count = r.read_u32()? as usize;
    if included_count > MAX_BATCH_TXS {
        return Err(EngineError::InvalidArgument(
            "included_count exceeds cap".into(),
        ));
    }
    let mut included_tx_ids = Vec::with_capacity(included_count.min(1024));
    for _ in 0..included_count {
        included_tx_ids.push(r.read_array::<32>()?);
    }

    let conflict_count = r.read_u32()? as usize;
    if conflict_count > MAX_BATCH_TXS * 4 {
        return Err(EngineError::InvalidArgument(
            "conflict_spent_count exceeds cap".into(),
        ));
    }
    let mut conflict_spent = Vec::with_capacity(conflict_count.min(1024));
    for _ in 0..conflict_count {
        conflict_spent.push(r.read_len_prefixed_box()?);
    }

    let produced_count = r.read_u32()? as usize;
    if produced_count > MAX_BATCH_TXS * 4 {
        return Err(EngineError::InvalidArgument(
            "produced_base_count exceeds cap".into(),
        ));
    }
    let mut produced_base = Vec::with_capacity(produced_count.min(1024));
    for _ in 0..produced_count {
        let outref = r.read_len_prefixed_box()?;
        let output = r.read_len_prefixed_box()?;
        produced_base.push((outref, output));
    }
    if r.remaining() != 0 {
        return Err(EngineError::InvalidArgument(format!(
            "foreign reconcile payload has {} trailing bytes",
            r.remaining()
        )));
    }
    Ok((included_tx_ids, conflict_spent, produced_base))
}

pub fn encode_foreign_reconcile_result(res: &ForeignReconcileResult) -> Vec<u8> {
    let cap = 16 + (res.included_removed.len() + res.conflicted_evicted.len()) * 32;
    let mut out = Vec::with_capacity(cap);
    out.extend_from_slice(&(res.included_removed.len() as u32).to_le_bytes());
    for tx_id in &res.included_removed {
        out.extend_from_slice(tx_id);
    }
    out.extend_from_slice(&(res.conflicted_evicted.len() as u32).to_le_bytes());
    for tx_id in &res.conflicted_evicted {
        out.extend_from_slice(tx_id);
    }
    out.extend_from_slice(&res.surviving_count.to_le_bytes());
    out
}

pub fn encode_selected_batch(items: &[SelectedTx]) -> Vec<u8> {
    let mut out = Vec::with_capacity(4 + items.len() * 128);
    out.extend_from_slice(&(items.len() as u32).to_le_bytes());
    for tx in items {
        out.extend_from_slice(&tx.accept_seq.to_le_bytes());
        out.extend_from_slice(&tx.tx_id);
        out.push(tx.submit_source);
        out.extend_from_slice(&tx.fee.to_le_bytes());
        out.extend_from_slice(&tx.ex_units_mem.to_le_bytes());
        out.extend_from_slice(&tx.ex_units_steps.to_le_bytes());
        out.extend_from_slice(&tx.weight.to_le_bytes());
        out.extend_from_slice(&tx.tx_bytes.to_le_bytes());
        match &tx.tx_cbor {
            Some(cbor) => {
                out.extend_from_slice(&(cbor.len() as u32).to_le_bytes());
                out.extend_from_slice(cbor);
            }
            None => out.extend_from_slice(&0u32.to_le_bytes()),
        }
        out.extend_from_slice(&(tx.parent_seqs.len() as u32).to_le_bytes());
        for &p in &tx.parent_seqs {
            out.extend_from_slice(&p.to_le_bytes());
        }
    }
    out
}

pub fn encode_eviction_result(res: &EvictionResult) -> Vec<u8> {
    let mut out = Vec::with_capacity(20 + res.evicted.len() * 40);
    out.extend_from_slice(&(res.evicted.len() as u32).to_le_bytes());
    out.extend_from_slice(&res.freed_bytes.to_le_bytes());
    out.extend_from_slice(&res.remaining_count.to_le_bytes());
    for (seq, tx_id) in &res.evicted {
        out.extend_from_slice(&seq.to_le_bytes());
        out.extend_from_slice(tx_id);
    }
    out
}

pub fn decode_utxo_list(bytes: &[u8]) -> Result<Vec<(OutRef, OutputBytes)>, EngineError> {
    let mut r = Cursor::new(bytes);
    let count = r.read_u32()? as usize;
    let mut out = Vec::with_capacity(count.min(4096));
    for _ in 0..count {
        let outref = r.read_len_prefixed_box()?;
        let output = r.read_len_prefixed_box()?;
        out.push((outref, output));
    }
    if r.remaining() != 0 {
        return Err(EngineError::InvalidArgument(format!(
            "utxo list has {} trailing bytes",
            r.remaining()
        )));
    }
    Ok(out)
}

pub fn decode_outref_list(bytes: &[u8]) -> Result<Vec<OutRef>, EngineError> {
    let mut r = Cursor::new(bytes);
    let count = r.read_u32()? as usize;
    let mut out = Vec::with_capacity(count.min(4096));
    for _ in 0..count {
        out.push(r.read_len_prefixed_box()?);
    }
    if r.remaining() != 0 {
        return Err(EngineError::InvalidArgument(format!(
            "outref list has {} trailing bytes",
            r.remaining()
        )));
    }
    Ok(out)
}

struct Cursor<'a> {
    bytes: &'a [u8],
    pos: usize,
}

impl<'a> Cursor<'a> {
    fn new(bytes: &'a [u8]) -> Self {
        Self { bytes, pos: 0 }
    }

    fn remaining(&self) -> usize {
        self.bytes.len().saturating_sub(self.pos)
    }

    fn read_slice(&mut self, len: usize) -> Result<&'a [u8], EngineError> {
        let end = self
            .pos
            .checked_add(len)
            .ok_or_else(|| EngineError::InvalidArgument("wire cursor overflow".into()))?;
        if end > self.bytes.len() {
            return Err(EngineError::InvalidArgument(format!(
                "unexpected EOF: need {len} bytes at offset {}, total {}",
                self.pos,
                self.bytes.len()
            )));
        }
        let slice = &self.bytes[self.pos..end];
        self.pos = end;
        Ok(slice)
    }

    fn read_u8(&mut self) -> Result<u8, EngineError> {
        Ok(self.read_slice(1)?[0])
    }

    fn read_u32(&mut self) -> Result<u32, EngineError> {
        let b = self.read_slice(4)?;
        Ok(u32::from_le_bytes([b[0], b[1], b[2], b[3]]))
    }

    fn read_u64(&mut self) -> Result<u64, EngineError> {
        let b = self.read_slice(8)?;
        Ok(u64::from_le_bytes(b.try_into().unwrap()))
    }

    fn read_array<const N: usize>(&mut self) -> Result<[u8; N], EngineError> {
        let b = self.read_slice(N)?;
        Ok(b.try_into().unwrap())
    }

    fn read_len_prefixed_box(&mut self) -> Result<Box<[u8]>, EngineError> {
        let len = self.read_u32()? as usize;
        if len > MAX_RECORD_PAYLOAD_BYTES {
            return Err(EngineError::InvalidArgument(format!(
                "length-prefixed field {len} exceeds cap"
            )));
        }
        Ok(self.read_slice(len)?.into())
    }
}
