//! Segmented append-only binary WAL with CRC32C framing, crash-safe torn-tail
//! truncation, dedicated group-commit `fdatasync` writer thread, O(1) segment
//! unlinking compaction, and cursor-based replication range reader.

use std::collections::VecDeque;
use std::fs::{self, File, OpenOptions};
use std::io::{BufReader, Read, Seek, SeekFrom, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Condvar, Mutex, RwLock};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use crate::types::{
    EngineError, HeaderHash, PruneWalResult, SyncMode, WalConfig, WalRangeReadResult, WalRecord,
};
use crate::wire::{
    decode_segment_header, decode_wal_record_payload, encode_segment_header, parse_frame_header,
    peek_append_tx_seq, verify_frame_crc, SegmentHeader, RECORD_TYPE_APPEND_TX,
    WAL_FRAME_HEADER_BYTES, WAL_SEGMENT_HEADER_BYTES, WAL_SEGMENT_VERSION,
};

const SPARSE_INDEX_STRIDE: u64 = 256;

pub type CompletionCallback = Box<dyn FnOnce(Result<(), String>) + Send + 'static>;

#[derive(Debug, Clone, Copy)]
pub enum FrameKind {
    AppendTx {
        accept_seq: u64,
    },
    Watermark {
        committed_through_seq: u64,
        header_hash: HeaderHash,
    },
    Evict {
        max_evicted_seq: u64,
    },
}

#[derive(Debug, Clone, Copy)]
pub struct FrameMeta {
    pub offset_in_buf: usize,
    pub frame_len: usize,
    pub kind: FrameKind,
}

pub struct WriteRequest {
    pub frames: Vec<u8>,
    pub metas: Vec<FrameMeta>,
    pub urgent: bool,
    pub on_complete: Option<CompletionCallback>,
}

#[derive(Debug, Clone)]
pub struct SegmentMeta {
    pub segment_id: u64,
    pub path: PathBuf,
    pub min_accept_seq: Option<u64>,
    pub max_accept_seq: u64,
    pub max_evicted_seq: u64,
    pub base_committed_seq: u64,
    pub durable_file_size: u64,
    pub record_count: u64,
    pub append_tx_count: u64,
    pub sparse_index: Vec<(u64, u64)>, // (accept_seq, byte_offset)
}

#[derive(Debug, Clone)]
pub struct WalMetricsSnapshot {
    pub segment_count: u32,
    pub active_segment_id: u64,
    pub active_segment_bytes: u64,
    pub total_wal_bytes: u64,
    pub durable_head_seq: u64,
    pub committed_through_seq: u64,
    pub committed_header_hash: HeaderHash,
    pub total_fsyncs: u64,
    pub total_group_committed_records: u64,
    pub total_group_committed_bytes: u64,
    pub last_fsync_latency_us: u64,
    pub max_fsync_latency_us: u64,
}

pub struct WalRecoveryOutput {
    pub wal: WalHandle,
    pub records: Vec<WalRecord>,
    pub committed_through_seq: u64,
    pub committed_header_hash: HeaderHash,
    pub max_seen_accept_seq: u64,
    pub truncated_tail_bytes: u64,
    pub segment_count: u32,
}

struct WalSharedState {
    segments: Vec<SegmentMeta>,
    durable_head_seq: u64,
    committed_through_seq: u64,
    committed_header_hash: HeaderHash,
    total_fsyncs: u64,
    total_group_committed_records: u64,
    total_group_committed_bytes: u64,
    last_fsync_latency_us: u64,
    max_fsync_latency_us: u64,
    poisoned_error: Option<String>,
}

struct WriteQueue {
    requests: VecDeque<WriteRequest>,
    queued_records: usize,
    queued_bytes: usize,
    urgent_pending: bool,
    first_enqueued_at: Option<Instant>,
    shutdown: bool,
}

pub struct WalHandle {
    dir: PathBuf,
    queue: Arc<(Mutex<WriteQueue>, Condvar)>,
    shared: Arc<Mutex<WalSharedState>>,
    prune_lock: Arc<RwLock<()>>,
    durable_head_seq: Arc<AtomicU64>,
    closed: AtomicBool,
    writer_thread: Mutex<Option<JoinHandle<()>>>,
}

pub fn segment_filename(segment_id: u64) -> String {
    format!("wal-{segment_id:012}.log")
}

fn parse_segment_id(name: &str) -> Option<u64> {
    let stem = name.strip_prefix("wal-")?.strip_suffix(".log")?;
    if stem.len() != 12 || !stem.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    let id = stem.parse::<u64>().ok()?;
    if id == 0 {
        return None;
    }
    Some(id)
}

fn sync_file(file: &File, mode: SyncMode) -> std::io::Result<()> {
    match mode {
        SyncMode::Fdatasync => file.sync_data(),
        SyncMode::Fsync => file.sync_all(),
        SyncMode::NoSync => Ok(()),
    }
}

fn sync_dir(dir: &Path, mode: SyncMode) -> std::io::Result<()> {
    if mode == SyncMode::NoSync {
        return Ok(());
    }
    let handle = File::open(dir)?;
    match handle.sync_all() {
        Ok(()) => Ok(()),
        Err(err) if err.raw_os_error() == Some(22) => Ok(()), // EINVAL on non-syncable FS
        Err(err) => Err(err),
    }
}

fn preallocate_segment_extents(file: &File, bytes: u64) {
    #[cfg(target_os = "linux")]
    {
        use std::os::fd::AsRawFd;
        // FALLOC_FL_KEEP_SIZE = 1 on Linux: reserves contiguous disk extents
        // without changing file length so torn-tail EOF checks stay exact and
        // ext4 avoids mid-burst extent-tree split stalls during fdatasync.
        const FALLOC_FL_KEEP_SIZE: i32 = 1;
        let len = bytes.min(64 * 1024 * 1024) as i64;
        if len > 0 {
            extern "C" {
                fn fallocate(fd: i32, mode: i32, offset: i64, len: i64) -> i32;
            }
            unsafe {
                let _ = fallocate(file.as_raw_fd(), FALLOC_FL_KEEP_SIZE, 0, len);
            }
        }
    }
    #[cfg(not(target_os = "linux"))]
    {
        let _ = (file, bytes);
    }
}

fn create_segment_file(
    dir: &Path,
    segment_id: u64,
    base_committed_seq: u64,
    base_header_hash: HeaderHash,
    segment_max_bytes: u64,
    sync_mode: SyncMode,
) -> std::io::Result<(File, SegmentMeta)> {
    let path = dir.join(segment_filename(segment_id));
    let mut file = OpenOptions::new()
        .create(true)
        .truncate(true)
        .read(true)
        .write(true)
        .open(&path)?;
    preallocate_segment_extents(&file, segment_max_bytes);
    let header = encode_segment_header(&SegmentHeader {
        version: WAL_SEGMENT_VERSION,
        segment_id,
        base_committed_seq,
        base_header_hash,
        flags: 0,
    });
    file.write_all(&header)?;
    sync_file(&file, sync_mode)?;
    sync_dir(dir, sync_mode)?;
    let meta = SegmentMeta {
        segment_id,
        path,
        min_accept_seq: None,
        max_accept_seq: 0,
        max_evicted_seq: 0,
        base_committed_seq,
        durable_file_size: WAL_SEGMENT_HEADER_BYTES as u64,
        record_count: 0,
        append_tx_count: 0,
        sparse_index: Vec::new(),
    };
    Ok((file, meta))
}

impl WalHandle {
    pub fn open(config: WalConfig) -> Result<WalRecoveryOutput, EngineError> {
        if config.segment_max_bytes < (WAL_SEGMENT_HEADER_BYTES as u64) + 256 {
            return Err(EngineError::InvalidArgument(
                "segment_max_bytes must be at least 320 bytes".into(),
            ));
        }

        fs::create_dir_all(&config.dir)?;

        let mut discovered: Vec<(u64, PathBuf)> = Vec::new();
        for entry in fs::read_dir(&config.dir)? {
            let entry = entry?;
            let file_name = entry.file_name();
            if let Some(name) = file_name.to_str() {
                if let Some(seg_id) = parse_segment_id(name) {
                    discovered.push((seg_id, entry.path()));
                }
            }
        }
        discovered.sort_by_key(|(id, _)| *id);

        let mut segments: Vec<SegmentMeta> = Vec::new();
        let mut records: Vec<WalRecord> = Vec::new();
        let mut committed_through_seq: u64 = 0;
        let mut committed_header_hash: HeaderHash = [0u8; 28];
        let mut max_seen_accept_seq: u64 = 0;
        let mut truncated_tail_bytes: u64 = 0;

        if discovered.is_empty() {
            let (active_file, meta) = create_segment_file(
                &config.dir,
                1,
                0,
                [0u8; 28],
                config.segment_max_bytes,
                config.sync_mode,
            )?;
            segments.push(meta);
            let wal = Self::spawn_writer(config, active_file, segments, 0, 0, [0u8; 28])?;
            return Ok(WalRecoveryOutput {
                wal,
                records,
                committed_through_seq: 0,
                committed_header_hash: [0u8; 28],
                max_seen_accept_seq: 0,
                truncated_tail_bytes: 0,
                segment_count: 1,
            });
        }

        let total_discovered = discovered.len();
        for (idx, (seg_id, path)) in discovered.into_iter().enumerate() {
            let is_last = idx + 1 == total_discovered;
            let file_len = fs::metadata(&path)?.len();
            let mut file = OpenOptions::new().read(true).write(true).open(&path)?;

            if file_len < WAL_SEGMENT_HEADER_BYTES as u64 {
                if is_last && !segments.is_empty() {
                    truncated_tail_bytes += file_len;
                    drop(file);
                    fs::remove_file(&path)?;
                    sync_dir(&config.dir, config.sync_mode)?;
                    break;
                } else if is_last && segments.is_empty() {
                    truncated_tail_bytes += file_len;
                    drop(file);
                    let (_f, meta) = create_segment_file(
                        &config.dir,
                        seg_id,
                        0,
                        [0u8; 28],
                        config.segment_max_bytes,
                        config.sync_mode,
                    )?;
                    segments.push(meta);
                    break;
                } else {
                    return Err(EngineError::Corruption(format!(
                        "closed segment {} has truncated header ({file_len} bytes)",
                        path.display()
                    )));
                }
            }

            let mut header_buf = [0u8; WAL_SEGMENT_HEADER_BYTES];
            file.read_exact(&mut header_buf)?;
            let header = match decode_segment_header(&header_buf) {
                Ok(h) => h,
                Err(err) => {
                    if is_last && !segments.is_empty() {
                        truncated_tail_bytes += file_len;
                        drop(file);
                        fs::remove_file(&path)?;
                        sync_dir(&config.dir, config.sync_mode)?;
                        break;
                    }
                    return Err(err);
                }
            };
            if header.segment_id != seg_id {
                return Err(EngineError::Corruption(format!(
                    "segment {} header id {} disagrees with filename id {seg_id}",
                    path.display(),
                    header.segment_id
                )));
            }
            if header.base_committed_seq > committed_through_seq {
                committed_through_seq = header.base_committed_seq;
                committed_header_hash = header.base_header_hash;
            }

            let mut meta = SegmentMeta {
                segment_id: seg_id,
                path: path.clone(),
                min_accept_seq: None,
                max_accept_seq: 0,
                max_evicted_seq: 0,
                base_committed_seq: header.base_committed_seq,
                durable_file_size: WAL_SEGMENT_HEADER_BYTES as u64,
                record_count: 0,
                append_tx_count: 0,
                sparse_index: Vec::new(),
            };

            let mut reader = BufReader::with_capacity(256 * 1024, &file);
            let mut offset = WAL_SEGMENT_HEADER_BYTES as u64;
            let mut frame_hdr = [0u8; WAL_FRAME_HEADER_BYTES];
            let mut payload_buf: Vec<u8> = Vec::new();
            let mut torn_tail = false;

            while offset < file_len {
                let remaining = (file_len - offset) as usize;
                if remaining < WAL_FRAME_HEADER_BYTES {
                    if is_last {
                        torn_tail = true;
                        break;
                    }
                    return Err(EngineError::Corruption(format!(
                        "closed segment {} truncated frame header at offset {offset}",
                        path.display()
                    )));
                }
                reader.read_exact(&mut frame_hdr)?;
                let parsed = match parse_frame_header(&frame_hdr) {
                    Ok(p) => p,
                    Err(err) => {
                        if is_last {
                            torn_tail = true;
                            break;
                        }
                        return Err(EngineError::Corruption(format!(
                            "closed segment {} invalid frame header at offset {offset}: {err:?}",
                            path.display()
                        )));
                    }
                };
                let frame_total = (WAL_FRAME_HEADER_BYTES + parsed.payload_len) as u64;
                if offset + frame_total > file_len {
                    if is_last {
                        torn_tail = true;
                        break;
                    }
                    return Err(EngineError::Corruption(format!(
                        "closed segment {} truncated payload at offset {offset}",
                        path.display()
                    )));
                }

                payload_buf.resize(parsed.payload_len, 0);
                reader.read_exact(&mut payload_buf)?;

                if !verify_frame_crc(&frame_hdr, &payload_buf, parsed.stored_crc) {
                    if is_last {
                        torn_tail = true;
                        break;
                    }
                    return Err(EngineError::Corruption(format!(
                        "closed segment {} CRC32C mismatch at offset {offset}",
                        path.display()
                    )));
                }

                let decoded = match decode_wal_record_payload(parsed.record_type, &payload_buf) {
                    Ok(rec) => rec,
                    Err(err) => {
                        if is_last {
                            torn_tail = true;
                            break;
                        }
                        return Err(err);
                    }
                };

                match &decoded {
                    WalRecord::AppendTx(tx) => {
                        if meta.min_accept_seq.is_none() {
                            meta.min_accept_seq = Some(tx.accept_seq);
                        }
                        if tx.accept_seq > meta.max_accept_seq {
                            meta.max_accept_seq = tx.accept_seq;
                        }
                        if tx.accept_seq > max_seen_accept_seq {
                            max_seen_accept_seq = tx.accept_seq;
                        }
                        if meta.append_tx_count % SPARSE_INDEX_STRIDE == 0 {
                            meta.sparse_index.push((tx.accept_seq, offset));
                        }
                        meta.append_tx_count += 1;
                    }
                    WalRecord::Watermark {
                        committed_through_seq: wm_seq,
                        header_hash,
                    } => {
                        if *wm_seq >= committed_through_seq {
                            committed_through_seq = *wm_seq;
                            committed_header_hash = *header_hash;
                        }
                    }
                    WalRecord::Evict { accept_seqs } => {
                        if let Some(&max_s) = accept_seqs.iter().max() {
                            if max_s > meta.max_evicted_seq {
                                meta.max_evicted_seq = max_s;
                            }
                        }
                    }
                }

                meta.record_count += 1;
                offset += frame_total;
                meta.durable_file_size = offset;
                records.push(decoded);
            }

            drop(reader);
            if torn_tail && offset < file_len {
                truncated_tail_bytes += file_len - offset;
                file.set_len(offset)?;
                sync_file(&file, config.sync_mode)?;
            }

            segments.push(meta);
        }

        let active_meta = segments.last().expect("at least one segment exists");
        let mut active_file = OpenOptions::new()
            .read(true)
            .write(true)
            .open(&active_meta.path)?;
        active_file.seek(SeekFrom::Start(active_meta.durable_file_size))?;

        let durable_head = max_seen_accept_seq.max(committed_through_seq);
        let segment_count = segments.len() as u32;
        let wal = Self::spawn_writer(
            config,
            active_file,
            segments,
            durable_head,
            committed_through_seq,
            committed_header_hash,
        )?;

        Ok(WalRecoveryOutput {
            wal,
            records,
            committed_through_seq,
            committed_header_hash,
            max_seen_accept_seq,
            truncated_tail_bytes,
            segment_count,
        })
    }

    fn spawn_writer(
        config: WalConfig,
        active_file: File,
        segments: Vec<SegmentMeta>,
        durable_head: u64,
        committed_through_seq: u64,
        committed_header_hash: HeaderHash,
    ) -> Result<Self, EngineError> {
        let dir = config.dir.clone();
        let queue = Arc::new((
            Mutex::new(WriteQueue {
                requests: VecDeque::new(),
                queued_records: 0,
                queued_bytes: 0,
                urgent_pending: false,
                first_enqueued_at: None,
                shutdown: false,
            }),
            Condvar::new(),
        ));
        let shared = Arc::new(Mutex::new(WalSharedState {
            segments,
            durable_head_seq: durable_head,
            committed_through_seq,
            committed_header_hash,
            total_fsyncs: 0,
            total_group_committed_records: 0,
            total_group_committed_bytes: 0,
            last_fsync_latency_us: 0,
            max_fsync_latency_us: 0,
            poisoned_error: None,
        }));
        let prune_lock = Arc::new(RwLock::new(()));
        let durable_head_atomic = Arc::new(AtomicU64::new(durable_head));

        let q_clone = Arc::clone(&queue);
        let s_clone = Arc::clone(&shared);
        let d_clone = Arc::clone(&durable_head_atomic);

        let handle = thread::Builder::new()
            .name("midgard-wal-writer".to_string())
            .spawn(move || {
                writer_thread_loop(config, active_file, q_clone, s_clone, d_clone);
            })
            .map_err(EngineError::Io)?;

        Ok(Self {
            dir,
            queue,
            shared,
            prune_lock,
            durable_head_seq: durable_head_atomic,
            closed: AtomicBool::new(false),
            writer_thread: Mutex::new(Some(handle)),
        })
    }

    #[inline]
    pub fn durable_head_seq(&self) -> u64 {
        self.durable_head_seq.load(Ordering::Acquire)
    }

    pub fn enqueue(&self, req: WriteRequest) -> Result<(), EngineError> {
        if self.closed.load(Ordering::Acquire) {
            return Err(EngineError::Closed);
        }
        {
            let guard = self.shared.lock().unwrap_or_else(|e| e.into_inner());
            if let Some(err) = &guard.poisoned_error {
                return Err(EngineError::Poisoned(err.clone()));
            }
        }
        let (lock, cvar) = &*self.queue;
        let mut q = lock.lock().unwrap_or_else(|e| e.into_inner());
        if q.shutdown {
            return Err(EngineError::Closed);
        }
        if q.requests.is_empty() {
            q.first_enqueued_at = Some(Instant::now());
        }
        q.queued_records += req.metas.len().max(1);
        q.queued_bytes += req.frames.len();
        if req.urgent {
            q.urgent_pending = true;
        }
        q.requests.push_back(req);
        cvar.notify_one();
        Ok(())
    }

    pub fn enqueue_and_wait(&self, mut req: WriteRequest) -> Result<(), EngineError> {
        let signal = Arc::new((Mutex::new(None::<Result<(), String>>), Condvar::new()));
        let signal_clone = Arc::clone(&signal);
        let existing_cb = req.on_complete.take();
        req.on_complete = Some(Box::new(move |res| {
            if let Some(cb) = existing_cb {
                cb(res.clone());
            }
            let (lock, cvar) = &*signal_clone;
            let mut slot = lock.lock().unwrap_or_else(|e| e.into_inner());
            *slot = Some(res);
            cvar.notify_one();
        }));
        self.enqueue(req)?;

        let (lock, cvar) = &*signal;
        let mut slot = lock.lock().unwrap_or_else(|e| e.into_inner());
        while slot.is_none() {
            slot = cvar.wait(slot).unwrap_or_else(|e| e.into_inner());
        }
        match slot.take().unwrap() {
            Ok(()) => Ok(()),
            Err(msg) => Err(EngineError::Poisoned(msg)),
        }
    }

    /// Streams raw CRC32C-framed `AppendTx` records strictly past `after_seq`,
    /// bounded by `durable_head_seq`, `max_bytes`, and `max_records`.
    pub fn read_from_seq(
        &self,
        after_seq: u64,
        max_bytes: usize,
        max_records: usize,
    ) -> Result<WalRangeReadResult, EngineError> {
        if self.closed.load(Ordering::Acquire) {
            return Err(EngineError::Closed);
        }
        let _read_guard = self.prune_lock.read().unwrap_or_else(|e| e.into_inner());
        let (segments_snapshot, durable_head, committed_seq) = {
            let guard = self.shared.lock().unwrap_or_else(|e| e.into_inner());
            (
                guard.segments.clone(),
                guard.durable_head_seq,
                guard.committed_through_seq,
            )
        };

        let effective_max_records = max_records.max(1);
        let effective_max_bytes = if max_bytes == 0 {
            usize::MAX
        } else {
            max_bytes
        };

        let mut frames = Vec::new();
        let mut record_count: u32 = 0;
        let mut first_seq: u64 = 0;
        let mut last_seq: u64 = 0;
        let mut has_more = false;
        let mut frame_hdr = [0u8; WAL_FRAME_HEADER_BYTES];
        let mut payload_buf = Vec::new();

        'segments: for seg in &segments_snapshot {
            if seg.max_accept_seq <= after_seq || seg.min_accept_seq.is_none() {
                continue;
            }
            let file = File::open(&seg.path)?;
            let mut reader = BufReader::with_capacity(128 * 1024, file);

            // Binary search sparse index for highest offset with seq <= after_seq.
            let start_offset = match seg
                .sparse_index
                .binary_search_by_key(&after_seq, |&(seq, _)| seq)
            {
                Ok(idx) => seg.sparse_index[idx].1,
                Err(0) => WAL_SEGMENT_HEADER_BYTES as u64,
                Err(idx) => seg.sparse_index[idx - 1].1,
            };
            reader.seek(SeekFrom::Start(start_offset))?;
            let mut offset = start_offset;

            while offset + (WAL_FRAME_HEADER_BYTES as u64) <= seg.durable_file_size {
                reader.read_exact(&mut frame_hdr)?;
                let parsed = parse_frame_header(&frame_hdr).map_err(|e| {
                    EngineError::Corruption(format!(
                        "segment {} corrupt frame header at offset {offset}: {e:?}",
                        seg.path.display()
                    ))
                })?;
                let frame_total = (WAL_FRAME_HEADER_BYTES + parsed.payload_len) as u64;
                if offset + frame_total > seg.durable_file_size {
                    break;
                }
                payload_buf.resize(parsed.payload_len, 0);
                reader.read_exact(&mut payload_buf)?;

                if !verify_frame_crc(&frame_hdr, &payload_buf, parsed.stored_crc) {
                    return Err(EngineError::Corruption(format!(
                        "segment {} CRC32C mismatch while reading at offset {offset}",
                        seg.path.display()
                    )));
                }
                offset += frame_total;

                if parsed.record_type != RECORD_TYPE_APPEND_TX {
                    continue;
                }
                let seq = peek_append_tx_seq(&payload_buf).ok_or_else(|| {
                    EngineError::Corruption("AppendTx payload shorter than 8 bytes".into())
                })?;
                if seq <= after_seq {
                    continue;
                }
                if seq > durable_head {
                    break 'segments;
                }

                let frame_len = WAL_FRAME_HEADER_BYTES + parsed.payload_len;
                if (record_count as usize) >= effective_max_records
                    || (record_count > 0 && frames.len() + frame_len > effective_max_bytes)
                {
                    has_more = true;
                    break 'segments;
                }

                frames.extend_from_slice(&frame_hdr);
                frames.extend_from_slice(&payload_buf);
                if record_count == 0 {
                    first_seq = seq;
                }
                last_seq = seq;
                record_count += 1;
            }
        }

        let next_after_seq = if record_count > 0 {
            last_seq
        } else {
            after_seq
        };

        Ok(WalRangeReadResult {
            frames,
            record_count,
            first_seq,
            last_seq,
            next_after_seq,
            durable_head_seq: durable_head,
            committed_through_seq: committed_seq,
            has_more,
        })
    }

    /// O(1) segment compaction: unlinks only a contiguous oldest prefix of closed
    /// WAL segments whose `max_accept_seq <= through_seq` and
    /// `max_evicted_seq <= through_seq`. Never unlinks the active segment or any
    /// segment newer than an older retained segment.
    pub fn prune_through_seq(
        &self,
        through_seq: u64,
        sync_mode: SyncMode,
    ) -> Result<PruneWalResult, EngineError> {
        if self.closed.load(Ordering::Acquire) {
            return Err(EngineError::Closed);
        }
        let _write_guard = self.prune_lock.write().unwrap_or_else(|e| e.into_inner());
        if through_seq == 0 {
            let guard = self.shared.lock().unwrap_or_else(|e| e.into_inner());
            let oldest = guard
                .segments
                .iter()
                .filter_map(|s| s.min_accept_seq)
                .min()
                .unwrap_or(0);
            return Ok(PruneWalResult {
                unlinked_segments: 0,
                reclaimed_bytes: 0,
                remaining_segments: guard.segments.len() as u32,
                oldest_retained_seq: oldest,
            });
        }

        let (to_unlink, remaining_segments, oldest_retained_seq) = {
            let mut guard = self.shared.lock().unwrap_or_else(|e| e.into_inner());
            let mut unlink_list: Vec<(PathBuf, u64)> = Vec::new();
            let mut kept: Vec<SegmentMeta> = Vec::with_capacity(guard.segments.len());
            let total = guard.segments.len();
            let mut pruning_prefix = true;

            for (idx, seg) in guard.segments.drain(..).enumerate() {
                let is_active = idx + 1 == total;
                if pruning_prefix
                    && !is_active
                    && seg.max_accept_seq <= through_seq
                    && seg.max_evicted_seq <= through_seq
                {
                    unlink_list.push((seg.path, seg.durable_file_size));
                } else {
                    pruning_prefix = false;
                    kept.push(seg);
                }
            }
            let oldest = kept
                .iter()
                .filter_map(|s| s.min_accept_seq)
                .min()
                .unwrap_or(0);
            let remaining = kept.len() as u32;
            guard.segments = kept;
            (unlink_list, remaining, oldest)
        };

        let mut reclaimed_bytes = 0u64;
        let mut unlinked_segments = 0u32;
        for (path, size) in to_unlink {
            if path.exists() {
                fs::remove_file(&path)?;
            }
            reclaimed_bytes += size;
            unlinked_segments += 1;
        }
        if unlinked_segments > 0 {
            sync_dir(&self.dir, sync_mode)?;
        }

        Ok(PruneWalResult {
            unlinked_segments,
            reclaimed_bytes,
            remaining_segments,
            oldest_retained_seq,
        })
    }

    pub fn metrics(&self) -> WalMetricsSnapshot {
        let guard = self.shared.lock().unwrap_or_else(|e| e.into_inner());
        let active = guard.segments.last();
        let total_wal_bytes: u64 = guard.segments.iter().map(|s| s.durable_file_size).sum();
        WalMetricsSnapshot {
            segment_count: guard.segments.len() as u32,
            active_segment_id: active.map(|s| s.segment_id).unwrap_or(0),
            active_segment_bytes: active.map(|s| s.durable_file_size).unwrap_or(0),
            total_wal_bytes,
            durable_head_seq: guard.durable_head_seq,
            committed_through_seq: guard.committed_through_seq,
            committed_header_hash: guard.committed_header_hash,
            total_fsyncs: guard.total_fsyncs,
            total_group_committed_records: guard.total_group_committed_records,
            total_group_committed_bytes: guard.total_group_committed_bytes,
            last_fsync_latency_us: guard.last_fsync_latency_us,
            max_fsync_latency_us: guard.max_fsync_latency_us,
        }
    }

    pub fn close(&self) {
        if self.closed.swap(true, Ordering::AcqRel) {
            return;
        }
        {
            let (lock, cvar) = &*self.queue;
            let mut q = lock.lock().unwrap_or_else(|e| e.into_inner());
            q.shutdown = true;
            cvar.notify_all();
        }
        if let Some(handle) = self
            .writer_thread
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .take()
        {
            let _ = handle.join();
        }
    }
}

impl Drop for WalHandle {
    fn drop(&mut self) {
        self.close();
    }
}

struct PendingSegDelta {
    min_accept_seq: Option<u64>,
    max_accept_seq: u64,
    max_evicted_seq: u64,
    added_bytes: u64,
    added_records: u64,
    added_appends: u64,
    new_sparse_entries: Vec<(u64, u64)>,
}

impl PendingSegDelta {
    fn new() -> Self {
        Self {
            min_accept_seq: None,
            max_accept_seq: 0,
            max_evicted_seq: 0,
            added_bytes: 0,
            added_records: 0,
            added_appends: 0,
            new_sparse_entries: Vec::new(),
        }
    }

    fn reset(&mut self) {
        self.min_accept_seq = None;
        self.max_accept_seq = 0;
        self.max_evicted_seq = 0;
        self.added_bytes = 0;
        self.added_records = 0;
        self.added_appends = 0;
        self.new_sparse_entries.clear();
    }
}

fn writer_thread_loop(
    config: WalConfig,
    mut active_file: File,
    queue: Arc<(Mutex<WriteQueue>, Condvar)>,
    shared: Arc<Mutex<WalSharedState>>,
    durable_head_atomic: Arc<AtomicU64>,
) {
    let window = Duration::from_micros(config.group_commit_window_us);
    let mut batch: Vec<WriteRequest> = Vec::with_capacity(64);
    let mut io_buf: Vec<u8> = Vec::with_capacity(256 * 1024);

    let (
        mut active_seg_id,
        mut active_seg_offset,
        mut active_seg_append_count,
        mut durable_head,
        mut committed_seq,
        mut committed_hash,
    ) = {
        let guard = shared.lock().unwrap_or_else(|e| e.into_inner());
        let last = guard.segments.last().expect("active segment");
        (
            last.segment_id,
            last.durable_file_size,
            last.append_tx_count,
            guard.durable_head_seq,
            guard.committed_through_seq,
            guard.committed_header_hash,
        )
    };

    let mut poisoned: Option<String> = None;

    loop {
        batch.clear();
        {
            let (lock, cvar) = &*queue;
            let mut q = lock.lock().unwrap_or_else(|e| e.into_inner());
            while q.requests.is_empty() && !q.shutdown {
                q = cvar.wait(q).unwrap_or_else(|e| e.into_inner());
            }
            if q.requests.is_empty() && q.shutdown {
                break;
            }

            // Adaptive group-commit coalesce window anchored to the oldest queued
            // request so worst-case wait is bounded by `window + fdatasync_time`.
            if !window.is_zero() && !q.shutdown && !q.urgent_pending {
                while !q.shutdown
                    && !q.urgent_pending
                    && q.queued_records < config.group_commit_max_records
                    && q.queued_bytes < config.group_commit_max_bytes
                {
                    let elapsed = q
                        .first_enqueued_at
                        .map(|t| t.elapsed())
                        .unwrap_or(Duration::ZERO);
                    if elapsed >= window {
                        break;
                    }
                    let remaining = window - elapsed;
                    let (next_q, timeout) = cvar
                        .wait_timeout(q, remaining)
                        .unwrap_or_else(|e| e.into_inner());
                    q = next_q;
                    if timeout.timed_out() {
                        break;
                    }
                }
            }

            while let Some(req) = q.requests.pop_front() {
                batch.push(req);
            }
            q.queued_records = 0;
            q.queued_bytes = 0;
            q.urgent_pending = false;
            q.first_enqueued_at = None;
        }

        if let Some(err_msg) = &poisoned {
            for req in batch.drain(..) {
                if let Some(cb) = req.on_complete {
                    cb(Err(err_msg.clone()));
                }
            }
            continue;
        }

        io_buf.clear();
        let mut seg_delta = PendingSegDelta::new();
        let mut batch_records = 0u64;
        let mut batch_bytes = 0u64;
        let mut io_result: Result<(), String> = Ok(());
        let mut fsyncs_this_round = 0u64;
        let mut last_fsync_us = 0u64;

        let flush_active_buf = |file: &mut File,
                                buf: &mut Vec<u8>,
                                delta: &mut PendingSegDelta,
                                shared: &Arc<Mutex<WalSharedState>>,
                                durable_head_atomic: &Arc<AtomicU64>,
                                durable_head: u64,
                                committed_seq: u64,
                                committed_hash: HeaderHash,
                                fsyncs_this_round: &mut u64,
                                last_fsync_us: &mut u64|
         -> Result<(), String> {
            if buf.is_empty() {
                return Ok(());
            }
            let t0 = Instant::now();
            file.write_all(buf)
                .map_err(|e| format!("WAL write failed: {e}"))?;
            sync_file(file, config.sync_mode).map_err(|e| format!("WAL sync failed: {e}"))?;
            let us = t0.elapsed().as_micros() as u64;
            *fsyncs_this_round += 1;
            *last_fsync_us = us;
            buf.clear();

            let mut guard = shared.lock().unwrap_or_else(|e| e.into_inner());
            if let Some(last) = guard.segments.last_mut() {
                if let Some(min_s) = delta.min_accept_seq {
                    if last.min_accept_seq.is_none() {
                        last.min_accept_seq = Some(min_s);
                    }
                }
                if delta.max_accept_seq > last.max_accept_seq {
                    last.max_accept_seq = delta.max_accept_seq;
                }
                if delta.max_evicted_seq > last.max_evicted_seq {
                    last.max_evicted_seq = delta.max_evicted_seq;
                }
                last.durable_file_size += delta.added_bytes;
                last.record_count += delta.added_records;
                last.append_tx_count += delta.added_appends;
                last.sparse_index.append(&mut delta.new_sparse_entries);
            }
            guard.durable_head_seq = durable_head;
            guard.committed_through_seq = committed_seq;
            guard.committed_header_hash = committed_hash;
            guard.total_fsyncs += 1;
            guard.last_fsync_latency_us = us;
            if us > guard.max_fsync_latency_us {
                guard.max_fsync_latency_us = us;
            }
            durable_head_atomic.store(durable_head, Ordering::Release);
            delta.reset();
            Ok(())
        };

        'frames: for req in &batch {
            for meta in &req.metas {
                let frame_len = meta.frame_len as u64;
                if active_seg_offset > (WAL_SEGMENT_HEADER_BYTES as u64)
                    && active_seg_offset + frame_len > config.segment_max_bytes
                {
                    if let Err(err) = flush_active_buf(
                        &mut active_file,
                        &mut io_buf,
                        &mut seg_delta,
                        &shared,
                        &durable_head_atomic,
                        durable_head,
                        committed_seq,
                        committed_hash,
                        &mut fsyncs_this_round,
                        &mut last_fsync_us,
                    ) {
                        io_result = Err(err);
                        break 'frames;
                    }

                    let next_id = active_seg_id + 1;
                    match create_segment_file(
                        &config.dir,
                        next_id,
                        committed_seq,
                        committed_hash,
                        config.segment_max_bytes,
                        config.sync_mode,
                    ) {
                        Ok((new_file, new_meta)) => {
                            active_file = new_file;
                            active_seg_id = next_id;
                            active_seg_offset = WAL_SEGMENT_HEADER_BYTES as u64;
                            active_seg_append_count = 0;
                            let mut guard = shared.lock().unwrap_or_else(|e| e.into_inner());
                            guard.segments.push(new_meta);
                        }
                        Err(err) => {
                            io_result = Err(format!("WAL segment rotation failed: {err}"));
                            break 'frames;
                        }
                    }
                }

                let frame_slice =
                    &req.frames[meta.offset_in_buf..meta.offset_in_buf + meta.frame_len];
                io_buf.extend_from_slice(frame_slice);
                let frame_disk_offset = active_seg_offset;
                active_seg_offset += frame_len;
                seg_delta.added_bytes += frame_len;
                seg_delta.added_records += 1;
                batch_records += 1;
                batch_bytes += frame_len;

                match meta.kind {
                    FrameKind::AppendTx { accept_seq } => {
                        if seg_delta.min_accept_seq.is_none() {
                            seg_delta.min_accept_seq = Some(accept_seq);
                        }
                        if accept_seq > seg_delta.max_accept_seq {
                            seg_delta.max_accept_seq = accept_seq;
                        }
                        if accept_seq > durable_head {
                            durable_head = accept_seq;
                        }
                        if active_seg_append_count % SPARSE_INDEX_STRIDE == 0 {
                            seg_delta
                                .new_sparse_entries
                                .push((accept_seq, frame_disk_offset));
                        }
                        active_seg_append_count += 1;
                        seg_delta.added_appends += 1;
                    }
                    FrameKind::Watermark {
                        committed_through_seq,
                        header_hash,
                    } => {
                        if committed_through_seq >= committed_seq {
                            committed_seq = committed_through_seq;
                            committed_hash = header_hash;
                        }
                        if committed_through_seq > durable_head {
                            durable_head = committed_through_seq;
                        }
                    }
                    FrameKind::Evict { max_evicted_seq } => {
                        if max_evicted_seq > seg_delta.max_evicted_seq {
                            seg_delta.max_evicted_seq = max_evicted_seq;
                        }
                    }
                }
            }
        }

        if io_result.is_ok() {
            io_result = flush_active_buf(
                &mut active_file,
                &mut io_buf,
                &mut seg_delta,
                &shared,
                &durable_head_atomic,
                durable_head,
                committed_seq,
                committed_hash,
                &mut fsyncs_this_round,
                &mut last_fsync_us,
            );
        }

        if io_result.is_ok() && batch_records > 0 {
            let mut guard = shared.lock().unwrap_or_else(|e| e.into_inner());
            guard.total_group_committed_records += batch_records;
            guard.total_group_committed_bytes += batch_bytes;
        }

        if let Err(err) = &io_result {
            poisoned = Some(err.clone());
            let mut guard = shared.lock().unwrap_or_else(|e| e.into_inner());
            guard.poisoned_error = Some(err.clone());
        }

        for req in batch.drain(..) {
            if let Some(cb) = req.on_complete {
                cb(io_result.clone());
            }
        }
    }
}
