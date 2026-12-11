use std::fmt;
use std::path::PathBuf;

pub type TxId = [u8; 32];
pub type HeaderHash = [u8; 28];
pub type OutRef = Box<[u8]>;
pub type OutputBytes = Box<[u8]>;

pub const SUBMIT_SOURCE_NATIVE: u8 = 0;
pub const SUBMIT_SOURCE_PEER: u8 = 1;

pub const DEFAULT_SEGMENT_MAX_BYTES: u64 = 64 * 1024 * 1024;
pub const DEFAULT_GROUP_COMMIT_WINDOW_US: u64 = 5_000;
pub const DEFAULT_GROUP_COMMIT_MAX_BYTES: usize = 4 * 1024 * 1024;
pub const DEFAULT_GROUP_COMMIT_MAX_RECORDS: usize = 4_096;
pub const DEFAULT_WEIGHT_PER_BYTE: u64 = 1;
pub const DEFAULT_MEM_UNITS_PER_WEIGHT: u64 = 1_000;
pub const DEFAULT_STEPS_PER_WEIGHT: u64 = 1_000_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SyncMode {
    Fdatasync,
    Fsync,
    NoSync,
}

#[derive(Debug, Clone)]
pub struct WalConfig {
    pub dir: PathBuf,
    pub segment_max_bytes: u64,
    pub group_commit_window_us: u64,
    pub group_commit_max_bytes: usize,
    pub group_commit_max_records: usize,
    pub sync_mode: SyncMode,
}

impl WalConfig {
    pub fn new(dir: impl Into<PathBuf>) -> Self {
        Self {
            dir: dir.into(),
            segment_max_bytes: DEFAULT_SEGMENT_MAX_BYTES,
            group_commit_window_us: DEFAULT_GROUP_COMMIT_WINDOW_US,
            group_commit_max_bytes: DEFAULT_GROUP_COMMIT_MAX_BYTES,
            group_commit_max_records: DEFAULT_GROUP_COMMIT_MAX_RECORDS,
            sync_mode: SyncMode::Fdatasync,
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct DagConfig {
    pub require_base_utxos: bool,
    pub weight_per_byte: u64,
    pub mem_units_per_weight: u64,
    pub steps_per_weight: u64,
}

impl Default for DagConfig {
    fn default() -> Self {
        Self {
            require_base_utxos: false,
            weight_per_byte: DEFAULT_WEIGHT_PER_BYTE,
            mem_units_per_weight: DEFAULT_MEM_UNITS_PER_WEIGHT,
            steps_per_weight: DEFAULT_STEPS_PER_WEIGHT,
        }
    }
}

impl DagConfig {
    #[inline]
    pub fn compute_weight(&self, tx_bytes: u64, ex_units_mem: u64, ex_units_steps: u64) -> u64 {
        let byte_w = tx_bytes.saturating_mul(self.weight_per_byte.max(1));
        let mem_w = if self.mem_units_per_weight == 0 || ex_units_mem == 0 {
            0
        } else {
            ex_units_mem.div_ceil(self.mem_units_per_weight)
        };
        let steps_w = if self.steps_per_weight == 0 || ex_units_steps == 0 {
            0
        } else {
            ex_units_steps.div_ceil(self.steps_per_weight)
        };
        byte_w.saturating_add(mem_w).saturating_add(steps_w).max(1)
    }
}

#[derive(Debug, Clone)]
pub struct EngineConfig {
    pub wal: WalConfig,
    pub dag: DagConfig,
}

impl EngineConfig {
    pub fn new(dir: impl Into<PathBuf>) -> Self {
        Self {
            wal: WalConfig::new(dir),
            dag: DagConfig::default(),
        }
    }
}

#[derive(Debug, Clone)]
pub struct TxInput {
    pub submit_source: u8,
    pub fee: u64,
    pub ex_units_mem: u64,
    pub ex_units_steps: u64,
    pub tx_id: TxId,
    pub tx_cbor: Box<[u8]>,
    pub spent_outrefs: Vec<OutRef>,
    pub produced_outputs: Vec<(OutRef, OutputBytes)>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WalAppendTx {
    pub accept_seq: u64,
    pub submit_source: u8,
    pub fee: u64,
    pub ex_units_mem: u64,
    pub ex_units_steps: u64,
    pub tx_id: TxId,
    pub tx_cbor: Box<[u8]>,
    pub spent_outrefs: Vec<OutRef>,
    pub produced_outputs: Vec<(OutRef, OutputBytes)>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WalRecord {
    AppendTx(WalAppendTx),
    Watermark {
        committed_through_seq: u64,
        header_hash: HeaderHash,
    },
    Evict {
        accept_seqs: Vec<u64>,
    },
}

#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AdmitStatus {
    Accepted = 0,
    DuplicateTx = 1,
    DoubleSpend = 2,
    MissingInput = 3,
    InvalidTx = 4,
    BatchAborted = 5,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AdmitTxOutcome {
    pub status: AdmitStatus,
    pub accept_seq: u64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AdmitBatchOutcome {
    pub results: Vec<AdmitTxOutcome>,
    pub accepted_count: u32,
    pub rejected_count: u32,
    pub first_accept_seq: u64,
    pub last_accept_seq: u64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OrderMode {
    AcceptSeq,
    AncestorFeeRate,
}

#[derive(Debug, Clone, Copy)]
pub struct BatchSelectionOptions {
    pub order: OrderMode,
    pub max_txs: usize,
    pub max_bytes: u64,
    pub max_ex_units_mem: u64,
    pub max_ex_units_steps: u64,
    pub include_undurable: bool,
    pub include_cbor: bool,
}

impl Default for BatchSelectionOptions {
    fn default() -> Self {
        Self {
            order: OrderMode::AcceptSeq,
            max_txs: 10_000,
            max_bytes: u64::MAX,
            max_ex_units_mem: u64::MAX,
            max_ex_units_steps: u64::MAX,
            include_undurable: false,
            include_cbor: true,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SelectedTx {
    pub accept_seq: u64,
    pub tx_id: TxId,
    pub submit_source: u8,
    pub fee: u64,
    pub ex_units_mem: u64,
    pub ex_units_steps: u64,
    pub weight: u64,
    pub tx_bytes: u64,
    pub tx_cbor: Option<Box<[u8]>>,
    pub parent_seqs: Vec<u64>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ForeignReconcileResult {
    pub included_removed: Vec<TxId>,
    pub conflicted_evicted: Vec<TxId>,
    pub surviving_count: u64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EvictionResult {
    pub evicted: Vec<(u64, TxId)>,
    pub freed_bytes: u64,
    pub remaining_count: u64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WalRangeReadResult {
    pub frames: Vec<u8>,
    pub record_count: u32,
    pub first_seq: u64,
    pub last_seq: u64,
    pub next_after_seq: u64,
    pub durable_head_seq: u64,
    pub committed_through_seq: u64,
    pub has_more: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PruneWalResult {
    pub unlinked_segments: u32,
    pub reclaimed_bytes: u64,
    pub remaining_segments: u32,
    pub oldest_retained_seq: u64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OpenSummary {
    pub committed_through_seq: u64,
    pub committed_header_hash: HeaderHash,
    pub recovered_tx_count: u64,
    pub recovered_wal_records: u64,
    pub truncated_tail_bytes: u64,
    pub next_accept_seq: u64,
    pub durable_head_seq: u64,
    pub segment_count: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AdvanceWatermarkSummary {
    pub committed_through_seq: u64,
    pub retired_tx_count: u64,
    pub remaining_pending_count: u64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EngineDiagnostics {
    pub pending_tx_count: u64,
    pub pending_tx_bytes: u64,
    pub uncommitted_utxo_count: u64,
    pub spent_base_outref_count: u64,
    pub spent_uncommitted_outref_count: u64,
    pub base_utxo_count: u64,
    pub next_accept_seq: u64,
    pub durable_head_seq: u64,
    pub committed_through_seq: u64,
    pub committed_header_hash: HeaderHash,
    pub segment_count: u32,
    pub active_segment_id: u64,
    pub active_segment_bytes: u64,
    pub total_wal_bytes: u64,
    pub total_fsyncs: u64,
    pub total_group_committed_records: u64,
    pub total_group_committed_bytes: u64,
    pub last_fsync_latency_us: u64,
    pub max_fsync_latency_us: u64,
    pub total_evicted_txs: u64,
    pub total_foreign_included_txs: u64,
    pub total_foreign_conflicted_txs: u64,
}

#[derive(Debug)]
pub enum EngineError {
    Io(std::io::Error),
    Corruption(String),
    InvalidArgument(String),
    Closed,
    Poisoned(String),
}

impl fmt::Display for EngineError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(err) => write!(f, "WAL I/O error: {err}"),
            Self::Corruption(msg) => write!(f, "WAL corruption: {msg}"),
            Self::InvalidArgument(msg) => write!(f, "Invalid argument: {msg}"),
            Self::Closed => write!(f, "Mempool engine is closed"),
            Self::Poisoned(msg) => write!(f, "WAL durability failure (poisoned): {msg}"),
        }
    }
}

impl std::error::Error for EngineError {}

impl From<std::io::Error> for EngineError {
    fn from(err: std::io::Error) -> Self {
        Self::Io(err)
    }
}
