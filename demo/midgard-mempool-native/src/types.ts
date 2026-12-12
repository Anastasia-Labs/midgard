export type SubmitSource = "native" | "peer";
export type SyncMode = "fdatasync" | "fsync" | "nosync";
export type OrderMode = "accept_seq" | "ancestor_fee_rate";

export type AdmitStatus =
  | "accepted"
  | "duplicate_tx"
  | "double_spend"
  | "missing_input"
  | "invalid_tx"
  | "batch_aborted";

export interface CausalMempoolConfig {
  readonly walDir: string;
  readonly segmentMaxBytes?: bigint | number;
  readonly groupCommitWindowUs?: number;
  readonly groupCommitMaxBytes?: number;
  readonly groupCommitMaxRecords?: number;
  readonly syncMode?: SyncMode;
  readonly requireBaseUtxos?: boolean;
  readonly weightPerByte?: bigint | number;
  readonly memUnitsPerWeight?: bigint | number;
  readonly stepsPerWeight?: bigint | number;
}

export interface UtxoEntry {
  readonly outref: Uint8Array;
  readonly output: Uint8Array;
}

export interface TxAdmissionInput {
  readonly submitSource: SubmitSource;
  readonly fee: bigint;
  readonly exUnitsMem: bigint;
  readonly exUnitsSteps: bigint;
  readonly txId: Uint8Array;
  readonly txCbor: Uint8Array;
  readonly spentOutrefs: readonly Uint8Array[];
  readonly producedOutputs: readonly UtxoEntry[];
}

export interface AdmitBatchOptions {
  readonly allOrNothing?: boolean;
}

export interface AdmitTxResult {
  readonly status: AdmitStatus;
  readonly acceptSeq: bigint;
}

export interface AdmitBatchResult {
  readonly results: readonly AdmitTxResult[];
  readonly acceptedCount: number;
  readonly rejectedCount: number;
  readonly firstAcceptSeq: bigint;
  readonly lastAcceptSeq: bigint;
}

export interface SelectionOptions {
  readonly order?: OrderMode;
  readonly maxTxs?: number;
  readonly maxBytes?: bigint;
  readonly maxExUnitsMem?: bigint;
  readonly maxExUnitsSteps?: bigint;
  readonly includeUndurable?: boolean;
  readonly includeCbor?: boolean;
}

export interface SelectedTx {
  readonly acceptSeq: bigint;
  readonly txId: Uint8Array;
  readonly submitSource: SubmitSource;
  readonly fee: bigint;
  readonly exUnitsMem: bigint;
  readonly exUnitsSteps: bigint;
  readonly weight: bigint;
  readonly txBytes: bigint;
  readonly txCbor: Uint8Array | null;
  readonly parentSeqs: readonly bigint[];
}

export interface ForeignBlockReconcileInput {
  readonly includedTxIds: readonly Uint8Array[];
  readonly conflictSpentOutrefs: readonly Uint8Array[];
  readonly producedBaseUtxos?: readonly UtxoEntry[];
}

export interface ForeignBlockReconcileResult {
  readonly includedRemoved: readonly Uint8Array[];
  readonly conflictedEvicted: readonly Uint8Array[];
  readonly survivingCount: bigint;
}

export interface EvictedTx {
  readonly acceptSeq: bigint;
  readonly txId: Uint8Array;
}

export interface EvictionResult {
  readonly evicted: readonly EvictedTx[];
  readonly freedBytes: bigint;
  readonly remainingCount: bigint;
}

export interface WalRangeOptions {
  readonly maxBytes?: number;
  readonly maxRecords?: number;
}

export interface WalRangeResult {
  readonly frames: Uint8Array;
  readonly recordCount: number;
  readonly firstSeq: bigint;
  readonly lastSeq: bigint;
  readonly nextAfterSeq: bigint;
  readonly durableHeadSeq: bigint;
  readonly committedThroughSeq: bigint;
  readonly hasMore: boolean;
}

export interface WalAppendTxRecord {
  readonly acceptSeq: bigint;
  readonly submitSource: SubmitSource;
  readonly fee: bigint;
  readonly exUnitsMem: bigint;
  readonly exUnitsSteps: bigint;
  readonly txId: Uint8Array;
  readonly txCbor: Uint8Array;
  readonly spentOutrefs: readonly Uint8Array[];
  readonly producedOutputs: readonly UtxoEntry[];
}

export interface PruneWalResult {
  readonly unlinkedSegments: number;
  readonly reclaimedBytes: bigint;
  readonly remainingSegments: number;
  readonly oldestRetainedSeq: bigint;
}

export interface OpenSummary {
  readonly committedThroughSeq: bigint;
  readonly committedHeaderHash: Uint8Array;
  readonly recoveredTxCount: bigint;
  readonly recoveredWalRecords: bigint;
  readonly truncatedTailBytes: bigint;
  readonly nextAcceptSeq: bigint;
  readonly durableHeadSeq: bigint;
  readonly segmentCount: number;
}

export interface AdvanceWatermarkResult {
  readonly committedThroughSeq: bigint;
  readonly retiredTxCount: bigint;
  readonly remainingPendingCount: bigint;
}

export interface MempoolDiagnostics {
  readonly pendingTxCount: bigint;
  readonly pendingTxBytes: bigint;
  readonly uncommittedUtxoCount: bigint;
  readonly spentBaseOutrefCount: bigint;
  readonly spentUncommittedOutrefCount: bigint;
  readonly baseUtxoCount: bigint;
  readonly nextAcceptSeq: bigint;
  readonly durableHeadSeq: bigint;
  readonly committedThroughSeq: bigint;
  readonly committedHeaderHashHex: string;
  readonly segmentCount: number;
  readonly activeSegmentId: bigint;
  readonly activeSegmentBytes: bigint;
  readonly totalWalBytes: bigint;
  readonly totalFsyncs: bigint;
  readonly totalGroupCommittedRecords: bigint;
  readonly totalGroupCommittedBytes: bigint;
  readonly lastFsyncLatencyUs: bigint;
  readonly maxFsyncLatencyUs: bigint;
  readonly totalEvictedTxs: bigint;
  readonly totalForeignIncludedTxs: bigint;
  readonly totalForeignConflictedTxs: bigint;
}
