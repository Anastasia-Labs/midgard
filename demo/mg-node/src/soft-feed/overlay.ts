import {
  dropSoftFeedPrefix,
  SOFT_FEED_HEAD_INTERVAL_MS,
  SOFT_FEED_SEQUENCE_RANGE,
  type SoftFeedBatch,
  type SoftFeedHeadState,
  type VerifiedSoftFeedBatch,
  verifySoftFeedBatch,
} from "@al-ft/midgard-core/soft-feed";

import type { LiveUtxoRow } from "../projection/schema.js";
import {
  decodeSoftFeedBatchTxs,
  DEFAULT_MAX_SOFT_BYTES,
  DEFAULT_MAX_SOFT_OUTPUTS,
  DEFAULT_MAX_SOFT_TXS,
  formatSoftOverlayPrometheusMetrics,
  type LandedBlockRebaseInput,
  type MgNodeSoftOverlayOptions,
  type SoftFeedApplyResult,
  type SoftFeedRejectReason,
  type SoftOverlayContext,
  type SoftOverlayRebaseResult,
  type SoftOverlayStats,
  type SoftTxEntry,
} from "./overlay.helpers.js";
import { SoftOverlayStore } from "./overlay-store.js";

export {
  DEFAULT_MAX_SOFT_BYTES,
  DEFAULT_MAX_SOFT_OUTPUTS,
  DEFAULT_MAX_SOFT_TXS,
  type LandedBlockRebaseInput,
  type MgNodeSoftOverlayOptions,
  type SoftFeedApplyResult,
  type SoftFeedRejectReason,
  type SoftOverlayContext,
  type SoftOverlayRebaseResult,
  type SoftOverlayStats,
  type SoftTxEntry,
} from "./overlay.helpers.js";

/** Ephemeral operator-signed state above the landed projection. */
export class MgNodeSoftOverlay {
  private readonly maxSoftTxs: number;
  private readonly maxSoftOutputs: number;
  private readonly maxSoftBytes: number;
  private readonly nowMs: () => number;
  private readonly onMetrics?: (stats: SoftOverlayStats) => void;

  private parentHeaderHash: string | undefined;
  private operatorKey: string | undefined;
  private lastSeq = 0n;
  private requiredSeq = 0n;
  private liveAt = -Infinity;
  private readonly batchSizes: number[] = [];

  // A full local prefix alone says nothing about the operator's current
  // pool. Only a recent signed live head can certify an idle or empty view.
  get currentParent(): string | undefined {
    return this.ready ? this.parentHeaderHash : undefined;
  }

  get ready(): boolean {
    return (
      this.lastSeq >= this.requiredSeq &&
      this.nowMs() - this.liveAt < 3 * SOFT_FEED_HEAD_INTERVAL_MS
    );
  }

  disconnect(): void {
    this.liveAt = -Infinity;
  }

  /** Called after verifying the operator, deployment and current landed tip. */
  observeHead(
    parent: string,
    operator: string,
    seq: bigint,
    publishedAtMs: bigint,
    state: SoftFeedHeadState,
  ): void {
    const now = this.nowMs();
    const signedAt = Number(publishedAtMs);
    if (signedAt > now + SOFT_FEED_HEAD_INTERVAL_MS) return;
    this.observeCursor(parent, operator, seq);
    // A rebuilding notice starts a new session. Delayed notices from that
    // session cannot invalidate a later live head or revive an old session.
    if (
      state === "live" &&
      seq / SOFT_FEED_SEQUENCE_RANGE === this.lastSeq / SOFT_FEED_SEQUENCE_RANGE
    ) {
      this.liveAt = Math.max(this.liveAt, Math.min(now, signedAt));
    }
  }

  private observeCursor(parent: string, operator: string, seq: bigint) {
    const base = seq - (seq % SOFT_FEED_SEQUENCE_RANGE);
    if (
      parent !== this.parentHeaderHash ||
      operator !== this.operatorKey ||
      base > this.lastSeq
    ) {
      this.clear();
      this.parentHeaderHash = parent;
      this.operatorKey = operator;
      this.lastSeq = base;
    }
    if (seq > this.requiredSeq) this.requiredSeq = seq;
  }

  get sequence() {
    return this.lastSeq;
  }
  private store?: SoftOverlayStore;
  private readonly addressTextCache = new Map<string, string>();

  private acceptedBatches = 0;
  private appliedTxsTotal = 0;
  private droppedBatches = 0;
  private readonly rejectedByReason = new Map<string, number>();
  private rebasedBlocks = 0;
  private partialRebases = 0;
  private clears = 0;
  private lastLagMs = 0;

  constructor(options: MgNodeSoftOverlayOptions = {}) {
    this.maxSoftTxs = Math.max(1, options.maxSoftTxs ?? DEFAULT_MAX_SOFT_TXS);
    this.maxSoftOutputs = Math.max(
      1,
      options.maxSoftOutputs ?? DEFAULT_MAX_SOFT_OUTPUTS,
    );
    this.maxSoftBytes = Math.max(
      1,
      options.maxSoftBytes ?? DEFAULT_MAX_SOFT_BYTES,
    );
    this.nowMs = options.nowMs ?? (() => Date.now());
    this.onMetrics = options.onMetrics;
  }

  get active(): boolean {
    return (this.store?.count ?? 0) > 0;
  }

  get spentCount() {
    return this.store?.spent ?? 0;
  }

  get bytesUsed(): number {
    return this.store?.bytes ?? 0;
  }

  stats(): SoftOverlayStats {
    const rejected: Record<string, number> = {};
    for (const [reason, count] of this.rejectedByReason) {
      rejected[reason] = count;
    }
    return {
      overlayTxs: this.store?.count ?? 0,
      overlayOutputs: this.store?.outputs ?? 0,
      overlaySpentOutRefs: this.spentCount,
      overlayBytes: this.bytesUsed,
      maxSoftTxs: this.maxSoftTxs,
      maxSoftOutputs: this.maxSoftOutputs,
      maxSoftBytes: this.maxSoftBytes,
      acceptedBatches: this.acceptedBatches,
      appliedTxsTotal: this.appliedTxsTotal,
      droppedBatches: this.droppedBatches,
      rejectedByReason: rejected,
      rebasedBlocks: this.rebasedBlocks,
      partialRebases: this.partialRebases,
      clears: this.clears,
      lastLagMs: this.lastLagMs,
      lastSeq: this.lastSeq,
      parentHeaderHash: this.parentHeaderHash,
    };
  }

  /** Records a drop discovered upstream (e.g. subscriber queue overflow or decompression failure). */
  recordExternalDrop(reason: string): void {
    this.droppedBatches += 1;
    this.rejectedByReason.set(
      reason,
      (this.rejectedByReason.get(reason) ?? 0) + 1,
    );
    this.emitMetrics();
  }

  /** Renders Prometheus exposition metrics for this overlay. */
  formatPrometheusMetrics(): string {
    return formatSoftOverlayPrometheusMetrics(this.stats());
  }

  /** Discards all ephemeral soft state (called on L1 reorg, full landing, or operator shift). */
  clear(): void {
    const hadState =
      this.parentHeaderHash !== undefined || (this.store?.count ?? 0) > 0;
    this.parentHeaderHash = undefined;
    this.operatorKey = undefined;
    this.lastSeq = 0n;
    this.requiredSeq = 0n;
    this.liveAt = -Infinity;
    this.batchSizes.length = 0;
    this.store?.close();
    this.store = undefined;
    if (hadState) {
      this.clears += 1;
      this.emitMetrics();
    }
  }

  /** Invalidates overlay if the landed tip changed (legacy fallback without block tx metadata). */
  onLandedTipChanged(newTipHeaderHash: string | undefined): void {
    if (
      this.parentHeaderHash !== undefined &&
      this.parentHeaderHash !== newTipHeaderHash
    ) {
      this.rebasedBlocks += 1;
      this.clear();
    }
  }

  /** Keep an unconfirmed suffix only over its exact, conflict-free landed prefix. */
  rebaseOnLandedBlock(block: LandedBlockRebaseInput): SoftOverlayRebaseResult {
    const store = this.store;
    if (!store || !store.count) {
      this.onLandedTipChanged(block.headerHash);
      return { action: "noop", evictedTxs: 0, remainingTxs: 0 };
    }
    const prevCount = store.count;
    if (block.headerHash === this.parentHeaderHash) {
      return { action: "noop", evictedTxs: 0, remainingTxs: prevCount };
    }
    this.rebasedBlocks += 1;
    const prefixLen = block.txIds.length;
    const discard = (): SoftOverlayRebaseResult => {
      this.clear();
      return { action: "cleared", evictedTxs: prevCount, remainingTxs: 0 };
    };
    if (
      block.prevHeaderHash !== this.parentHeaderHash ||
      prefixLen >= prevCount ||
      !store.rebase(block)
    )
      return discard();

    this.parentHeaderHash = block.headerHash;
    const { removed } = dropSoftFeedPrefix(this.batchSizes, prefixLen);
    this.lastSeq -= BigInt(removed);
    this.requiredSeq = this.lastSeq;
    this.liveAt = -Infinity;
    this.partialRebases += 1;
    this.emitMetrics();
    return {
      action: "rebased_partial",
      evictedTxs: prefixLen,
      remainingTxs: store.count,
    };
  }

  /** Invalidates overlay if the scheduled active operator rotated. */
  onOperatorShiftChanged(activeOperatorKey: string | undefined): void {
    const normalized = activeOperatorKey?.toLowerCase();
    if (this.operatorKey !== undefined && this.operatorKey !== normalized) {
      this.clear();
    }
  }

  /** Verifies and atomically applies a signed `SoftFeedBatch`. */
  applyBatch(
    batch: SoftFeedBatch,
    ctx: SoftOverlayContext,
  ): SoftFeedApplyResult {
    const signerKeyHash = verifySoftFeedBatch(batch, ctx.hubOraclePolicyId);
    if (signerKeyHash === null) {
      return this.reject("invalid_signature_or_deployment");
    }
    return this.applyWithVerifiedSigner(batch, signerKeyHash, ctx);
  }

  /**
   * Atomically applies a batch already authenticated at the wire trust boundary
   * by `verifyAndDecodeSoftFeedBatch`, avoiding redundant Ed25519 re-hashing.
   */
  applyVerifiedBatch(
    verified: VerifiedSoftFeedBatch,
    ctx: SoftOverlayContext,
  ): SoftFeedApplyResult {
    if (
      verified.hubOraclePolicyId !== ctx.hubOraclePolicyId.trim().toLowerCase()
    ) {
      return this.reject("invalid_signature_or_deployment");
    }
    return this.applyWithVerifiedSigner(
      verified.batch,
      verified.signerKeyHash,
      ctx,
    );
  }

  private applyWithVerifiedSigner(
    batch: SoftFeedBatch,
    signerKeyHash: string,
    ctx: SoftOverlayContext,
  ): SoftFeedApplyResult {
    const activeOp = ctx.activeOperatorKey?.toLowerCase();
    if (activeOp === undefined || signerKeyHash !== activeOp) {
      return this.reject("not_active_operator");
    }
    const batchParent = batch.parentHeaderHash.toString("hex");
    if (
      ctx.landedTipHeaderHash === undefined ||
      batchParent !== ctx.landedTipHeaderHash
    ) {
      return this.reject("parent_header_mismatch");
    }
    this.observeCursor(batchParent, signerKeyHash, batch.seq);
    if (batch.seq <= this.lastSeq) return this.reject("non_monotonic_seq");
    if (batch.seq !== this.lastSeq + 1n) return this.reject("sequence_gap");

    const current = this.store;
    const appliedTxs = batch.txs.length;
    if ((current?.count ?? 0) + appliedTxs > this.maxSoftTxs)
      return this.reject("overlay_capacity_exceeded");
    const txs = decodeSoftFeedBatchTxs(batch, this.addressTextCache);
    if (!txs) return this.reject("invalid_tx_delta");
    const store = current ?? new SoftOverlayStore();
    const rejection = store.append(txs, this.maxSoftOutputs, this.maxSoftBytes);
    if (rejection) {
      if (!current) store.close();
      return this.reject(rejection);
    }
    this.store = store;
    this.batchSizes.push(appliedTxs);
    this.lastSeq = batch.seq;
    this.acceptedBatches += 1;
    this.appliedTxsTotal += appliedTxs;
    this.lastLagMs = Math.max(0, this.nowMs() - Number(batch.publishedAtMs));
    this.emitMetrics();
    return { accepted: true, appliedTxs, seq: batch.seq };
  }

  private reject(reason: SoftFeedRejectReason): SoftFeedApplyResult {
    this.droppedBatches += 1;
    this.rejectedByReason.set(
      reason,
      (this.rejectedByReason.get(reason) ?? 0) + 1,
    );
    this.emitMetrics();
    return { accepted: false, reason };
  }

  private emitMetrics(): void {
    if (this.onMetrics !== undefined) {
      this.onMetrics(this.stats());
    }
  }

  isSpent(outRef: Buffer): boolean {
    return this.store?.isSpent(outRef) ?? false;
  }

  getProduced(outRef: Buffer): Buffer | undefined {
    return this.store?.getProduced(outRef);
  }

  hasTx(txId: Buffer): boolean {
    return this.store?.hasTx(txId) ?? false;
  }

  getSoftTx(txId: Buffer): SoftTxEntry | undefined {
    const txCbor = this.store?.getTx(txId);
    if (txCbor === undefined || this.parentHeaderHash === undefined) {
      return undefined;
    }
    return { txCbor, parentHeaderHash: this.parentHeaderHash };
  }

  /** Overlays soft spent/produced deltas onto base landed address UTxOs in outref order. */
  overlayAddressUtxos(
    address: string,
    baseRows: readonly LiveUtxoRow[],
    options: Readonly<{
      cursor?: Buffer;
      limit: number;
      excludeOutRefs?: ReadonlySet<string>;
    }>,
  ): readonly LiveUtxoRow[] {
    const need = options.limit + 1;
    const soft =
      this.store?.byAddress(
        address,
        options.cursor ?? Buffer.alloc(0),
        need,
        options.excludeOutRefs,
      ) ?? [];
    // The projection already excludes soft spends. Merge at most one page from each.
    return [...soft, ...baseRows]
      .sort((a, b) => Buffer.compare(a.outref, b.outref))
      .slice(0, need);
  }
}
