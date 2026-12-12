import {
  type SoftFeedBatch,
  type VerifiedSoftFeedBatch,
  verifySoftFeedBatch,
} from "@al-ft/midgard-core/soft-feed";

import type { LiveUtxoRow } from "../projection/schema.js";
import {
  checkSoftOverlayCapacity,
  decodeSoftFeedBatchTxs,
  DEFAULT_MAX_SOFT_BYTES,
  DEFAULT_MAX_SOFT_OUTPUTS,
  DEFAULT_MAX_SOFT_TXS,
  formatSoftOverlayPrometheusMetrics,
  type LandedBlockRebaseInput,
  landedOutputsCover,
  matchesSoftPrefix,
  type MgNodeSoftOverlayOptions,
  type OrderedSoftTxRecord,
  producedRowBytes,
  type SoftFeedApplyResult,
  type SoftFeedRejectReason,
  type SoftOverlayContext,
  type SoftOverlayRebaseResult,
  type SoftOverlayStats,
  type SoftTxEntry,
  SPENT_OUTREF_OVERHEAD_BYTES,
} from "./overlay.helpers.js";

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

/**
 * Strictly ephemeral, memory-bounded in-memory soft-confirmation overlay for
 * `mg-node` (`--soft-feed`). Never persisted to disk, never consumed by
 * `mg-challenger`. Supports O(1) per-tx apply, O(1) full clear on reorgs/shifts,
 * and exact prefix eviction when a landed block confirms a prefix of soft txs.
 */
export class MgNodeSoftOverlay {
  private readonly maxSoftTxs: number;
  private readonly maxSoftOutputs: number;
  private readonly maxSoftBytes: number;
  private readonly nowMs: () => number;
  private readonly onMetrics?: (stats: SoftOverlayStats) => void;

  private parentHeaderHash: string | undefined;
  private operatorKey: string | undefined;
  private lastSeq = 0n;
  private readonly spent = new Set<string>();
  private readonly produced = new Map<string, LiveUtxoRow>();
  private readonly producedByAddress = new Map<
    string,
    Map<string, LiveUtxoRow>
  >();
  private readonly softTxs = new Map<string, Buffer>();
  private txOrder: (OrderedSoftTxRecord | undefined)[] = [];
  private txOrderHead = 0;
  private readonly addressTextCache = new Map<string, string>();

  private overlayBytes = 0;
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
    return this.softTxs.size > 0;
  }

  get spentOutRefs(): ReadonlySet<string> {
    return this.spent;
  }

  get bytesUsed(): number {
    return this.overlayBytes;
  }

  hasProducedForAddress(address: string): boolean {
    const addrMap = this.producedByAddress.get(address);
    return addrMap !== undefined && addrMap.size > 0;
  }

  stats(): SoftOverlayStats {
    const rejected: Record<string, number> = {};
    for (const [reason, count] of this.rejectedByReason) {
      rejected[reason] = count;
    }
    return {
      overlayTxs: this.softTxs.size,
      overlayOutputs: this.produced.size,
      overlaySpentOutRefs: this.spent.size,
      overlayBytes: this.overlayBytes,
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

  /** Discards all ephemeral soft state in O(1) (called on L1 reorg, full landing, or operator shift). */
  clear(): void {
    const hadState =
      this.parentHeaderHash !== undefined || this.softTxs.size > 0;
    this.parentHeaderHash = undefined;
    this.operatorKey = undefined;
    this.lastSeq = 0n;
    this.spent.clear();
    this.produced.clear();
    this.producedByAddress.clear();
    this.softTxs.clear();
    this.txOrder = [];
    this.txOrderHead = 0;
    this.overlayBytes = 0;
    if (hadState) {
      this.clears += 1;
      this.emitMetrics();
    }
  }

  /** Invalidates overlay in O(1) if the landed tip changed (legacy fallback without block tx metadata). */
  onLandedTipChanged(newTipHeaderHash: string | undefined): void {
    if (
      this.parentHeaderHash !== undefined &&
      this.parentHeaderHash !== newTipHeaderHash
    ) {
      this.rebasedBlocks += 1;
      this.clear();
    }
  }

  /**
   * Advances the overlay across a newly landed L1 block:
   * - O(1) clear if the block covers all soft txs, forks from a different parent,
   *   diverges from the soft tx prefix, or conflicts via L1 events (withdrawals/forced txs).
   * - Exact prefix eviction if `block.txIds` matches a strict non-empty prefix of
   *   soft txs without conflicts, preserving newer unconfirmed soft txs seamlessly.
   */
  rebaseOnLandedBlock(block: LandedBlockRebaseInput): SoftOverlayRebaseResult {
    const prevCount = this.softTxs.size;
    if (this.parentHeaderHash === undefined || prevCount === 0) {
      return { action: "noop", evictedTxs: 0, remainingTxs: 0 };
    }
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
      prefixLen === 0 ||
      prefixLen >= prevCount ||
      !matchesSoftPrefix(block.txIds, this.txOrder, this.txOrderHead)
    )
      return discard();

    // Eviction is synchronous. Any conflict discards the entire overlay,
    // so check the surviving spends directly instead of indexing the prefix.
    const end = this.txOrderHead + prefixLen;
    const consumed = new Set<string>();
    for (let i = this.txOrderHead; i < end; i++) {
      const rec = this.txOrder[i]!;
      this.softTxs.delete(rec.txIdHex);
      this.overlayBytes -= rec.txBytes;
      for (const ref of rec.spentHexes) {
        if (this.spent.delete(ref))
          this.overlayBytes -= SPENT_OUTREF_OVERHEAD_BYTES;
      }
      for (const ref of rec.producedHexes) {
        const row = this.produced.get(ref);
        if (row === undefined) consumed.add(ref);
        else this.deleteProducedRow(ref, row);
      }
    }
    for (const ref of block.spent) {
      if (this.spent.has(ref)) return discard();
    }

    // Remove intra-prefix spends. Every remaining consumed output must
    // now be live on chain and hidden by a spend in the soft suffix.
    for (let i = this.txOrderHead; consumed.size > 0 && i < end; i++) {
      for (const ref of this.txOrder[i]!.spentHexes) consumed.delete(ref);
    }
    if (consumed.size > 0) {
      if (!landedOutputsCover(block.producedOutRefs, consumed))
        return discard();
      const before = this.spent.size;
      for (const ref of consumed) this.spent.add(ref);
      this.overlayBytes +=
        (this.spent.size - before) * SPENT_OUTREF_OVERHEAD_BYTES;
    }

    if (end * 2 >= this.txOrder.length) {
      this.txOrder = this.txOrder.slice(end);
      this.txOrderHead = 0;
    } else {
      this.txOrder.fill(undefined, this.txOrderHead, end);
      this.txOrderHead = end;
    }
    this.parentHeaderHash = block.headerHash;
    this.lastSeq = 0n;
    this.overlayBytes = Math.max(0, this.overlayBytes);
    this.partialRebases += 1;
    this.emitMetrics();
    return {
      action: "rebased_partial",
      evictedTxs: prefixLen,
      remainingTxs: this.softTxs.size,
    };
  }

  /** Invalidates overlay if the scheduled active operator rotated. */
  onOperatorShiftChanged(activeOperatorKey: string | undefined): void {
    const normalized = activeOperatorKey?.toLowerCase();
    if (this.operatorKey !== undefined && this.operatorKey !== normalized) {
      this.clear();
    }
  }

  /** Verifies and atomically applies a signed `SoftFeedBatch` in memory. */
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
    if (
      this.parentHeaderHash === batchParent &&
      this.operatorKey === signerKeyHash &&
      batch.seq <= this.lastSeq
    ) {
      return this.reject("non_monotonic_seq");
    }

    const decodedTxs = decodeSoftFeedBatchTxs(batch, this.addressTextCache);
    if (decodedTxs === null) {
      return this.reject("invalid_tx_delta");
    }

    const resetting =
      this.parentHeaderHash !== batchParent ||
      this.operatorKey !== signerKeyHash;
    const capacityReject = checkSoftOverlayCapacity({
      decodedTxs,
      resetting,
      currentTxs: this.softTxs.size,
      currentBytes: this.overlayBytes,
      produced: this.produced,
      spent: this.spent,
      maxSoftTxs: this.maxSoftTxs,
      maxSoftOutputs: this.maxSoftOutputs,
      maxSoftBytes: this.maxSoftBytes,
    });
    if (capacityReject !== null) {
      return this.reject(capacityReject);
    }

    if (resetting) {
      this.clear();
      this.parentHeaderHash = batchParent;
      this.operatorKey = signerKeyHash;
    }

    for (const tx of decodedTxs) {
      for (const refHex of tx.spentHexes) {
        const prevProduced = this.produced.get(refHex);
        if (prevProduced !== undefined) {
          this.deleteProducedRow(refHex, prevProduced);
        } else if (!this.spent.has(refHex)) {
          this.spent.add(refHex);
          this.overlayBytes += SPENT_OUTREF_OVERHEAD_BYTES;
        }
      }
      for (let i = 0; i < tx.producedRows.length; i += 1) {
        const row = tx.producedRows[i]!;
        const refHex = tx.producedHexes[i]!;
        if (this.spent.delete(refHex)) {
          this.overlayBytes -= SPENT_OUTREF_OVERHEAD_BYTES;
        }
        const prevRow = this.produced.get(refHex);
        if (prevRow !== undefined) {
          this.deleteProducedRow(refHex, prevRow);
        }
        this.produced.set(refHex, row);
        this.overlayBytes += producedRowBytes(row);
        let addrMap = this.producedByAddress.get(row.address);
        if (addrMap === undefined) {
          addrMap = new Map<string, LiveUtxoRow>();
          this.producedByAddress.set(row.address, addrMap);
        }
        addrMap.set(refHex, row);
      }
      if (!this.softTxs.has(tx.txIdHex)) {
        this.softTxs.set(tx.txIdHex, tx.txCbor);
        this.overlayBytes += tx.txBytes;
        this.txOrder.push({
          txIdHex: tx.txIdHex,
          spentHexes: tx.spentHexes,
          producedHexes: tx.producedHexes,
          txBytes: tx.txBytes,
        });
      }
    }

    this.lastSeq = batch.seq;
    this.acceptedBatches += 1;
    this.appliedTxsTotal += decodedTxs.length;
    this.lastLagMs = Math.max(0, this.nowMs() - Number(batch.publishedAtMs));
    this.emitMetrics();
    return { accepted: true, appliedTxs: decodedTxs.length, seq: batch.seq };
  }

  private deleteProducedRow(refHex: string, row: LiveUtxoRow): void {
    this.produced.delete(refHex);
    this.overlayBytes -= producedRowBytes(row);
    const addrMap = this.producedByAddress.get(row.address);
    addrMap?.delete(refHex);
    if (addrMap !== undefined && addrMap.size === 0) {
      this.producedByAddress.delete(row.address);
    }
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

  isSpent(outRefHex: string): boolean {
    return this.spent.has(outRefHex);
  }

  getProduced(outRefHex: string): LiveUtxoRow | undefined {
    return this.produced.get(outRefHex);
  }

  getSoftTx(txIdHex: string): SoftTxEntry | undefined {
    const txCbor = this.softTxs.get(txIdHex);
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
    const addrProduced = this.producedByAddress.get(address);
    if (addrProduced === undefined || addrProduced.size === 0) {
      const filtered =
        this.spent.size === 0
          ? baseRows
          : baseRows.filter(
              (row) => !this.spent.has(row.outref.toString("hex")),
            );
      return filtered.slice(0, options.limit + 1);
    }
    const merged = new Map<string, LiveUtxoRow>();
    for (const row of baseRows) {
      const hex = row.outref.toString("hex");
      if (!this.spent.has(hex)) merged.set(hex, row);
    }
    for (const [hex, row] of addrProduced) {
      if (
        options.cursor !== undefined &&
        Buffer.compare(row.outref, options.cursor) <= 0
      ) {
        continue;
      }
      if (options.excludeOutRefs?.has(hex) === true) continue;
      merged.set(hex, row);
    }
    return [...merged.values()]
      .sort((a, b) => Buffer.compare(a.outref, b.outref))
      .slice(0, options.limit + 1);
  }
}
