import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
} from "@al-ft/midgard-core/codec";
import {
  type SoftFeedBatch,
  verifySoftFeedBatch,
} from "@al-ft/midgard-core/soft-feed";

import type { LiveUtxoRow } from "../projection/schema.js";

export type SoftFeedRejectReason =
  | "invalid_signature_or_deployment"
  | "not_active_operator"
  | "parent_header_mismatch"
  | "non_monotonic_seq"
  | "invalid_tx_delta"
  | "overlay_capacity_exceeded";

export const DEFAULT_MAX_SOFT_TXS = 10_000;
export const DEFAULT_MAX_SOFT_OUTPUTS = 50_000;

export type MgNodeSoftOverlayOptions = Readonly<{
  maxSoftTxs?: number;
  maxSoftOutputs?: number;
}>;

export type SoftFeedApplyResult =
  | Readonly<{ accepted: true; appliedTxs: number; seq: bigint }>
  | Readonly<{ accepted: false; reason: SoftFeedRejectReason }>;

export type SoftTxEntry = Readonly<{
  txId: Buffer;
  txCbor: Buffer;
  parentHeaderHash: string;
  operatorKey: string;
  seq: bigint;
}>;

export type SoftOverlayContext = Readonly<{
  hubOraclePolicyId: string;
  landedTipHeaderHash: string | undefined;
  activeOperatorKey: string | undefined;
}>;

/**
 * Strictly ephemeral in-memory soft-confirmation overlay for `mg-node`
 * (`--soft-feed`). Never persisted to disk, never consumed by `mg-challenger`.
 * Automatically discards on L1 block landing, L1 reorg, or operator shift rotation.
 */
export class MgNodeSoftOverlay {
  private readonly maxSoftTxs: number;
  private readonly maxSoftOutputs: number;
  private parentHeaderHash: string | undefined;
  private operatorKey: string | undefined;
  private lastSeq = 0n;
  private readonly spent = new Set<string>();
  private readonly produced = new Map<string, LiveUtxoRow>();
  private readonly producedByAddress = new Map<
    string,
    Map<string, LiveUtxoRow>
  >();
  private readonly softTxs = new Map<string, SoftTxEntry>();

  constructor(options: MgNodeSoftOverlayOptions = {}) {
    this.maxSoftTxs = Math.max(1, options.maxSoftTxs ?? DEFAULT_MAX_SOFT_TXS);
    this.maxSoftOutputs = Math.max(
      1,
      options.maxSoftOutputs ?? DEFAULT_MAX_SOFT_OUTPUTS,
    );
  }

  get active(): boolean {
    return this.softTxs.size > 0;
  }

  get spentOutRefs(): ReadonlySet<string> {
    return this.spent;
  }

  get state(): Readonly<{
    parentHeaderHash: string | undefined;
    operatorKey: string | undefined;
    lastSeq: bigint;
    txCount: number;
    spentCount: number;
    producedCount: number;
  }> {
    return {
      parentHeaderHash: this.parentHeaderHash,
      operatorKey: this.operatorKey,
      lastSeq: this.lastSeq,
      txCount: this.softTxs.size,
      spentCount: this.spent.size,
      producedCount: this.produced.size,
    };
  }

  /** Discards all ephemeral soft state (called on L1 landing, reorg, or operator shift). */
  clear(): void {
    this.parentHeaderHash = undefined;
    this.operatorKey = undefined;
    this.lastSeq = 0n;
    this.spent.clear();
    this.produced.clear();
    this.producedByAddress.clear();
    this.softTxs.clear();
  }

  /** Invalidates overlay if the landed tip changed (new block or reorg). */
  onLandedTipChanged(newTipHeaderHash: string | undefined): void {
    if (
      this.parentHeaderHash !== undefined &&
      this.parentHeaderHash !== newTipHeaderHash
    ) {
      this.clear();
    }
  }

  /** Invalidates overlay if the scheduled active operator rotated. */
  onOperatorShiftChanged(activeOperatorKey: string | undefined): void {
    const normalized = activeOperatorKey?.toLowerCase();
    if (this.operatorKey !== undefined && this.operatorKey !== normalized) {
      this.clear();
    }
  }

  /**
   * Verifies and atomically applies a signed `SoftFeedBatch` in memory.
   * Rejects batches with invalid signature/deployment, non-scheduled signer,
   * mismatched `parentHeaderHash`, non-monotonic `seq`, or malformed output CBOR.
   */
  applyBatch(
    batch: SoftFeedBatch,
    ctx: SoftOverlayContext,
  ): SoftFeedApplyResult {
    const signerKeyHash = verifySoftFeedBatch(batch, ctx.hubOraclePolicyId);
    if (signerKeyHash === null) {
      return { accepted: false, reason: "invalid_signature_or_deployment" };
    }
    const activeOp = ctx.activeOperatorKey?.toLowerCase();
    if (activeOp === undefined || signerKeyHash !== activeOp) {
      return { accepted: false, reason: "not_active_operator" };
    }
    const batchParent = batch.parentHeaderHash.toString("hex");
    if (
      ctx.landedTipHeaderHash === undefined ||
      batchParent !== ctx.landedTipHeaderHash
    ) {
      return { accepted: false, reason: "parent_header_mismatch" };
    }
    if (
      this.parentHeaderHash === batchParent &&
      this.operatorKey === signerKeyHash &&
      batch.seq <= this.lastSeq
    ) {
      return { accepted: false, reason: "non_monotonic_seq" };
    }

    // Decode all outputs before mutating state so malformed batches are atomic no-ops.
    const decodedTxs: {
      readonly txIdHex: string;
      readonly txId: Buffer;
      readonly txCbor: Buffer;
      readonly spentHexes: readonly string[];
      readonly producedRows: readonly LiveUtxoRow[];
    }[] = [];
    try {
      for (const tx of batch.txs) {
        const spentHexes = tx.spentOutRefs.map((ref) => {
          decodeMidgardSpendInputItem(ref);
          return ref.toString("hex");
        });
        const producedRows: LiveUtxoRow[] = tx.producedOutputs.map((out) => {
          const input = decodeMidgardSpendInputItem(out.outRef);
          const decodedOut = decodeMidgardTxOutput(out.outputCbor);
          return {
            outref: out.outRef,
            address: encodeMidgardAddressText(decodedOut.address),
            txId: Buffer.from(input.txId),
            outputCbor: out.outputCbor,
            sourceEventId: null,
          };
        });
        decodedTxs.push({
          txIdHex: tx.txId.toString("hex"),
          txId: tx.txId,
          txCbor: tx.txCbor,
          spentHexes,
          producedRows,
        });
      }
    } catch {
      return { accepted: false, reason: "invalid_tx_delta" };
    }

    const resetting =
      this.parentHeaderHash !== batchParent ||
      this.operatorKey !== signerKeyHash;
    const baseTxCount = resetting ? 0 : this.softTxs.size;
    const baseOutputCount = resetting ? 0 : this.produced.size;
    let addedOutputs = 0;
    for (const tx of decodedTxs) addedOutputs += tx.producedRows.length;
    if (
      baseTxCount + decodedTxs.length > this.maxSoftTxs ||
      baseOutputCount + addedOutputs > this.maxSoftOutputs
    ) {
      return { accepted: false, reason: "overlay_capacity_exceeded" };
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
          this.produced.delete(refHex);
          const addrMap = this.producedByAddress.get(prevProduced.address);
          addrMap?.delete(refHex);
          if (addrMap !== undefined && addrMap.size === 0) {
            this.producedByAddress.delete(prevProduced.address);
          }
        } else {
          this.spent.add(refHex);
        }
      }
      for (const row of tx.producedRows) {
        const refHex = row.outref.toString("hex");
        this.spent.delete(refHex);
        this.produced.set(refHex, row);
        let addrMap = this.producedByAddress.get(row.address);
        if (addrMap === undefined) {
          addrMap = new Map<string, LiveUtxoRow>();
          this.producedByAddress.set(row.address, addrMap);
        }
        addrMap.set(refHex, row);
      }
      this.softTxs.set(tx.txIdHex, {
        txId: tx.txId,
        txCbor: tx.txCbor,
        parentHeaderHash: batchParent,
        operatorKey: signerKeyHash,
        seq: batch.seq,
      });
    }

    this.lastSeq = batch.seq;
    return { accepted: true, appliedTxs: decodedTxs.length, seq: batch.seq };
  }

  isSpent(outRefHex: string): boolean {
    return this.spent.has(outRefHex);
  }

  getProduced(outRefHex: string): LiveUtxoRow | undefined {
    return this.produced.get(outRefHex);
  }

  getSoftTx(txIdHex: string): SoftTxEntry | undefined {
    return this.softTxs.get(txIdHex);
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
    const merged = new Map<string, LiveUtxoRow>();
    for (const row of baseRows) {
      const hex = row.outref.toString("hex");
      if (!this.spent.has(hex)) merged.set(hex, row);
    }
    const addrProduced = this.producedByAddress.get(address);
    if (addrProduced !== undefined) {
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
    }
    return [...merged.values()]
      .sort((a, b) => Buffer.compare(a.outref, b.outref))
      .slice(0, options.limit + 1);
  }

  /** Overlays soft deltas onto outref batch reads (or `/tx/evaluate` state reads). */
  overlayOutRefs(
    requestedOutRefs: readonly Buffer[],
    baseByOutRef: ReadonlyMap<string, Buffer>,
    excludeOutRefs?: ReadonlySet<string>,
  ): readonly { readonly outref: Buffer; readonly output: Buffer }[] {
    const rows: { readonly outref: Buffer; readonly output: Buffer }[] = [];
    for (const outref of requestedOutRefs) {
      const hex = outref.toString("hex");
      if (excludeOutRefs?.has(hex) === true) continue;
      if (this.spent.has(hex)) continue;
      const softOut = this.produced.get(hex);
      if (softOut !== undefined) {
        rows.push({ outref, output: softOut.outputCbor });
        continue;
      }
      const baseOut = baseByOutRef.get(hex);
      if (baseOut !== undefined) rows.push({ outref, output: baseOut });
    }
    return rows;
  }
}
