import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
} from "@al-ft/midgard-core/codec";
import type { SoftFeedBatch } from "@al-ft/midgard-core/soft-feed";

import type { LiveUtxoRow } from "../projection/schema.js";

export type SoftFeedRejectReason =
  | "invalid_signature_or_deployment"
  | "not_active_operator"
  | "parent_header_mismatch"
  | "non_monotonic_seq"
  | "invalid_tx_delta"
  | "overlay_capacity_exceeded"
  | "overlay_memory_budget_exceeded";

/** Sized for 60 s Cardano L1 slot gaps at 5,000+ TPS (300k–400k unconfirmed txs). */
export const DEFAULT_MAX_SOFT_TXS = 400_000;
export const DEFAULT_MAX_SOFT_OUTPUTS = 1_200_000;
/** Default memory budget (512 MiB) bounding retained ephemeral soft state. */
export const DEFAULT_MAX_SOFT_BYTES = 512 * 1024 * 1024;

export const SPENT_OUTREF_OVERHEAD_BYTES = 96;
const PRODUCED_ENTRY_OVERHEAD_BYTES = 128;
const SOFT_TX_ENTRY_OVERHEAD_BYTES = 128;
const TX_ORDER_REF_OVERHEAD_BYTES = 32;
const ADDRESS_TEXT_CACHE_MAX = 8_192;

export type MgNodeSoftOverlayOptions = Readonly<{
  maxSoftTxs?: number;
  maxSoftOutputs?: number;
  maxSoftBytes?: number;
  nowMs?: () => number;
  onMetrics?: (stats: SoftOverlayStats) => void;
}>;

export type SoftFeedApplyResult =
  | Readonly<{ accepted: true; appliedTxs: number; seq: bigint }>
  | Readonly<{ accepted: false; reason: SoftFeedRejectReason }>;

export type SoftTxEntry = Readonly<{
  txCbor: Buffer;
  parentHeaderHash: string;
}>;

export type SoftOverlayContext = Readonly<{
  hubOraclePolicyId: string;
  landedTipHeaderHash: string | undefined;
  activeOperatorKey: string | undefined;
}>;

export type LandedBlockRebaseInput = Readonly<{
  headerHash: string;
  prevHeaderHash: string;
  txIds: readonly string[];
  spent: readonly string[];
  producedOutRefs:
    | ReadonlyMap<string, unknown>
    | ReadonlySet<string>
    | readonly string[];
}>;

export type SoftOverlayRebaseResult = Readonly<{
  action: "noop" | "cleared" | "rebased_partial";
  evictedTxs: number;
  remainingTxs: number;
}>;

export type SoftOverlayStats = Readonly<{
  overlayTxs: number;
  overlayOutputs: number;
  overlaySpentOutRefs: number;
  overlayBytes: number;
  maxSoftTxs: number;
  maxSoftOutputs: number;
  maxSoftBytes: number;
  acceptedBatches: number;
  appliedTxsTotal: number;
  droppedBatches: number;
  rejectedByReason: Readonly<Record<string, number>>;
  rebasedBlocks: number;
  partialRebases: number;
  clears: number;
  lastLagMs: number;
  lastSeq: bigint;
  parentHeaderHash: string | undefined;
}>;

export type OrderedSoftTxRecord = Readonly<{
  txIdHex: string;
  spentHexes: readonly string[];
  producedHexes: readonly string[];
  txBytes: number;
}>;

export type DecodedTxDelta = Readonly<{
  txIdHex: string;
  txCbor: Buffer;
  spentHexes: readonly string[];
  producedRows: readonly LiveUtxoRow[];
  producedHexes: readonly string[];
  txBytes: number;
}>;

export const producedRowBytes = (row: LiveUtxoRow): number =>
  PRODUCED_ENTRY_OVERHEAD_BYTES +
  row.outref.byteLength +
  row.outputCbor.byteLength +
  row.address.length;

export const softTxRecordBytes = (
  txCbor: Buffer,
  spentCount: number,
  producedCount: number,
): number =>
  SOFT_TX_ENTRY_OVERHEAD_BYTES +
  txCbor.byteLength +
  (spentCount + producedCount) * TX_ORDER_REF_OVERHEAD_BYTES;

const encodeAddressCached = (
  cache: Map<string, string>,
  addressBytes: Uint8Array,
): string => {
  const key = (
    Buffer.isBuffer(addressBytes)
      ? addressBytes
      : Buffer.from(
          addressBytes.buffer,
          addressBytes.byteOffset,
          addressBytes.byteLength,
        )
  ).toString("hex");
  const cached = cache.get(key);
  if (cached !== undefined) return cached;
  const text = encodeMidgardAddressText(addressBytes);
  if (cache.size >= ADDRESS_TEXT_CACHE_MAX) {
    const oldest = cache.keys().next().value;
    if (oldest !== undefined) cache.delete(oldest);
  }
  cache.set(key, text);
  return text;
};

export const decodeSoftFeedBatchTxs = (
  batch: SoftFeedBatch,
  addressCache: Map<string, string>,
): DecodedTxDelta[] | null => {
  const decodedTxs: DecodedTxDelta[] = [];
  try {
    for (const tx of batch.txs) {
      const spentHexes = tx.spentOutRefs.map((ref) => {
        decodeMidgardSpendInputItem(ref);
        return ref.toString("hex");
      });
      const producedRows: LiveUtxoRow[] = [];
      const producedHexes: string[] = [];
      for (const out of tx.producedOutputs) {
        decodeMidgardSpendInputItem(out.outRef);
        const decodedOut = decodeMidgardTxOutput(out.outputCbor);
        const refHex = out.outRef.toString("hex");
        producedHexes.push(refHex);
        producedRows.push({
          outref: out.outRef,
          address: encodeAddressCached(addressCache, decodedOut.address),
          outputCbor: out.outputCbor,
        });
      }
      decodedTxs.push({
        txIdHex: tx.txId.toString("hex"),
        txCbor: tx.txCbor,
        spentHexes,
        producedRows,
        producedHexes,
        txBytes: softTxRecordBytes(
          tx.txCbor,
          spentHexes.length,
          producedRows.length,
        ),
      });
    }
    return decodedTxs;
  } catch {
    return null;
  }
};

export const checkSoftOverlayCapacity = (
  input: Readonly<{
    decodedTxs: readonly DecodedTxDelta[];
    resetting: boolean;
    currentTxs: number;
    currentBytes: number;
    produced: ReadonlyMap<string, LiveUtxoRow>;
    spent: ReadonlySet<string>;
    maxSoftTxs: number;
    maxSoftOutputs: number;
    maxSoftBytes: number;
  }>,
): SoftFeedRejectReason | null => {
  const { decodedTxs, resetting } = input;
  const baseTxCount = resetting ? 0 : input.currentTxs;
  if (baseTxCount + decodedTxs.length > input.maxSoftTxs) {
    return "overlay_capacity_exceeded";
  }
  const baseOutputCount = resetting ? 0 : input.produced.size;
  const baseBytes = resetting ? 0 : input.currentBytes;
  let rawAddedOutputs = 0;
  let rawAddedBytes = 0;
  for (const tx of decodedTxs) {
    rawAddedOutputs += tx.producedRows.length;
    rawAddedBytes +=
      tx.txBytes + tx.spentHexes.length * SPENT_OUTREF_OVERHEAD_BYTES;
    for (const row of tx.producedRows) rawAddedBytes += producedRowBytes(row);
  }
  if (
    baseOutputCount + rawAddedOutputs <= input.maxSoftOutputs &&
    baseBytes + rawAddedBytes <= input.maxSoftBytes
  ) {
    return null;
  }
  // Near capacity: compute exact net deltas accounting for intra-overlay spends.
  let netOutputs = baseOutputCount;
  let netBytes = baseBytes;
  const batchProduced = new Map<string, number>();
  const freedExisting = new Set<string>();
  for (const tx of decodedTxs) {
    netBytes += tx.txBytes;
    for (const refHex of tx.spentHexes) {
      const intraBytes = batchProduced.get(refHex);
      if (intraBytes !== undefined) {
        batchProduced.delete(refHex);
        netOutputs -= 1;
        netBytes -= intraBytes;
      } else if (!resetting && !freedExisting.has(refHex)) {
        const prev = input.produced.get(refHex);
        if (prev !== undefined) {
          freedExisting.add(refHex);
          netOutputs -= 1;
          netBytes -= producedRowBytes(prev);
        } else if (!input.spent.has(refHex)) {
          netBytes += SPENT_OUTREF_OVERHEAD_BYTES;
        }
      } else {
        netBytes += SPENT_OUTREF_OVERHEAD_BYTES;
      }
    }
    for (let i = 0; i < tx.producedRows.length; i += 1) {
      const bytes = producedRowBytes(tx.producedRows[i]!);
      batchProduced.set(tx.producedHexes[i]!, bytes);
      netOutputs += 1;
      netBytes += bytes;
    }
  }
  if (netOutputs > input.maxSoftOutputs) return "overlay_capacity_exceeded";
  if (netBytes > input.maxSoftBytes) return "overlay_memory_budget_exceeded";
  return null;
};

export const formatSoftOverlayPrometheusMetrics = (
  s: SoftOverlayStats,
): string =>
  [
    `soft_feed_overlay_txs ${s.overlayTxs.toString()}`,
    `soft_feed_overlay_outputs ${s.overlayOutputs.toString()}`,
    `soft_feed_overlay_bytes ${s.overlayBytes.toString()}`,
    `soft_feed_dropped_batches_total ${s.droppedBatches.toString()}`,
    `soft_feed_lag_ms ${s.lastLagMs.toString()}`,
    "",
  ].join("\n");

/** A landed block can permute a prefix, but cannot skip or repeat a soft tx. */
export const matchesSoftPrefix = (
  ids: readonly string[],
  order: readonly (OrderedSoftTxRecord | undefined)[],
  head: number,
): boolean => {
  // The overlay records each tx id once. Ordered landings need no index.
  for (let i = 0; i < ids.length; i++) {
    if (ids[i] === order[head + i]!.txIdHex) continue;
    const remaining = new Set(ids.slice(i));
    for (let j = i; j < ids.length; j++) {
      if (!remaining.delete(order[head + j]!.txIdHex)) return false;
    }
    return true;
  }
  return true;
};

/** The sync worker transfers an array. Index only the cross-boundary spends. */
export const landedOutputsCover = (
  outputs: LandedBlockRebaseInput["producedOutRefs"],
  refs: ReadonlySet<string>,
): boolean => {
  if ("has" in outputs) {
    for (const ref of refs) if (!outputs.has(ref)) return false;
    return true;
  }
  const missing = new Set(refs);
  for (const output of outputs) {
    if (missing.delete(output) && missing.size === 0) return true;
  }
  return missing.size === 0;
};
