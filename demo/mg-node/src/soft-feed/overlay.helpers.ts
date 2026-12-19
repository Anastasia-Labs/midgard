import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
} from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-core/da-blob";
import type { SoftFeedBatch } from "@al-ft/midgard-core/soft-feed";

import type { LiveUtxoRow } from "../projection/schema.js";

export type SoftFeedRejectReason =
  | "invalid_signature_or_deployment"
  | "not_active_operator"
  | "parent_header_mismatch"
  | "non_monotonic_seq"
  | "sequence_gap"
  | "invalid_tx_delta"
  | "overlay_capacity_exceeded"
  | "overlay_memory_budget_exceeded";

// One full commit in flight plus the next one accumulating during landing.
export const DEFAULT_MAX_SOFT_TXS =
  2 * MAX_COMMIT_BLOCKS * MIDGARD_CONSENSUS_LIMITS.maxL2TransactionCount;
export const DEFAULT_MAX_SOFT_OUTPUTS = 3 * DEFAULT_MAX_SOFT_TXS;
export const DEFAULT_MAX_SOFT_BYTES = 2_048 * DEFAULT_MAX_SOFT_TXS;

/**
 * A gossiped head or batch is dropped when the operator signed it more than
 * this long before, or this far after, the local clock: the same bounds the
 * OP Stack applies to gossiped unsafe blocks. Replayed batches are exempt.
 */
export const SOFT_FEED_GOSSIP_MAX_AGE_MS = 60_000;
export const SOFT_FEED_GOSSIP_MAX_FUTURE_MS = 5_000;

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

/** What `/readyz` and the soft-head response header report. */
export type SoftHeadStatus = Readonly<{
  parentHeaderHash?: string;
  seq: string;
  /** Holds every batch a signed live head has announced. */
  current: boolean;
  /** Since the last signed live head arrived, by the local clock. */
  headAgeMs: number | null;
  stalled?: SoftFeedRejectReason;
}>;

/** `current`, `behind` or `none`, then the age of the last live head. */
export const formatSoftHeadHeader = (status: SoftHeadStatus): string =>
  (status.parentHeaderHash === undefined
    ? "none"
    : status.current
      ? "current"
      : "behind") +
  (status.headAgeMs === null ? "" : `; age-ms=${status.headAgeMs.toString()}`);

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

export type DecodedTxDelta = Readonly<{
  txId: Buffer;
  txCbor: Buffer;
  spent: readonly Buffer[];
  producedRows: readonly LiveUtxoRow[];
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
      for (const ref of tx.spentOutRefs) decodeMidgardSpendInputItem(ref);
      const producedRows: LiveUtxoRow[] = [];
      for (const out of tx.producedOutputs) {
        decodeMidgardSpendInputItem(out.outRef);
        const decodedOut = decodeMidgardTxOutput(out.outputCbor);
        producedRows.push({
          outref: out.outRef,
          address: encodeAddressCached(addressCache, decodedOut.address),
          outputCbor: out.outputCbor,
        });
      }
      decodedTxs.push({
        txId: tx.txId,
        txCbor: tx.txCbor,
        spent: tx.spentOutRefs,
        producedRows,
        txBytes: softTxRecordBytes(
          tx.txCbor,
          tx.spentOutRefs.length,
          producedRows.length,
        ),
      });
    }
    return decodedTxs;
  } catch {
    return null;
  }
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

/** The sync worker transfers an array. Index only the cross-boundary spends. */
export const landedOutputsCover = (
  outputs: LandedBlockRebaseInput["producedOutRefs"],
  refs: Set<string>,
): boolean => {
  if ("has" in outputs) {
    for (const ref of refs) if (!outputs.has(ref)) return false;
    return true;
  }
  for (const output of outputs) {
    if (refs.delete(output) && refs.size === 0) return true;
  }
  return refs.size === 0;
};
