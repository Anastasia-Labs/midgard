/**
 * The node's landed state queue, read from the `node_l1_state_queue_outputs`
 * and `node_l1_state_queue_health` D-t projections at a follower view.
 *
 * - Hot-path readers (`readStateQueueBoundaryIn`,
 *   `readStateQueueCommitPacingIn`, `readStateQueueHeaderOutRefIn`,
 *   `readStateQueuePageIn`, `retainedQueueLedgerRootsIn`) run in O(1) /
 *   O(pageSize) using partial indexes without touching `l1_outputs` for
 *   non-boundary nodes and without re-decoding CBOR or re-hashing headers.
 * - Full-walk reads (`landedStateQueueIn`) and lightweight outline reads
 *   (`readStateQueueOutlineIn`) walk pre-decoded projection rows and hydrate
 *   only the UTxOs the caller needs.
 * - Callers run every reader inside a snapshot transaction
 *   (`store.transaction("read", ...)` or `inFollowerSnapshot`), so multi-query
 *   reads cannot observe torn state across concurrent blocks or rewinds.
 */
import {
  type Dialect,
  type LinkedQueueEntry,
  type LinkedQueueUnhealthyReason,
  type SqlTx,
  type StoredOutput,
  type View,
  walkLinkedQueue,
} from "@al-ft/midgard-l1-follower";
import { toLucidUtxo } from "@al-ft/midgard-l1-follower/provider";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data } from "@lucid-evolution/lucid";

import type { StateQueueProjectionConfig } from "./config.js";
import {
  asBuffer,
  type ConfirmedMmrLeafRow,
  hydrateProjectedRowsIn,
  type LandedStateQueue,
  type LandedStateQueueElement,
  type LandedStateQueueRefusal,
  outRefText,
  parseProjectedRow,
  PROJECTED_COLUMNS,
  readHealthRowIn,
  resolveViewIn,
} from "./landed.core.js";
import {
  CONFIRMED_MMR_LEAVES_TABLE,
  CONFIRMED_MMR_PEAKS_TABLE,
  STATE_QUEUE_OUTPUTS_TABLE,
} from "./schema.js";

export {
  type ConfirmedMmrLeafRow,
  type LandedStateQueue,
  type LandedStateQueueBoundary,
  type LandedStateQueueBoundaryRead,
  type LandedStateQueueElement,
  landedStateQueueIn,
  type LandedStateQueueOutline,
  type LandedStateQueueOutlineNode,
  type LandedStateQueueOutlineRead,
  type LandedStateQueueRead,
  type LandedStateQueueRefusal,
  readStateQueueNodeDatumIn,
  stateQueueHistoryIn,
  type StateQueueHistoryRead,
  type StateQueuePageRead,
} from "./landed.core.js";
export {
  readStateQueueBoundaryIn,
  readStateQueueCommitPacingIn,
  readStateQueueHeaderOutRefIn,
  readStateQueueOutlineIn,
  readStateQueuePageIn,
  retainedQueueLedgerRootsIn,
  type StateQueueCommitPacingRead,
  type StateQueueHeaderOutRefRead,
} from "./landed.projection-reads.js";

type Entry = LinkedQueueEntry &
  Readonly<{ landed: LandedStateQueueElement | null }>;

/** One live output at the queue address as a walk entry, or null if it is not a queue output. */
const entryOf = (
  stored: StoredOutput,
  config: StateQueueProjectionConfig,
): Entry | null => {
  const decoded = SDKStateQueue.decodeStateQueueOutput(
    stored.output,
    config.policyId,
  );
  if (decoded === null) return null;
  const id = outRefText(stored.outRef.txHash, stored.outRef.index);
  if (
    decoded.kind === "invalid" ||
    decoded.datum === null ||
    decoded.assetName === null
  )
    return { id, kind: "invalid", key: null, next: null, landed: null };
  const landed: LandedStateQueueElement = {
    outRef: id,
    element: {
      utxo: toLucidUtxo(stored.outRef, stored.output),
      datum: SDK.linkedListDatumToNodeView(decoded.datum, decoded.assetName),
      assetName: decoded.assetName,
    },
    headerHash: decoded.headerHash ?? "",
    endTimeMs: decoded.endTimeMs ?? 0n,
    blockTimeMs: decoded.blockTimeMs,
    daStatus: decoded.daStatus,
    problems: decoded.problems,
    created: stored.created,
  };
  return {
    id,
    kind: decoded.kind,
    key: decoded.nodeKey,
    next: decoded.nextKey,
    landed,
  };
};

/** The landed queue from the live outputs at `view`. A pure function. */
export const walkLandedStateQueue = (
  view: View,
  live: readonly StoredOutput[],
  config: StateQueueProjectionConfig,
): LandedStateQueue => {
  const address = Buffer.from(config.address, "hex");
  const entries = live
    .filter((stored) => stored.output.address.equals(address))
    .flatMap((stored) => {
      const entry = entryOf(stored, config);
      return entry === null ? [] : [entry];
    });
  const walk = walkLinkedQueue(entries);
  return {
    view,
    healthy: walk.healthy,
    reason: walk.reason,
    detail: walk.detail,
    root: walk.root?.landed ?? null,
    nodes: walk.nodes.flatMap((entry) =>
      entry.landed === null ? [] : [entry.landed],
    ),
    strays: walk.strays,
    policyOutputCount: entries.length,
  };
};

/** Whether a landed block node carries a completed fraud proof (or undecodable datum). */
export const stateQueueElementHasProvenFraud = (
  element: LandedStateQueueElement,
): boolean => {
  if (element.blockTimeMs === null) return false;
  try {
    return (
      Data.castFrom(element.element.datum.data, SDK.StateQueueNode)
        .proven_fraud !== null
    );
  } catch {
    return true;
  }
};

/** Where a stored output entered the facts: its block's slot, or its seed's. */
export const enteredSlot = (stored: StoredOutput): number =>
  stored.created?.slot ?? stored.seedSlot ?? 0;

/** A stored output as a queue element, or null if it is not a well-formed one. */
export const queueElementOf = (
  stored: StoredOutput,
  config: StateQueueProjectionConfig,
): LandedStateQueueElement | null =>
  stored.output.address.equals(Buffer.from(config.address, "hex"))
    ? (entryOf(stored, config)?.landed ?? null)
    : null;

/** The elements root first, in list order (the root is absent only when unhealthy). */
export const landedElements = (
  queue: LandedStateQueue,
): readonly LandedStateQueueElement[] =>
  queue.root === null ? queue.nodes : [queue.root, ...queue.nodes];

/** The tail: the last node, or the root of an empty queue. */
export const landedTail = (
  queue: Pick<LandedStateQueue, "root" | "nodes">,
): LandedStateQueueElement | null => queue.nodes.at(-1) ?? queue.root;

/** A one-line health summary for logs and refusals. */
export const formatLandedStateQueue = (
  queue: Readonly<{
    view: View;
    healthy: boolean;
    reason: LinkedQueueUnhealthyReason | null;
    detail: string | null;
    policyOutputCount: number;
    blockCount?: number;
    nodes?: readonly unknown[];
  }>,
): string =>
  [
    `view=${queue.view.generation.toString()}:${queue.view.point.slot.toString()}`,
    `policy_outputs=${queue.policyOutputCount.toString()}`,
    `nodes=${(queue.blockCount ?? queue.nodes?.length ?? 0).toString()}`,
    `healthy=${String(queue.healthy)}`,
    ...(queue.reason === null
      ? []
      : [`reason=${queue.reason}`, `detail=${queue.detail ?? ""}`]),
  ].join(",");

const parseConfirmedMmrLeafRow = (
  row: Record<string, unknown>,
): ConfirmedMmrLeafRow => ({
  leafIndex: Number(row.leaf_index),
  headerHash: asBuffer(row.header_hash).toString("hex"),
  withdrawalsRoot: row.withdrawals_root as string,
  forcedTransactionsRoot: row.forced_transactions_root as string,
  fromSlot: Number(row.from_slot),
});

/**
 * Reads all confirmed MMR leaves in canonical ascending `leaf_index` order
 * inside a snapshot transaction.
 */
export const readConfirmedMmrLeavesIn = async (
  tx: SqlTx,
): Promise<readonly ConfirmedMmrLeafRow[]> => {
  const rows = await tx.query(
    `SELECT leaf_index, header_hash, withdrawals_root, forced_transactions_root, from_slot
     FROM ${CONFIRMED_MMR_LEAVES_TABLE}
     ORDER BY leaf_index ASC`,
    [],
  );
  return rows.map(parseConfirmedMmrLeafRow);
};

/**
 * Indexed point lookup of a confirmed MMR leaf by `headerHashHex` inside a
 * snapshot transaction.
 */
export const readConfirmedMmrLeafByHeaderIn = async (
  tx: SqlTx,
  headerHashHex: string,
): Promise<ConfirmedMmrLeafRow | undefined> => {
  const rows = await tx.query(
    `SELECT leaf_index, header_hash, withdrawals_root, forced_transactions_root, from_slot
     FROM ${CONFIRMED_MMR_LEAVES_TABLE}
     WHERE header_hash = ?
     LIMIT 1`,
    [Buffer.from(headerHashHex, "hex")],
  );
  return rows.length === 0 ? undefined : parseConfirmedMmrLeafRow(rows[0]!);
};

/**
 * Reads the current live confirmed MMR peaks ($\le 64$ rows) in ascending
 * `peak_height` (LSB-first) order inside a snapshot transaction.
 */
export const readConfirmedMmrPeaksIn = async (
  tx: SqlTx,
): Promise<SDK.MmrPeakState> => {
  const rows = await tx.query(
    `SELECT peak_height, peak_hash
     FROM ${CONFIRMED_MMR_PEAKS_TABLE}
     WHERE to_slot IS NULL
     ORDER BY peak_height ASC`,
    [],
  );
  let eventBlocksCount = 0n;
  const peaks: string[] = [];
  for (const row of rows) {
    const height = Number(row.peak_height);
    eventBlocksCount |= 1n << BigInt(height);
    peaks.push(row.peak_hash as string);
  }
  return { eventBlocksCount, peaks };
};

export type StateQueueInspectSummaryRead =
  | Readonly<{
      kind: "ok";
      view: View;
      healthy: boolean;
      rootLovelace: bigint;
      totalNodes: number;
      unmergedBlockCount: number;
      challengedBlockCount: number;
      fraudulentBlockCount: number;
    }>
  | LandedStateQueueRefusal;

/**
 * O(1) indexed inspection summary over `node_l1_state_queue_health` and
 * `node_l1_state_queue_outputs`, avoiding full L1 `utxosAt(stateQueueAddress)`
 * scans even with 30,000+ unmerged blocks.
 */
export const readStateQueueInspectSummaryIn = async (
  tx: SqlTx,
  dialect: Dialect,
): Promise<StateQueueInspectSummaryRead> => {
  const resolved = await resolveViewIn(tx, dialect);
  if (resolved.kind !== "ok") return resolved;
  const { view } = resolved;
  const health = await readHealthRowIn(tx, dialect, true, view.point.slot);
  const rootRows = await tx.query(
    `SELECT ${PROJECTED_COLUMNS}
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE to_slot IS NULL AND kind = 'root'
     LIMIT 1`,
    [],
  );
  const challengedRows = await tx.query(
    `SELECT COUNT(*) AS count
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE to_slot IS NULL AND kind = 'node' AND da_status LIKE 'Challenged:%'`,
    [],
  );
  const fraudulentRows = await tx.query(
    `SELECT COUNT(*) AS count
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE to_slot IS NULL AND kind = 'node' AND proven_fraud IS NOT NULL`,
    [],
  );
  let rootLovelace = 0n;
  let hasRoot = false;
  if (rootRows[0] !== undefined) {
    const parsedRoot = parseProjectedRow(rootRows[0]);
    const hydrated = await hydrateProjectedRowsIn(tx, dialect, [parsedRoot]);
    const rootElement = hydrated.get(parsedRoot.outRef);
    if (rootElement !== undefined) {
      hasRoot = true;
      rootLovelace = rootElement.element.utxo.assets.lovelace ?? 0n;
    }
  }
  const unmergedBlockCount = health.blockCount;
  const totalNodes = hasRoot ? 1 + unmergedBlockCount : unmergedBlockCount;
  return {
    kind: "ok",
    view,
    healthy: health.healthy,
    rootLovelace,
    totalNodes,
    unmergedBlockCount,
    challengedBlockCount: Number(challengedRows[0]?.count ?? 0),
    fraudulentBlockCount: Number(fraudulentRows[0]?.count ?? 0),
  };
};
