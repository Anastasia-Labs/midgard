/**
 * Core types, projection row helpers, and full-walk/history reads for the
 * `node_l1_state_queue_outputs` and `node_l1_state_queue_health` D-t
 * projections.
 */
import {
  type Dialect,
  type LinkedQueueUnhealthyReason,
  outputsIn,
  type OutRef,
  type SqlRow,
  type SqlTx,
  type SqlValue,
  type StoredOutput,
  tipIn,
  type View,
  walkLinkedQueue,
} from "@al-ft/midgard-l1-follower";
import { toLucidUtxo } from "@al-ft/midgard-l1-follower/provider";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data } from "@lucid-evolution/lucid";

import {
  STATE_QUEUE_HEALTH_TABLE,
  STATE_QUEUE_OUTPUTS_TABLE,
} from "./schema.js";

/** One merged event-bearing block leaf in the ConfirmedState bagged MMR. */
export type ConfirmedMmrLeafRow = Readonly<{
  leafIndex: number;
  headerHash: string;
  withdrawalsRoot: string;
  forcedTransactionsRoot: string;
  fromSlot: number;
}>;

/** One element of the landed queue: the root or a block node. */
export type LandedStateQueueElement = Readonly<{
  /** `<tx hash hex>#<index>`. */
  outRef: string;
  /** The element as the SDK's builders take it. */
  element: SDKStateQueue.StateQueueUTxO;
  /** A node: its header hash. The root: the confirmed header hash. */
  headerHash: string;
  /** A node: its header's end time. The root: the confirmed state's. */
  endTimeMs: bigint;
  /** A node's `block_time` (its commit time); null for the root. */
  blockTimeMs: bigint | null;
  /** A node's DA status identity; null for the root. */
  daStatus: string | null;
  /** A node's key and asset-name mismatches (it is still walked). */
  problems: readonly SDKStateQueue.StateQueueOutputProblem[];
  /** Where the output was created (null for a seeded row). */
  created: Readonly<{ slot: number; txIndex: number }> | null;
}>;

/** Lightweight projected node without hydrated UTxO or decoded CBOR datum. */
export type LandedStateQueueOutlineNode = Readonly<{
  outRef: string;
  txHash: Buffer;
  outputIndex: number;
  headerHash: string;
  endTimeMs: bigint;
  blockTimeMs: bigint | null;
  daStatus: string | null;
  created: Readonly<{ slot: number; txIndex: number }> | null;
}>;

export type LandedStateQueue = Readonly<{
  /** The follower view the queue is read at. */
  view: View;
  healthy: boolean;
  /** Null when healthy. */
  reason: LinkedQueueUnhealthyReason | null;
  detail: string | null;
  root: LandedStateQueueElement | null;
  /** The walk from the root, in list order (cut where an unhealthy walk failed). */
  nodes: readonly LandedStateQueueElement[];
  /** Live queue outputs the walk did not reach, by outref. */
  strays: readonly string[];
  /** Live outputs at the address carrying the queue policy. */
  policyOutputCount: number;
}>;

/**
 * O(1) boundary view of the landed state queue: health, counts, and at most
 * the three boundary elements (`root`, `head`, `tail`).
 */
export type LandedStateQueueBoundary = Readonly<{
  view: View;
  healthy: boolean;
  reason: LinkedQueueUnhealthyReason | null;
  detail: string | null;
  /** Blocks in the queue (the root excluded). */
  blockCount: number;
  /** Live outputs at the address carrying the queue policy. */
  policyOutputCount: number;
  root: LandedStateQueueElement | null;
  /** First block node after root (null when the queue has no nodes or is unhealthy). */
  head: LandedStateQueueElement | null;
  /** Last block node, or root when the queue has no nodes (null when unhealthy). */
  tail: LandedStateQueueElement | null;
  /** Whether any live node in the queue carries a completed fraud proof (`proven_fraud != null`). */
  hasProvenFraud: boolean;
}>;

/** Lightweight outline of a healthy landed queue (hydrated root, unhydrated nodes). */
export type LandedStateQueueOutline = Readonly<{
  view: View;
  healthy: boolean;
  reason: LinkedQueueUnhealthyReason | null;
  detail: string | null;
  policyOutputCount: number;
  root: LandedStateQueueElement | null;
  nodes: readonly LandedStateQueueOutlineNode[];
}>;

/** Why the landed queue cannot be read at a view. */
export type LandedStateQueueRefusal = Readonly<{
  kind:
    | "not_initialized"
    | "point_not_canonical"
    | "point_beyond_retention"
    | "view_moved";
  detail: string;
}>;

export type LandedStateQueueRead =
  | Readonly<{ kind: "ok"; queue: LandedStateQueue }>
  | LandedStateQueueRefusal;

export type LandedStateQueueBoundaryRead =
  | Readonly<{ kind: "ok"; queue: LandedStateQueueBoundary }>
  | LandedStateQueueRefusal;

export type LandedStateQueueOutlineRead =
  | Readonly<{ kind: "ok"; queue: LandedStateQueueOutline }>
  | LandedStateQueueRefusal;

export type StateQueuePageRead =
  | Readonly<{
      kind: "ok";
      view: View;
      healthy: boolean;
      reason: LinkedQueueUnhealthyReason | null;
      detail: string | null;
      headerCount: number;
      headers: readonly string[];
      hasMore: boolean;
      oldestBlock: LandedStateQueueElement | null;
    }>
  | Readonly<{ kind: "cursor_stale" }>
  | LandedStateQueueRefusal;

/** The queue's retained history at a view, or why it cannot be read. */
export type StateQueueHistoryRead =
  | Readonly<{ kind: "ok"; elements: readonly LandedStateQueueElement[] }>
  | LandedStateQueueRefusal;

export type ProjectedRow = Readonly<{
  txHash: Buffer;
  outputIndex: number;
  outRef: string;
  kind: "root" | "node" | "invalid";
  assetName: string | null;
  nodeKey: string | null;
  nextKey: string | null;
  headerHash: string;
  endTimeMs: bigint;
  blockTimeMs: bigint | null;
  daStatus: string | null;
  problems: readonly SDKStateQueue.StateQueueOutputProblem[];
  created: Readonly<{ slot: number; txIndex: number }> | null;
}>;

export const asBuffer = (value: unknown): Buffer =>
  Buffer.isBuffer(value) ? value : Buffer.from(value as Uint8Array);

export const asBigIntOrNull = (value: unknown): bigint | null =>
  value == null ? null : BigInt(value as string | number | bigint);

export const outRefText = (txHash: Buffer, index: number): string =>
  `${txHash.toString("hex")}#${index.toString()}`;

export const PROJECTED_COLUMNS =
  "tx_hash, output_index, kind, asset_name, node_key, next_key, header_hash, end_time_ms, block_time_ms, da_status, problems, created_tx_index, from_slot";

export const parseProjectedRow = (row: SqlRow): ProjectedRow => {
  const txHash = asBuffer(row.tx_hash);
  const outputIndex = Number(row.output_index);
  const fromSlot = Number(row.from_slot);
  const createdTxIndex =
    row.created_tx_index == null ? null : Number(row.created_tx_index);
  return {
    txHash,
    outputIndex,
    outRef: outRefText(txHash, outputIndex),
    kind: row.kind as "root" | "node" | "invalid",
    assetName: row.asset_name == null ? null : (row.asset_name as string),
    nodeKey: row.node_key == null ? null : (row.node_key as string),
    nextKey: row.next_key == null ? null : (row.next_key as string),
    headerHash:
      row.header_hash == null ? "" : asBuffer(row.header_hash).toString("hex"),
    endTimeMs: asBigIntOrNull(row.end_time_ms) ?? 0n,
    blockTimeMs: asBigIntOrNull(row.block_time_ms),
    daStatus: row.da_status == null ? null : (row.da_status as string),
    problems:
      row.problems == null
        ? []
        : (JSON.parse(
            row.problems as string,
          ) as SDKStateQueue.StateQueueOutputProblem[]),
    created:
      createdTxIndex === null
        ? null
        : { slot: fromSlot, txIndex: createdTxIndex },
  };
};

export const liveWhere = (
  atTip: boolean,
  slot: number,
): Readonly<{ sql: string; params: readonly SqlValue[] }> =>
  atTip
    ? { sql: "to_slot IS NULL", params: [] }
    : {
        sql: "from_slot <= ? AND (to_slot IS NULL OR to_slot > ?)",
        params: [slot, slot],
      };

export const resolveViewIn = async (
  tx: SqlTx,
  dialect: Dialect,
  at?: View,
): Promise<
  Readonly<{ kind: "ok"; view: View; atTip: boolean }> | LandedStateQueueRefusal
> => {
  const cursor = await tipIn(tx, dialect);
  if (cursor === null)
    return { kind: "not_initialized", detail: "the follower has no view yet" };
  const tipView: View = {
    generation: cursor.generation,
    point: cursor.point,
    height: cursor.height,
  };
  if (at === undefined) return { kind: "ok", view: tipView, atTip: true };
  if (
    cursor.point.slot === at.point.slot &&
    cursor.point.hash.equals(at.point.hash)
  ) {
    return { kind: "ok", view: at, atTip: true };
  }
  const canonical = await tx.query(
    "SELECT 1 AS one FROM l1_blocks WHERE slot = ? AND hash = ?",
    [at.point.slot, at.point.hash],
  );
  if (canonical.length === 0) {
    const notCanonical: LandedStateQueueRefusal = {
      kind: "point_not_canonical",
      detail: `${at.point.hash.toString("hex")} at slot ${at.point.slot.toString()} is not on the stored chain`,
    };
    if (at.point.slot >= cursor.prunedThroughSlot) return notCanonical;
    const kept = await tx.query(
      "SELECT 1 AS one FROM l1_blocks WHERE slot = ?",
      [at.point.slot],
    );
    return kept.length > 0
      ? notCanonical
      : {
          kind: "point_beyond_retention",
          detail: `slot ${at.point.slot.toString()} is below the oldest retained block (slot ${cursor.prunedThroughSlot.toString()})`,
        };
  }
  if (at.point.slot < cursor.prunedThroughSlot) {
    return {
      kind: "point_beyond_retention",
      detail: `slot ${at.point.slot.toString()} is below the oldest retained block (slot ${cursor.prunedThroughSlot.toString()})`,
    };
  }
  return { kind: "ok", view: at, atTip: false };
};

/**
 * Non-locking view validity check for `REPEATABLE READ READ ONLY` snapshot
 * transactions (where Postgres rejects `SELECT ... FOR SHARE`).
 */
export const snapshotViewValidIn = async (
  tx: SqlTx,
  dialect: Dialect,
  view: View,
): Promise<boolean> => {
  const row = (
    await tx.query(
      `SELECT (c.generation = ? OR EXISTS (
         SELECT 1 FROM l1_blocks b WHERE b.hash = ? AND b.slot = ?)) AS valid
       FROM l1_follower_cursor c`,
      [view.generation, view.point.hash, view.point.slot],
    )
  )[0];
  return row !== undefined && dialect.readBool(row.valid);
};

export const viewMoved = (view: View): LandedStateQueueRefusal => ({
  kind: "view_moved",
  detail: `the follower moved off generation ${view.generation.toString()} at slot ${view.point.slot.toString()}`,
});

const hydrateElement = (
  row: ProjectedRow,
  stored: StoredOutput,
): LandedStateQueueElement | null => {
  if (
    row.kind === "invalid" ||
    row.assetName === null ||
    stored.output.datum === null
  )
    return null;
  const datum = Data.from(
    stored.output.datum.toString("hex"),
    SDK.LinkedListDatum,
  );
  return {
    outRef: row.outRef,
    element: {
      utxo: toLucidUtxo(stored.outRef, stored.output),
      datum: SDK.linkedListDatumToNodeView(datum, row.assetName),
      assetName: row.assetName,
    },
    headerHash: row.headerHash,
    endTimeMs: row.endTimeMs,
    blockTimeMs: row.blockTimeMs,
    daStatus: row.daStatus,
    problems: row.problems,
    created: row.created,
  };
};

export const hydrateProjectedRowsIn = async (
  tx: SqlTx,
  dialect: Dialect,
  rows: readonly ProjectedRow[],
): Promise<Map<string, LandedStateQueueElement>> => {
  const result = new Map<string, LandedStateQueueElement>();
  if (rows.length === 0) return result;
  const stored = await outputsIn(
    tx,
    dialect,
    rows.map((row) => ({ txHash: row.txHash, index: row.outputIndex })),
  );
  rows.forEach((row, index) => {
    const output = stored[index];
    if (output === null || output === undefined) return;
    const element = hydrateElement(row, output);
    if (element !== null) result.set(row.outRef, element);
  });
  return result;
};

export const readHealthRowIn = async (
  tx: SqlTx,
  dialect: Dialect,
  atTip: boolean,
  slot: number,
) => {
  const where = liveWhere(atTip, slot);
  const rows = await tx.query(
    `SELECT healthy, reason, detail, node_count, policy_output_count
     FROM ${STATE_QUEUE_HEALTH_TABLE}
     WHERE ${where.sql}
     LIMIT 1`,
    where.params,
  );
  const row = rows[0];
  if (row === undefined) {
    return {
      healthy: false,
      reason: "no_root" as LinkedQueueUnhealthyReason,
      detail: "no live root",
      blockCount: 0,
      policyOutputCount: 0,
    };
  }
  return {
    healthy: dialect.readBool(row.healthy),
    reason:
      row.reason == null ? null : (row.reason as LinkedQueueUnhealthyReason),
    detail: row.detail == null ? null : (row.detail as string),
    blockCount: Number(row.node_count),
    policyOutputCount: Number(row.policy_output_count),
  };
};

/** Hydrates one outline node's `StateQueueNode` datum by PK lookup in `l1_outputs`. */
export const readStateQueueNodeDatumIn = async (
  tx: SqlTx,
  dialect: Dialect,
  outRef: OutRef,
): Promise<SDK.StateQueueNode | null> => {
  const [stored] = await outputsIn(tx, dialect, [outRef]);
  if (stored == null || stored.output.datum === null) return null;
  const linked = Data.from(
    stored.output.datum.toString("hex"),
    SDK.LinkedListDatum,
  );
  if (!("Node" in linked.data)) return null;
  return Data.castFrom(linked.data.Node.data, SDK.StateQueueNode);
};

/**
 * The landed queue at `at` (default: the follower's current view), read from
 * `node_l1_state_queue_outputs` in a snapshot transaction
 * (`store.transaction("read", ...)` or `inFollowerSnapshot`).
 */
export const landedStateQueueIn = async (
  tx: SqlTx,
  dialect: Dialect,
  at?: View,
): Promise<LandedStateQueueRead> => {
  const resolved = await resolveViewIn(tx, dialect, at);
  if (resolved.kind !== "ok") return resolved;
  const { view, atTip } = resolved;
  const where = liveWhere(atTip, view.point.slot);
  const rows = (
    await tx.query(
      `SELECT ${PROJECTED_COLUMNS}
       FROM ${STATE_QUEUE_OUTPUTS_TABLE}
       WHERE ${where.sql}
       ORDER BY tx_hash, output_index`,
      where.params,
    )
  ).map(parseProjectedRow);

  const entries = rows.map((row) => ({
    id: row.outRef,
    kind: row.kind,
    key: row.nodeKey,
    next: row.nextKey,
    row,
  }));
  const walk = walkLinkedQueue(entries);
  const walkedRows = [
    ...(walk.root === null ? [] : [walk.root.row]),
    ...walk.nodes.map((entry) => entry.row),
  ];
  const hydrated = await hydrateProjectedRowsIn(tx, dialect, walkedRows);

  return {
    kind: "ok",
    queue: {
      view,
      healthy: walk.healthy,
      reason: walk.reason,
      detail: walk.detail,
      root: walk.root === null ? null : (hydrated.get(walk.root.id) ?? null),
      nodes: walk.nodes.flatMap((entry) => {
        const element = hydrated.get(entry.id);
        return element === undefined ? [] : [element];
      }),
      strays: walk.strays,
      policyOutputCount: entries.length,
    },
  };
};

/**
 * Every retained queue output that existed at or before `view`, live or
 * spent since, as queue elements in ledger order, read from
 * `node_l1_state_queue_outputs` in a snapshot transaction. A view the
 * follower rewound past is `view_moved`.
 */
export const stateQueueHistoryIn = async (
  tx: SqlTx,
  dialect: Dialect,
  view: View,
): Promise<StateQueueHistoryRead> => {
  if (!(await snapshotViewValidIn(tx, dialect, view))) return viewMoved(view);
  const rows = (
    await tx.query(
      `SELECT ${PROJECTED_COLUMNS}
       FROM ${STATE_QUEUE_OUTPUTS_TABLE}
       WHERE from_slot <= ? AND kind IN ('root', 'node')
       ORDER BY tx_hash, output_index`,
      [view.point.slot],
    )
  ).map(parseProjectedRow);
  const hydrated = await hydrateProjectedRowsIn(tx, dialect, rows);
  return {
    kind: "ok",
    elements: rows.flatMap((row) => {
      const element = hydrated.get(row.outRef);
      return element === undefined ? [] : [element];
    }),
  };
};
