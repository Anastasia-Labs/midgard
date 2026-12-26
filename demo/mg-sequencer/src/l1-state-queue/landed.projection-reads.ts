/**
 * Indexed O(1) and O(pageSize) readers over `node_l1_state_queue_outputs` and
 * `node_l1_state_queue_health`. Callers must run these inside a snapshot
 * transaction (`store.transaction("read", ...)` or `inFollowerSnapshot`).
 */
import type {
  Dialect,
  LinkedQueueUnhealthyReason,
  SqlTx,
  View,
} from "@al-ft/midgard-l1-follower";

import {
  hydrateProjectedRowsIn,
  type LandedStateQueueBoundaryRead,
  type LandedStateQueueElement,
  landedStateQueueIn,
  type LandedStateQueueOutlineNode,
  type LandedStateQueueOutlineRead,
  type LandedStateQueueRefusal,
  liveWhere,
  outRefText,
  parseProjectedRow,
  PROJECTED_COLUMNS,
  type ProjectedRow,
  readHealthRowIn,
  resolveViewIn,
  snapshotViewValidIn,
  type StateQueuePageRead,
  viewMoved,
} from "./landed.core.js";
import { STATE_QUEUE_OUTPUTS_TABLE } from "./schema.js";

const asBuffer = (value: unknown): Buffer =>
  Buffer.isBuffer(value) ? value : Buffer.from(value as Uint8Array);

/** Lightweight metadata-only state-queue pacing view for the 1s commit tick. */
export type StateQueueCommitPacingRead =
  | Readonly<{
      kind: "ok";
      view: View;
      healthy: boolean;
      hasProvenFraud: boolean;
      /** L1 creation slot of the current tail output and its commit TTL. */
      tail: Readonly<{ fromSlot: number; blockTimeMs: number }> | null;
    }>
  | LandedStateQueueRefusal;

/** Lightweight indexed lookup of whether a block header is live in the queue. */
export type StateQueueHeaderOutRefRead =
  | Readonly<{
      kind: "ok";
      view: View;
      healthy: boolean;
      reason: LinkedQueueUnhealthyReason | null;
      detail: string | null;
      policyOutputCount: number;
      /** `<txHash>#<index>` when `headerHashHex` is a live block node; else null. */
      outRef: string | null;
    }>
  | LandedStateQueueRefusal;

/**
 * O(1) boundary read of the landed queue at `at` (default: current view):
 * reads health + counts plus at most three boundary elements (`root`, `head`,
 * `tail`) via partial indexes. Never scans the queue.
 */
export const readStateQueueBoundaryIn = async (
  tx: SqlTx,
  dialect: Dialect,
  at?: View,
): Promise<LandedStateQueueBoundaryRead> => {
  const resolved = await resolveViewIn(tx, dialect, at);
  if (resolved.kind !== "ok") return resolved;
  const { view, atTip } = resolved;
  const health = await readHealthRowIn(tx, dialect, atTip, view.point.slot);
  if (!health.healthy) {
    return {
      kind: "ok",
      queue: {
        view,
        healthy: false,
        reason: health.reason,
        detail: health.detail,
        blockCount: health.blockCount,
        policyOutputCount: health.policyOutputCount,
        root: null,
        head: null,
        tail: null,
        hasProvenFraud: false,
      },
    };
  }
  const where = liveWhere(atTip, view.point.slot);
  const boundaryRowsRaw = await tx.query(
    `SELECT ${PROJECTED_COLUMNS}
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE ${where.sql} AND (kind = 'root' OR next_key IS NULL)`,
    where.params,
  );
  const fraudRows = await tx.query(
    `SELECT 1 AS one
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE ${where.sql} AND proven_fraud IS NOT NULL
     LIMIT 1`,
    where.params,
  );
  const boundaryRows = boundaryRowsRaw.map(parseProjectedRow);

  const rootRow = boundaryRows.find((row) => row.kind === "root");
  const tailRow = boundaryRows.find((row) => row.nextKey === null);
  let headRow: ProjectedRow | undefined;
  if (rootRow?.nextKey != null) {
    if (tailRow !== undefined && tailRow.nodeKey === rootRow.nextKey) {
      headRow = tailRow;
    } else {
      const headQuery = await tx.query(
        `SELECT ${PROJECTED_COLUMNS}
         FROM ${STATE_QUEUE_OUTPUTS_TABLE}
         WHERE ${where.sql} AND kind = 'node' AND node_key = ?
         LIMIT 1`,
        [...where.params, rootRow.nextKey],
      );
      if (headQuery[0] !== undefined) headRow = parseProjectedRow(headQuery[0]);
    }
  }

  const toHydrate: ProjectedRow[] = [];
  const seen = new Set<string>();
  for (const row of [rootRow, headRow, tailRow]) {
    if (row !== undefined && !seen.has(row.outRef)) {
      seen.add(row.outRef);
      toHydrate.push(row);
    }
  }
  const hydrated = await hydrateProjectedRowsIn(tx, dialect, toHydrate);
  return {
    kind: "ok",
    queue: {
      view,
      healthy: true,
      reason: null,
      detail: null,
      blockCount: health.blockCount,
      policyOutputCount: health.policyOutputCount,
      root:
        rootRow === undefined ? null : (hydrated.get(rootRow.outRef) ?? null),
      head:
        headRow === undefined ? null : (hydrated.get(headRow.outRef) ?? null),
      tail:
        tailRow === undefined ? null : (hydrated.get(tailRow.outRef) ?? null),
      hasProvenFraud: fraudRows.length > 0,
    },
  };
};

/**
 * O(1) metadata-only read for the 1s commit-pacing tick: reads health,
 * tail slot and time (if non-empty), and `hasProvenFraud` from partial
 * indexes without touching `l1_outputs` or decoding CBOR.
 */
export const readStateQueueCommitPacingIn = async (
  tx: SqlTx,
  dialect: Dialect,
): Promise<StateQueueCommitPacingRead> => {
  const resolved = await resolveViewIn(tx, dialect);
  if (resolved.kind !== "ok") return resolved;
  const { view } = resolved;
  const health = await readHealthRowIn(tx, dialect, true, view.point.slot);
  if (!health.healthy) {
    return {
      kind: "ok",
      view,
      healthy: false,
      hasProvenFraud: false,
      tail: null,
    };
  }
  const tailRows = await tx.query(
    `SELECT from_slot, block_time_ms
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE to_slot IS NULL AND kind = 'node' AND next_key IS NULL
     LIMIT 1`,
  );
  const fraudRows = await tx.query(
    `SELECT 1 AS one
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE to_slot IS NULL AND proven_fraud IS NOT NULL
     LIMIT 1`,
  );
  const tail = tailRows[0];
  return {
    kind: "ok",
    view,
    healthy: true,
    hasProvenFraud: fraudRows.length > 0,
    tail:
      tail === undefined
        ? null
        : {
            fromSlot: Number(tail.from_slot),
            blockTimeMs: Number(tail.block_time_ms),
          },
  };
};

/**
 * O(1) indexed check of whether `headerHashHex` is currently a live block node
 * in the landed queue, returning its `<txHash>#<index>` outref without
 * hydrating boundary UTxOs or decoding CBOR.
 */
export const readStateQueueHeaderOutRefIn = async (
  tx: SqlTx,
  dialect: Dialect,
  headerHashHex: string,
  at?: View,
): Promise<StateQueueHeaderOutRefRead> => {
  const resolved = await resolveViewIn(tx, dialect, at);
  if (resolved.kind !== "ok") return resolved;
  const { view, atTip } = resolved;
  const health = await readHealthRowIn(tx, dialect, atTip, view.point.slot);
  if (!health.healthy) {
    return {
      kind: "ok",
      view,
      healthy: false,
      reason: health.reason,
      detail: health.detail,
      policyOutputCount: health.policyOutputCount,
      outRef: null,
    };
  }
  const where = liveWhere(atTip, view.point.slot);
  const rows = await tx.query(
    `SELECT tx_hash, output_index
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE ${where.sql} AND kind = 'node' AND header_hash = ?
     LIMIT 1`,
    [...where.params, Buffer.from(headerHashHex.toLowerCase(), "hex")],
  );
  const row = rows[0];
  return {
    kind: "ok",
    view,
    healthy: true,
    reason: null,
    detail: null,
    policyOutputCount: health.policyOutputCount,
    outRef:
      row === undefined
        ? null
        : outRefText(asBuffer(row.tx_hash), Number(row.output_index)),
  };
};

/**
 * O(pageSize) paginated header read for `GET /stateQueue`: walks at most
 * `limit + 1` index links from `cursorHeaderHex` (or root) and hydrates only
 * the oldest block (`head`) without reading `tail`, `root` CBOR, or fraud
 * state. Falls back to `landedStateQueueIn` only when unhealthy.
 */
export const readStateQueuePageIn = async (
  tx: SqlTx,
  dialect: Dialect,
  options: Readonly<{ limit: number; cursorHeaderHex?: string }>,
): Promise<StateQueuePageRead> => {
  const resolved = await resolveViewIn(tx, dialect);
  if (resolved.kind !== "ok") return resolved;
  const { view } = resolved;
  const health = await readHealthRowIn(tx, dialect, true, view.point.slot);
  if (!health.healthy) {
    const full = await landedStateQueueIn(tx, dialect, view);
    if (full.kind !== "ok") return full;
    const allHeaders = full.queue.nodes.map((node) => node.headerHash);
    let offset = 0;
    if (options.cursorHeaderHex !== undefined) {
      const idx = allHeaders.indexOf(options.cursorHeaderHex);
      if (idx === -1) return { kind: "cursor_stale" };
      offset = idx + 1;
    }
    const slice = allHeaders.slice(offset, offset + options.limit);
    return {
      kind: "ok",
      view: full.queue.view,
      healthy: false,
      reason: full.queue.reason,
      detail: full.queue.detail,
      headerCount: allHeaders.length,
      headers: slice,
      hasMore: offset + slice.length < allHeaders.length,
      oldestBlock: full.queue.nodes[0] ?? null,
    };
  }

  const rootRows = await tx.query(
    `SELECT next_key FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE to_slot IS NULL AND kind = 'root'
     LIMIT 1`,
  );
  const headKey =
    rootRows[0]?.next_key == null ? null : (rootRows[0].next_key as string);

  let oldestBlock: LandedStateQueueElement | null = null;
  if (headKey !== null) {
    const headQuery = await tx.query(
      `SELECT ${PROJECTED_COLUMNS}
       FROM ${STATE_QUEUE_OUTPUTS_TABLE}
       WHERE to_slot IS NULL AND kind = 'node' AND node_key = ?
       LIMIT 1`,
      [headKey],
    );
    if (headQuery[0] !== undefined) {
      const headRow = parseProjectedRow(headQuery[0]);
      const hydrated = await hydrateProjectedRowsIn(tx, dialect, [headRow]);
      oldestBlock = hydrated.get(headRow.outRef) ?? null;
    }
  }

  let startKey: string | null = headKey;
  if (options.cursorHeaderHex !== undefined) {
    const cursorRows = await tx.query(
      `SELECT next_key FROM ${STATE_QUEUE_OUTPUTS_TABLE}
       WHERE to_slot IS NULL AND kind = 'node' AND node_key = ?
       LIMIT 1`,
      [options.cursorHeaderHex],
    );
    const cursorRow = cursorRows[0];
    if (cursorRow === undefined) return { kind: "cursor_stale" };
    startKey =
      cursorRow.next_key == null ? null : (cursorRow.next_key as string);
  }

  const headers: string[] = [];
  let hasMore = false;
  if (startKey !== null) {
    const walked = await tx.query(
      `WITH RECURSIVE walk(node_key, next_key, depth) AS (
         SELECT node_key, next_key, 1
         FROM ${STATE_QUEUE_OUTPUTS_TABLE}
         WHERE to_slot IS NULL AND kind = 'node' AND node_key = ?
         UNION ALL
         SELECT q.node_key, q.next_key, w.depth + 1
         FROM walk w
         JOIN ${STATE_QUEUE_OUTPUTS_TABLE} q
           ON q.to_slot IS NULL AND q.kind = 'node' AND q.node_key = w.next_key
         WHERE w.next_key IS NOT NULL AND w.depth < ?
       )
       SELECT node_key FROM walk ORDER BY depth`,
      [startKey, options.limit + 1],
    );
    hasMore = walked.length > options.limit;
    for (const row of walked.slice(0, options.limit)) {
      headers.push(row.node_key as string);
    }
  }
  return {
    kind: "ok",
    view,
    healthy: true,
    reason: null,
    detail: null,
    headerCount: health.blockCount,
    headers,
    hasMore,
    oldestBlock,
  };
};

/**
 * Lightweight outline of the landed queue: hydrates only the root (1 PK lookup)
 * and returns ordered unhydrated node metadata without joining `l1_outputs` or
 * decoding node CBOR.
 */
export const readStateQueueOutlineIn = async (
  tx: SqlTx,
  dialect: Dialect,
  at?: View,
): Promise<LandedStateQueueOutlineRead> => {
  const resolved = await resolveViewIn(tx, dialect, at);
  if (resolved.kind !== "ok") return resolved;
  const { view, atTip } = resolved;
  const health = await readHealthRowIn(tx, dialect, atTip, view.point.slot);
  if (!health.healthy) {
    return {
      kind: "ok",
      queue: {
        view,
        healthy: false,
        reason: health.reason,
        detail: health.detail,
        policyOutputCount: health.policyOutputCount,
        root: null,
        nodes: [],
      },
    };
  }
  const where = liveWhere(atTip, view.point.slot);
  const rows = (
    await tx.query(
      `SELECT ${PROJECTED_COLUMNS}
       FROM ${STATE_QUEUE_OUTPUTS_TABLE}
       WHERE ${where.sql}`,
      where.params,
    )
  ).map(parseProjectedRow);

  const rootRow = rows.find((row) => row.kind === "root");
  if (rootRow === undefined) {
    return {
      kind: "ok",
      queue: {
        view,
        healthy: false,
        reason: "no_root",
        detail: "no live root",
        policyOutputCount: rows.length,
        root: null,
        nodes: [],
      },
    };
  }
  const byKey = new Map<string, ProjectedRow>();
  for (const row of rows) {
    if (row.kind === "node" && row.nodeKey !== null)
      byKey.set(row.nodeKey, row);
  }
  const nodes: LandedStateQueueOutlineNode[] = [];
  let key = rootRow.nextKey;
  while (key !== null) {
    const next = byKey.get(key);
    if (next === undefined) break;
    nodes.push({
      outRef: next.outRef,
      txHash: next.txHash,
      outputIndex: next.outputIndex,
      headerHash: next.headerHash,
      endTimeMs: next.endTimeMs,
      blockTimeMs: next.blockTimeMs,
      daStatus: next.daStatus,
      created: next.created,
    });
    key = next.nextKey;
  }
  const hydratedRoot = await hydrateProjectedRowsIn(tx, dialect, [rootRow]);
  return {
    kind: "ok",
    queue: {
      view,
      healthy: true,
      reason: null,
      detail: null,
      policyOutputCount: health.policyOutputCount,
      root: hydratedRoot.get(rootRow.outRef) ?? null,
      nodes,
    },
  };
};

/**
 * Ledger roots (`utxos_root` and `prev_utxos_root`) of retained state-queue
 * nodes created at or before `view` whose `block_time_ms > minBlockTimeMs`,
 * read directly from indexed columns without joining `l1_outputs` or decoding
 * CBOR.
 */
export const retainedQueueLedgerRootsIn = async (
  tx: SqlTx,
  dialect: Dialect,
  view: View,
  minBlockTimeMs: number,
): Promise<
  Readonly<{ kind: "ok"; roots: readonly string[] }> | LandedStateQueueRefusal
> => {
  if (!(await snapshotViewValidIn(tx, dialect, view))) return viewMoved(view);
  const rows = await tx.query(
    `SELECT utxos_root, prev_utxos_root
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE kind = 'node'
       AND from_slot <= ?
       AND block_time_ms > ?`,
    [view.point.slot, Math.trunc(minBlockTimeMs).toString()],
  );
  const roots: string[] = [];
  for (const row of rows) {
    if (row.utxos_root != null) roots.push(row.utxos_root as string);
    if (row.prev_utxos_root != null) roots.push(row.prev_utxos_root as string);
  }
  return { kind: "ok", roots };
};
