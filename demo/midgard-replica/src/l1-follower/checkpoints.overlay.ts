import type { SqlTx } from "@al-ft/midgard-l1-follower";
import type * as SDK from "@al-ft/midgard-sdk/state-queue";

import { readProtocolInitFault } from "./projection.protocol-init.js";
import { parseOutRefLabel } from "./reads.js";
import {
  WATCHER_QUEUE_CHECKPOINTS_TABLE,
  WATCHER_QUEUE_OUTPUTS_TABLE,
} from "./tables.js";
import { readWatcherQueueView } from "./view.js";

/**
 * Per-block O(1) overlay over `watcher_queue_outputs` so intra-block state-queue
 * transactions resolve consumed/produced nodes via PK lookups without scanning
 * the whole queue.
 */
export type BlockQueueOverlay = {
  healthy: boolean;
  unhealthyReason: string | null;
  length: number;
  readonly spentOutRefs: Set<string>;
  readonly createdByOutRef: Map<string, SDK.StateQueueDeltaNode>;
  readonly addedHeaders: Set<string>;
  readonly removedHeaders: Set<string>;
};

const hex = (value: unknown): string =>
  Buffer.from(value as Uint8Array).toString("hex");

const optionalHex = (value: unknown): string | null =>
  value === null || value === undefined ? null : hex(value);

/**
 * O(1) health and length check at `previousSlot` before applying this block's
 * `watcher_queue_outputs` updates (`checkpointDerivation` runs before
 * `watcher_state_queue` derivation). Falls back to `readWatcherQueueView`
 * only if a previous failure row exists or tail counts are abnormal.
 */
export const initBlockOverlay = async (
  tx: SqlTx,
  previousSlot: number,
): Promise<BlockQueueOverlay> => {
  const base = (
    healthy: boolean,
    unhealthyReason: string | null,
    length: number,
  ): BlockQueueOverlay => ({
    healthy,
    unhealthyReason,
    length,
    spentOutRefs: new Set(),
    createdByOutRef: new Map(),
    addedHeaders: new Set(),
    removedHeaders: new Set(),
  });

  const misplacedRoot = await readProtocolInitFault(tx, previousSlot);
  if (misplacedRoot !== null) {
    return base(false, "protocol_init_root_not_at_state_queue", 0);
  }
  const counts = await tx.query(
    `SELECT kind, COUNT(*) AS n,
       SUM(CASE WHEN kind IN ('root', 'node') AND next_header_hash IS NULL THEN 1 ELSE 0 END) AS tails
     FROM ${WATCHER_QUEUE_OUTPUTS_TABLE}
     WHERE to_slot IS NULL
     GROUP BY kind`,
  );
  let roots = 0;
  let nodes = 0;
  let locks = 0;
  let malformed = 0;
  let tails = 0;
  for (const row of counts) {
    const kind = row.kind as string;
    const n = Number(row.n);
    if (kind === "root") {
      roots = n;
      tails += Number(row.tails ?? 0);
    } else if (kind === "node") {
      nodes = n;
      tails += Number(row.tails ?? 0);
    } else if (kind === "lock") {
      locks = n;
    } else if (kind === "malformed") {
      malformed = n;
    }
  }
  if (malformed > 0) return base(false, "malformed_output", 0);
  if (locks > 1) return base(false, "duplicate_correction_lock", 0);
  if (roots > 1) return base(false, "duplicate_root", 0);
  if (roots === 0 && nodes > 0) return base(false, "missing_root", 0);

  const priorFailures = await tx.query(
    `SELECT 1 AS one FROM ${WATCHER_QUEUE_CHECKPOINTS_TABLE} WHERE failure IS NOT NULL LIMIT 1`,
  );
  if (priorFailures.length > 0 || (roots === 1 && tails !== 1)) {
    const view = await readWatcherQueueView(tx, previousSlot);
    return view.healthy
      ? base(true, null, view.queue.length)
      : base(false, view.reason, 0);
  }
  return base(true, null, roots + nodes);
};

export const lookupLiveOutRefIn = async (
  tx: SqlTx,
  overlay: BlockQueueOverlay,
  outRefLabel: string,
): Promise<SDK.StateQueueDeltaNode | null> => {
  if (overlay.spentOutRefs.has(outRefLabel)) return null;
  const intra = overlay.createdByOutRef.get(outRefLabel);
  if (intra !== undefined) return intra;
  const parsed = parseOutRefLabel(outRefLabel);
  const rows = await tx.query(
    `SELECT kind, header_hash, next_header_hash
     FROM ${WATCHER_QUEUE_OUTPUTS_TABLE}
     WHERE tx_hash = ? AND output_index = ? AND to_slot IS NULL AND kind IN ('root', 'node')
     LIMIT 1`,
    [parsed.txHash, parsed.index],
  );
  const row = rows[0];
  if (row === undefined) return null;
  return Object.freeze({
    headerHash: row.kind === "root" ? null : optionalHex(row.header_hash),
    outRef: outRefLabel,
    nextHeaderHash: optionalHex(row.next_header_hash),
  });
};

export const isHeaderLiveIn = async (
  tx: SqlTx,
  overlay: BlockQueueOverlay,
  headerHash: string,
): Promise<boolean> => {
  if (overlay.addedHeaders.has(headerHash)) return true;
  if (overlay.removedHeaders.has(headerHash)) return false;
  const rows = await tx.query(
    `SELECT 1 AS one
     FROM ${WATCHER_QUEUE_OUTPUTS_TABLE}
     WHERE header_hash = ? AND kind = 'node' AND to_slot IS NULL
     LIMIT 1`,
    [Buffer.from(headerHash, "hex")],
  );
  return rows.length > 0;
};

export const applyDeltaToOverlay = (
  overlay: BlockQueueOverlay,
  delta: SDK.StateQueueTransitionDelta,
): void => {
  const producedHeaders = new Set(
    delta.producedNodes.flatMap((node) =>
      node.headerHash === null ? [] : [node.headerHash],
    ),
  );
  for (const node of delta.consumedNodes) {
    overlay.spentOutRefs.add(node.outRef);
    overlay.createdByOutRef.delete(node.outRef);
    if (node.headerHash !== null && !producedHeaders.has(node.headerHash)) {
      overlay.addedHeaders.delete(node.headerHash);
      overlay.removedHeaders.add(node.headerHash);
    }
  }
  for (const node of delta.producedNodes) {
    overlay.createdByOutRef.set(node.outRef, node);
    if (node.headerHash !== null) {
      overlay.removedHeaders.delete(node.headerHash);
      overlay.addedHeaders.add(node.headerHash);
    }
  }
  overlay.length = delta.nextLength;
};
