import {
  type Dialect,
  type LinkedQueueEntry,
  type LinkedQueueUnhealthyReason,
  type SqlTx,
  walkLinkedQueue,
} from "@al-ft/midgard-l1-follower";
import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-sdk/core";

import {
  STATE_QUEUE_HEALTH_TABLE,
  STATE_QUEUE_OUTPUTS_TABLE,
} from "./schema.js";

export type QueueOutputKind = "root" | "node" | "invalid";

export type TopologyDeltaRow = Readonly<{
  kind: QueueOutputKind;
  nodeKey: string | null;
  nextKey: string | null;
}>;

export type QueueHealthState = Readonly<{
  healthy: boolean;
  reason: LinkedQueueUnhealthyReason | null;
  detail: string | null;
  nodeCount: number;
  policyOutputCount: number;
}>;

const asBuffer = (value: unknown): Buffer =>
  Buffer.isBuffer(value) ? value : Buffer.from(value as Uint8Array);

const outRefText = (txHash: Buffer, index: number): string =>
  `${txHash.toString("hex")}#${index.toString()}`;

export const readCurrentHealthIn = async (
  tx: SqlTx,
  dialect: Dialect,
): Promise<QueueHealthState | null> => {
  const rows = await tx.query(
    `SELECT healthy, reason, detail, node_count, policy_output_count
     FROM ${STATE_QUEUE_HEALTH_TABLE}
     WHERE to_slot IS NULL
     LIMIT 1`,
  );
  const row = rows[0];
  if (row === undefined) return null;
  return {
    healthy: dialect.readBool(row.healthy),
    reason:
      row.reason == null ? null : (row.reason as LinkedQueueUnhealthyReason),
    detail: row.detail == null ? null : (row.detail as string),
    nodeCount: Number(row.node_count),
    policyOutputCount: Number(row.policy_output_count),
  };
};

/**
 * Verifies topology health in O(1) for the four standard healthy queue
 * transitions (in-place datum update, append to tail, merge/single-node
 * splice-out). Returns `null` for any other transition (init, unhealthy
 * recovery, orphan, malformed output), signalling a fallback
 * to the tuple-only walk.
 *
 * Precondition: `spent` has already been closed (`to_slot = slot`) and
 * `created` has not yet been inserted into `node_l1_state_queue_outputs`.
 */
export const tryIncrementalHealthIn = async (
  tx: SqlTx,
  current: QueueHealthState | null,
  spent: readonly TopologyDeltaRow[],
  created: readonly TopologyDeltaRow[],
): Promise<QueueHealthState | null> => {
  if (current === null || !current.healthy) return null;
  if (created.some((row) => row.kind === "invalid")) return null;

  // In-place datum update (attestation / DA challenge / fraud proof).
  if (spent.length === 1 && created.length === 1) {
    const s = spent[0]!;
    const c = created[0]!;
    if (
      s.kind === c.kind &&
      s.nodeKey === c.nodeKey &&
      s.nextKey === c.nextKey
    ) {
      return current;
    }
    return null;
  }

  // Walk just the new suffix with the continued tail as its local root.
  if (
    spent.length === 1 &&
    created.length >= 2 &&
    created.length <= MAX_COMMIT_BLOCKS + 1
  ) {
    const tail = spent[0]!;
    if (tail.nextKey !== null) return null;
    const suffix = walkLinkedQueue(
      created.map(
        ({ kind, nodeKey, nextKey }, index): LinkedQueueEntry => ({
          id: index.toString(),
          kind:
            nodeKey === tail.nodeKey && kind === tail.kind
              ? "root"
              : kind === "node" && nodeKey !== null
                ? "node"
                : "invalid",
          key: nodeKey,
          next: nextKey,
        }),
      ),
    );
    if (!suffix.healthy) return null;
    const keys = suffix.nodes.map((node) => node.key!);
    const dup = await tx.query(
      `SELECT 1 AS one FROM ${STATE_QUEUE_OUTPUTS_TABLE}
       WHERE to_slot IS NULL AND node_key IN (${keys.map(() => "?").join(", ")}) LIMIT 1`,
      keys,
    );
    if (dup.length > 0) return null;
    return {
      ...current,
      nodeCount: current.nodeCount + keys.length,
      policyOutputCount: current.policyOutputCount + keys.length,
    };
  }

  // Splice one contiguous prefix after the continued anchor.
  if (spent.length >= 2 && created.length === 1) {
    const removed = orderedSplice(spent, created[0]!);
    if (removed === null) return null;
    return {
      healthy: true,
      reason: null,
      detail: null,
      nodeCount: current.nodeCount - removed.length,
      policyOutputCount: current.policyOutputCount - removed.length,
    };
  }

  return null;
};

/**
 * Full tuple-only health walk over live rows in `node_l1_state_queue_outputs`
 * (zero `l1_outputs` join, zero CBOR decoding). Used only on init, seeding,
 * unhealthy states, healing, or non-standard multi-output transactions.
 */
export const computeHealthFromTableIn = async (
  tx: SqlTx,
): Promise<QueueHealthState> => {
  const rows = await tx.query(
    `SELECT tx_hash, output_index, kind, node_key, next_key
     FROM ${STATE_QUEUE_OUTPUTS_TABLE}
     WHERE to_slot IS NULL
     ORDER BY tx_hash, output_index`,
  );
  const entries: LinkedQueueEntry[] = rows.map((row) => ({
    id: outRefText(asBuffer(row.tx_hash), Number(row.output_index)),
    kind: row.kind as QueueOutputKind,
    key: row.node_key == null ? null : (row.node_key as string),
    next: row.next_key == null ? null : (row.next_key as string),
  }));
  const walk = walkLinkedQueue(entries);
  return {
    healthy: walk.healthy,
    reason: walk.reason,
    detail: walk.detail,
    nodeCount: walk.nodes.length,
    policyOutputCount: entries.length,
  };
};

export const writeHealthIn = async (
  tx: SqlTx,
  dialect: Dialect,
  slot: number,
  health: QueueHealthState,
): Promise<void> => {
  await tx.query(
    `UPDATE ${STATE_QUEUE_HEALTH_TABLE}
     SET to_slot = ?
     WHERE to_slot IS NULL AND from_slot < ?`,
    [slot, slot],
  );
  await tx.query(
    `INSERT INTO ${STATE_QUEUE_HEALTH_TABLE} (
       from_slot, to_slot, healthy, reason, detail, node_count, policy_output_count
     ) VALUES (?, NULL, ?, ?, ?, ?, ?)
     ON CONFLICT (from_slot) DO UPDATE SET
       to_slot = NULL,
       healthy = EXCLUDED.healthy,
       reason = EXCLUDED.reason,
       detail = EXCLUDED.detail,
       node_count = EXCLUDED.node_count,
       policy_output_count = EXCLUDED.policy_output_count`,
    [
      slot,
      dialect.bool(health.healthy),
      health.reason,
      health.detail,
      health.nodeCount,
      health.policyOutputCount,
    ],
  );
};

export const orderedSplice = <T extends TopologyDeltaRow>(
  spent: readonly T[],
  continued: TopologyDeltaRow,
): T[] | null => {
  const remaining = new Map(spent.map((row) => [row.nodeKey, row]));
  const anchor = remaining.get(continued.nodeKey);
  if (!anchor || anchor.kind !== continued.kind) return null;
  remaining.delete(anchor.nodeKey);
  const removed: T[] = [];
  let key = anchor.nextKey;
  while (removed.length < spent.length - 1) {
    const node = remaining.get(key);
    if (key === null || node?.kind !== "node") return null;
    removed.push(node);
    remaining.delete(key);
    key = node.nextKey;
  }
  return key === continued.nextKey ? removed : null;
};
