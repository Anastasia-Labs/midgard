import { RETENTION_MS_PER_DAY } from "@al-ft/midgard-core";
import {
  DA_EXPIRY_MAX_PAGES_PER_STEP,
  DA_L1_READ_PAGE_ROWS,
} from "@al-ft/midgard-core/da-blob";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type {
  PruneFloor,
  PruneHook,
  SqlRow,
  SqlTx,
} from "@al-ft/midgard-l1-follower";
import type { SlotConfig as SlotTime } from "@lucid-evolution/lucid";

import { deleteHeldBlocksIn } from "../store/delete-blocks.js";
import { LOCK_BLOCK_WRITES } from "../store/postgres.schema.js";
import { COMMITTEE_QUEUE_TABLE } from "./follower/queue-table.js";

/**
 * Expiry waits 1.5 times the maturity period: the maturity period and the
 * worst-case proof time bound, half of it.
 */
const MATURITY_PERIODS_KEPT = 1.5;

export type BlockRetentionOptions = Readonly<{
  /** The member's blob files. */
  blobs: DaBlobStore;
  /**
   * Whether a block being collected or backfilled names the blob: its file
   * stays. A block stays named until its hold has returned.
   */
  isNamed: (blobId: Buffer) => boolean;
  /** The L1 slot time; read in a step that reaches expiry. */
  slotTime: () => Promise<Pick<SlotTime, "slotLength">>;
  /** `da_transport.retention_days`. */
  retentionDays: number;
  /** The maturity period in ms. */
  maturityMs: number;
}>;

/** The member's retention as its follower's prune hook and floor. */
export type BlockRetention = Readonly<{ hook: PruneHook; floor: PruneFloor }>;

// The queue lookups key the block's hash bytes as the queue table's
// lowercase hex, which its `header_hash` index serves.
const HAS_NODE_ROW = `EXISTS (SELECT 1 FROM ${COMMITTEE_QUEUE_TABLE} q WHERE q.header_hash = encode(b.header_hash, 'hex') AND q.kind = 'node')`;
const SETTLE_SELECT = `SELECT b.header_hash, b.block_slot, ${HAS_NODE_ROW} AS landed
  FROM committee_blocks b
 WHERE NOT b.landed AND b.block_slot <= ?`;
const SETTLE_ORDER = " ORDER BY b.block_slot, b.header_hash LIMIT ?";
const SETTLE_FIRST = `${SETTLE_SELECT}${SETTLE_ORDER}`;
const SETTLE_NEXT = `${SETTLE_SELECT} AND b.block_slot >= ? AND (b.block_slot, b.header_hash) > (?, ?)${SETTLE_ORDER}`;
const SET_LANDED =
  "UPDATE committee_blocks SET landed = true WHERE header_hash = ANY(?::bytea[])";

// A row of any kind for the header that outlives the boundary keeps the
// block: a node in the queue, the root carrying the confirmed header, or an
// exit that is not final.
const EXPIRY_PAGE = `SELECT b.header_hash, EXISTS (
    SELECT 1 FROM ${COMMITTEE_QUEUE_TABLE} q
     WHERE q.header_hash = encode(b.header_hash, 'hex')
       AND (q.spent_slot IS NULL OR q.spent_slot > ?)
  ) AS kept
  FROM committee_blocks b
 WHERE b.block_slot <= ?
 ORDER BY b.block_slot, b.header_hash
 LIMIT ?`;

const UNDECODED = `SELECT 1 AS one FROM ${COMMITTEE_QUEUE_TABLE} WHERE kind = 'invalid' LIMIT 1`;

const integer = (value: unknown): number => {
  const parsed = Number(value);
  if (!Number.isSafeInteger(parsed))
    throw new Error(`block retention: not an integer: ${String(value)}`);
  return parsed;
};

const bytes = (value: unknown): Buffer => {
  if (!(value instanceof Uint8Array))
    throw new Error(`block retention: not bytes: ${typeof value}`);
  return Buffer.from(value);
};

const flag = (value: unknown): boolean => {
  if (typeof value !== "boolean")
    throw new Error(`block retention: not a boolean: ${typeof value}`);
  return value;
};

/**
 * Whether the queue table holds a row the node could not decode. Such a
 * header would look to retention as if it had never landed, so retention
 * deletes nothing while one is stored, and the member reports that it is
 * not ready.
 */
export const holdsUndecodedQueueRow = async (tx: SqlTx): Promise<boolean> =>
  (await tx.query(UNDECODED)).length > 0;

/**
 * The last `block_slot` past the horizon at the boundary: the boundary
 * slot's start is later than the slot's last millisecond by more than
 * `horizonMs`.
 */
const horizonSlot = (
  boundarySlot: number,
  slotLength: number,
  horizonMs: number,
): number => {
  if (!Number.isSafeInteger(slotLength) || slotLength < 1)
    throw new Error(`block retention: slot length ${String(slotLength)}`);
  return boundarySlot - Math.ceil(horizonMs / slotLength) - 1;
};

/**
 * Settles every block whose `block_slot` is at or below the boundary: a
 * header with a node row landed, and that is final, so `landed` is set; a
 * header with none cannot land any more, so its block is deleted, unless
 * `keepAll`. A header that lands does so at or before its `block_slot`, and
 * its rows go only once its exit is final, so a landed header still has a
 * row here. Returns how many blocks it deleted.
 */
const settle = async (
  tx: SqlTx,
  boundarySlot: number,
  keepAll: boolean,
  remove: (headerHashes: readonly Buffer[]) => Promise<number>,
): Promise<number> => {
  let deleted = 0;
  let after: Readonly<{ slot: number; headerHash: Buffer }> | null = null;
  for (;;) {
    const rows: SqlRow[] =
      after === null
        ? await tx.query(SETTLE_FIRST, [boundarySlot, DA_L1_READ_PAGE_ROWS])
        : await tx.query(SETTLE_NEXT, [
            boundarySlot,
            after.slot,
            after.slot,
            after.headerHash,
            DA_L1_READ_PAGE_ROWS,
          ]);
    const page = rows.map((row) => ({
      slot: integer(row.block_slot),
      headerHash: bytes(row.header_hash),
      landed: flag(row.landed),
    }));
    const landed = page.filter((row) => row.landed);
    if (landed.length > 0)
      await tx.query(SET_LANDED, [landed.map((row) => row.headerHash)]);
    if (!keepAll)
      deleted += await remove(
        page.filter((row) => !row.landed).map((row) => row.headerHash),
      );
    if (page.length < DA_L1_READ_PAGE_ROWS) return deleted;
    after = page.at(-1) ?? null;
  }
};

/**
 * Deletes the oldest blocks past the horizon, at most
 * `DA_EXPIRY_MAX_PAGES_PER_STEP` pages, up to the first one a queue row
 * keeps, where it stops until the next step: the queue is merged oldest
 * first, so the blocks behind it are not due either. Settling has run, so
 * every block it reads has landed. Returns how many blocks it deleted.
 */
const expire = async (
  tx: SqlTx,
  boundarySlot: number,
  lastSlot: number,
  remove: (headerHashes: readonly Buffer[]) => Promise<number>,
): Promise<number> => {
  let deleted = 0;
  for (let pages = 0; pages < DA_EXPIRY_MAX_PAGES_PER_STEP; pages += 1) {
    const page = (
      await tx.query(EXPIRY_PAGE, [
        boundarySlot,
        lastSlot,
        DA_L1_READ_PAGE_ROWS,
      ])
    ).map((row) => ({
      headerHash: bytes(row.header_hash),
      kept: flag(row.kept),
    }));
    const firstKept = page.findIndex((row) => row.kept);
    const due = firstKept === -1 ? page : page.slice(0, firstKept);
    deleted += await remove(due.map((row) => row.headerHash));
    if (firstKept !== -1 || page.length < DA_L1_READ_PAGE_ROWS) break;
  }
  return deleted;
};

/**
 * While a store reset replays (the tracked-set record's `replaying` mark),
 * the retention hook is skipped and the queue table is incomplete; the floor
 * keeps the boundary at or below the `block_slot` of the oldest block not
 * settled, so no queue row of a header that landed is deleted before
 * settling has read it. Null when no block is unsettled, and when not
 * replaying. It reads the mark in the step's transaction.
 */
const UNSETTLED_FLOOR: PruneFloor = {
  name: "committee_blocks_unsettled",
  floor: async ({ tx }) => {
    const replaying = await tx.query(
      "SELECT 1 AS one FROM l1_follower_tracked_set WHERE id = 1 AND replaying <> 0",
    );
    if (replaying.length === 0) return null;
    const [row] = await tx.query(
      "SELECT min(block_slot) AS slot FROM committee_blocks WHERE NOT landed",
    );
    return row?.slot === null || row?.slot === undefined
      ? null
      : integer(row.slot);
  },
};

/**
 * The member's retention for the blocks it holds (`committee_blocks`), as a
 * `retention` prune hook of its follower and a prune floor. The hook runs in
 * the step's write transaction, after the boundary is fixed and before the
 * step deletes the queue rows at or below it. It settles first, then
 * expires; both delete by `deleteHeldBlocksIn` in that transaction, so a
 * step that rolls back deletes no row. A block is deleted when its
 * `block_slot` is at or below the boundary and the queue table has no node
 * row for its header, or when it is past the horizon and the queue table has
 * no row for its header that outlives the boundary. While the queue table
 * holds a row the node could not decode, nothing is deleted; settling still
 * sets `landed`, which only keeps a block. The hook returns how many blocks
 * it deleted.
 */
export const blockRetention = (
  options: BlockRetentionOptions,
): BlockRetention => {
  const horizonMs = Math.max(
    options.retentionDays * RETENTION_MS_PER_DAY,
    options.maturityMs * MATURITY_PERIODS_KEPT,
  );
  return {
    hook: {
      kind: "retention",
      table: "committee_blocks",
      apply: async ({ tx, boundarySlot }) => {
        await tx.exec(LOCK_BLOCK_WRITES);
        const remove = (headerHashes: readonly Buffer[]) =>
          deleteHeldBlocksIn(
            (sql, params) => tx.query(sql, params),
            options.blobs,
            headerHashes,
            options.isNamed,
          );
        const undecoded = await holdsUndecodedQueueRow(tx);
        const settled = await settle(tx, boundarySlot, undecoded, remove);
        if (undecoded) return settled;
        const { slotLength } = await options.slotTime();
        return (
          settled +
          (await expire(
            tx,
            boundarySlot,
            horizonSlot(boundarySlot, slotLength, horizonMs),
            remove,
          ))
        );
      },
    },
    floor: UNSETTLED_FLOOR,
  };
};
