import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";
import {
  DA_L1_READ_PAGE_ROWS,
  DA_WANTED_HEADERS_MAX,
} from "@al-ft/midgard-core/da-blob";
import type {
  FactStore,
  FollowStatus,
  SqlRow,
} from "@al-ft/midgard-l1-follower";

import { COMMITTEE_QUEUE_TABLE } from "./follower/queue-table.js";

/** A header in the state queue that the member does not hold as it landed. */
export type WantedHeader = Readonly<{
  /** Lowercase hex, as the queue table stores it. */
  headerHash: string;
  /**
   * The creation slot of the first queue row that put the header on the
   * list. It orders the list; it says nothing about finality.
   */
  createdSlot: number;
}>;

/**
 * What one step did. `rows` counts the queue rows its page reads returned.
 * `list_full`: the wanted list is full and the comparison stopped where it
 * is; it goes on from there once the list has room.
 */
export type LandingStep =
  | Readonly<{
      kind: "waiting";
      reason: "behind_tip" | "rebuilding" | "no_cursor";
    }>
  | Readonly<{ kind: "list_full"; rows: number }>
  | Readonly<{ kind: "compared"; rows: number }>;

/**
 * The header's node rows in the queue table: none, all spent, or one
 * unspent, with the commitment it carries (`commitment_hash_v1`) and whether
 * it is final: created at or below the follower's prune boundary, so no
 * rollback takes it back.
 */
export type QueueRowState =
  | Readonly<{ kind: "none" }>
  | Readonly<{ kind: "spent" }>
  | Readonly<{
      kind: "unspent";
      createdSlot: number;
      daCommitment: Buffer;
      final: boolean;
    }>;

type QueueRow = Readonly<{
  createdSlot: number;
  txHash: Buffer;
  outputIndex: number;
  headerHash: string;
  daCommitment: string;
  commitment: Buffer | null;
}>;

// A node row's header hash and commitment are the decoder's lowercase hex;
// the block table keys on the hash's bytes.
const PAGE_SELECT = `SELECT q.created_slot, q.tx_hash, q.output_index, q.header_hash, q.da_commitment, b.commitment
  FROM ${COMMITTEE_QUEUE_TABLE} q
  LEFT JOIN committee_blocks b ON b.header_hash = decode(q.header_hash, 'hex')
 WHERE q.kind = 'node' AND `;
const PAGE_ORDER =
  " ORDER BY q.created_slot, q.tx_hash, q.output_index LIMIT ?";
const FIRST_PAGE = `${PAGE_SELECT}q.created_slot > ?${PAGE_ORDER}`;
const NEXT_PAGE = `${PAGE_SELECT}q.created_slot >= ? AND (q.created_slot, q.tx_hash, q.output_index) > (?, ?, ?)${PAGE_ORDER}`;

const HEADER_ROWS = `SELECT q.da_commitment, q.spent_slot, q.created_slot, c.pruned_through_slot
  FROM ${COMMITTEE_QUEUE_TABLE} q
  LEFT JOIN l1_follower_cursor c ON 1 = 1
 WHERE q.header_hash = ? AND q.kind = 'node'`;

const integer = (value: unknown): number => {
  const parsed = Number(value);
  if (!Number.isSafeInteger(parsed))
    throw new Error(`landing: not an integer: ${String(value)}`);
  return parsed;
};

const text = (value: unknown): string => {
  if (typeof value !== "string")
    throw new Error(`landing: not text: ${typeof value}`);
  return value;
};

const bytes = (value: unknown): Buffer => {
  if (!(value instanceof Uint8Array))
    throw new Error(`landing: not bytes: ${typeof value}`);
  return Buffer.from(value);
};

const toQueueRow = (row: SqlRow): QueueRow => ({
  createdSlot: integer(row.created_slot),
  txHash: bytes(row.tx_hash),
  outputIndex: integer(row.output_index),
  headerHash: text(row.header_hash),
  daCommitment: text(row.da_commitment),
  commitment:
    row.commitment === null || row.commitment === undefined
      ? null
      : bytes(row.commitment),
});

/** Whether the member holds the header with the commitment that landed. */
const held = (row: QueueRow): boolean =>
  row.commitment !== null &&
  midgardBlake2b256([row.commitment]).equals(
    Buffer.from(row.daCommitment, "hex"),
  );

/**
 * The member's landing comparison: it compares the state queue's node rows
 * with the blocks the member holds and keeps the wanted list, the headers in
 * the queue it does not hold with the commitment that landed. Root rows are
 * not compared: the root carries the confirmed header, which has left the
 * queue.
 *
 * Its position and the list are in memory, so a new instance compares the
 * whole queue once. The position is the creation slot through which every
 * node row has been compared, and the follower's generation when the step
 * that moved it began. A rollback or a store reset since that generation
 * steps it back to the slot the follower went back to; a reset goes back to
 * the origin. A rollback can also bring back a row created before that slot
 * and spent after it; its header is on the list already, or held.
 *
 * It writes nothing. The caller runs one step at a time.
 */
export class LandingComparison {
  readonly #store: Pick<FactStore, "transaction" | "rewindsSince">;
  #through = 0;
  #generation: number | null = null;
  readonly #wanted = new Map<string, number>();

  constructor(store: Pick<FactStore, "transaction" | "rewindsSince">) {
    this.#store = store;
  }

  /** Headers on the wanted list. */
  get wantedCount(): number {
    return this.#wanted.size;
  }

  /** Whether the list is full, which stops the comparison. */
  get listFull(): boolean {
    return this.#wanted.size >= DA_WANTED_HEADERS_MAX;
  }

  /**
   * Compares the node rows created after the position, a page at a time,
   * and moves the position past every slot whose rows it compared. Reads
   * nothing while the follower is behind the tip or rebuilding its store.
   */
  async step(
    status: Pick<FollowStatus, "atTip" | "replaying">,
  ): Promise<LandingStep> {
    if (status.replaying) return { kind: "waiting", reason: "rebuilding" };
    if (!status.atTip) return { kind: "waiting", reason: "behind_tip" };
    if (this.listFull) return { kind: "list_full", rows: 0 };
    const since = await this.#store.rewindsSince(this.#generation);
    if (since === null) return { kind: "waiting", reason: "no_cursor" };
    if (since.target !== null)
      this.#through = Math.min(this.#through, since.target.slot);
    this.#generation = since.generation;

    let rows = 0;
    let last: QueueRow | null = null;
    for (;;) {
      const page = await this.#page(last);
      rows += page.length;
      for (const row of page) {
        // Every row of an earlier slot has been compared.
        this.#through = Math.max(this.#through, row.createdSlot - 1);
        if (held(row)) continue;
        const slot = this.#wanted.get(row.headerHash);
        if (slot === undefined && this.listFull)
          return { kind: "list_full", rows };
        if (slot === undefined || row.createdSlot < slot)
          this.#wanted.set(row.headerHash, row.createdSlot);
      }
      last = page.at(-1) ?? last;
      if (page.length < DA_L1_READ_PAGE_ROWS) {
        if (last !== null)
          this.#through = Math.max(this.#through, last.createdSlot);
        return { kind: "compared", rows };
      }
    }
  }

  /** The `count` oldest wanted headers, oldest first. */
  oldestWanted(count: number): readonly WantedHeader[] {
    return [...this.#wanted]
      .map(([headerHash, createdSlot]) => ({ headerHash, createdSlot }))
      .sort(
        (a, b) =>
          a.createdSlot - b.createdSlot ||
          (a.headerHash < b.headerHash ? -1 : 1),
      )
      .slice(0, count);
  }

  /** Takes a header (lowercase hex) off the wanted list. */
  removeWanted(headerHash: string): void {
    this.#wanted.delete(headerHash);
  }

  /**
   * The header's node rows in the queue table, read by its hash (lowercase
   * hex). The root row is not counted: it carries the confirmed header.
   */
  async queueRow(headerHash: string): Promise<QueueRowState> {
    const rows = await this.#store.transaction("read", (tx) =>
      tx.query(HEADER_ROWS, [headerHash]),
    );
    if (rows.length === 0) return { kind: "none" };
    const unspent = rows.find(
      (row) => row.spent_slot === null || row.spent_slot === undefined,
    );
    if (unspent === undefined) return { kind: "spent" };
    const boundary = unspent.pruned_through_slot;
    return {
      kind: "unspent",
      createdSlot: integer(unspent.created_slot),
      daCommitment: Buffer.from(text(unspent.da_commitment), "hex"),
      final:
        boundary !== null &&
        boundary !== undefined &&
        integer(unspent.created_slot) <= integer(boundary),
    };
  }

  async #page(after: QueueRow | null): Promise<readonly QueueRow[]> {
    const rows = await this.#store.transaction("read", (tx) =>
      after === null
        ? tx.query(FIRST_PAGE, [this.#through, DA_L1_READ_PAGE_ROWS])
        : tx.query(NEXT_PAGE, [
            after.createdSlot,
            after.createdSlot,
            after.txHash,
            after.outputIndex,
            DA_L1_READ_PAGE_ROWS,
          ]),
    );
    return rows.map(toQueueRow);
  }
}
