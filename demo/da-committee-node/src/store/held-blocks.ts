import type { DaBlobRef } from "@al-ft/midgard-core/da-messages";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import {
  openPostgresBackend,
  type SqlBackend,
} from "@al-ft/midgard-l1-follower";
import type { Pool, PoolClient } from "pg";

import { deleteHeldBlocksIn } from "./delete-blocks.js";

/**
 * First key of the two-key advisory lock a hold takes on its header hash.
 * No other two-key lock on the store's database uses it, and the two-key
 * space is apart from the one-key locks (the instance lock, the follower's
 * writer lease).
 */
const HOLD_LOCK_SPACE = 1_684_103_524;

/** A block the member holds, as its row and blob list record it. */
export interface HeldBlock {
  readonly header: Buffer;
  readonly commitment: Buffer;
  /** The member's own signature; `null` for a block held by backfill. */
  readonly signature: Buffer | null;
  /** The block's blobs in manifest order. */
  readonly blobs: readonly DaBlobRef[];
}

/** A block whose blob files the caller has written to `pending/`. */
export interface BlockToHold {
  readonly headerHash: Uint8Array;
  readonly header: Uint8Array;
  readonly commitment: Uint8Array;
  readonly blockSlot: bigint;
  /** The blobs in manifest order. */
  readonly blobs: readonly DaBlobRef[];
}

/**
 * Why the member may hold the block: it signs the commitment now, or L1
 * already carries the header with this commitment (backfill), which needs no
 * signature.
 */
export type HoldProof =
  | { readonly kind: "sign"; readonly sign: () => Promise<Uint8Array> }
  | { readonly kind: "landed" };

export type HoldResult =
  /** The row was written now. `signature` is `null` for backfill. */
  | { readonly kind: "held"; readonly signature: Buffer | null }
  /** A row with this commitment already stood; its signature, never a new one. */
  | { readonly kind: "already_held"; readonly signature: Buffer | null }
  /** A row with another commitment stands. Nothing was signed or written. */
  | { readonly kind: "other_commitment" }
  /** The header can no longer land. Nothing was signed or written. */
  | { readonly kind: "cannot_land" };

type StoredBlock = Pick<HeldBlock, "commitment" | "signature">;

type HeldBlockRow = StoredBlock & {
  readonly header: Buffer;
  readonly blob_id: Buffer | null;
  readonly byte_length: number | null;
};

/**
 * The blocks the member holds: one `committee_blocks` row each, its blob
 * list in `committee_block_blobs`, and the blob files in a `DaBlobStore`.
 *
 * A hold writes in this order: the caller has written and synced every blob
 * file in `pending/`; the hold syncs `pending/`, writes the row, its
 * signature and its blob list in one transaction, and then moves the files
 * into the store. So a signature is returned only once its block is on disk,
 * and a stop at any point leaves files that `recoverPending` and a repeated
 * hold finish. A hold looks for the row under a lock on the header hash
 * before it signs, so the member signs one commitment per header hash, and a
 * repeated hold returns the stored signature.
 */
export class HeldBlocks {
  readonly #pool: Pool;
  readonly #blobs: DaBlobStore;
  /** The same pool, as the follower's transactions over it. */
  readonly #sql: SqlBackend;

  constructor(pool: Pool, blobs: DaBlobStore) {
    this.#pool = pool;
    this.#blobs = blobs;
    this.#sql = openPostgresBackend({ pool });
  }

  /** The held block with this header hash, or `undefined`. */
  async lookup(headerHash: Uint8Array): Promise<HeldBlock | undefined> {
    const { rows } = await this.#pool.query<HeldBlockRow>(
      `SELECT b.header, b.commitment, b.signature, l.blob_id, l.byte_length
         FROM committee_blocks b
         LEFT JOIN committee_block_blobs l ON l.header_hash = b.header_hash
        WHERE b.header_hash = $1
        ORDER BY l.position`,
      [headerHash],
    );
    const first = rows[0];
    if (first === undefined) {
      return undefined;
    }
    return {
      header: first.header,
      commitment: first.commitment,
      signature: first.signature,
      blobs: rows.flatMap((row) =>
        row.blob_id === null || row.byte_length === null
          ? []
          : [{ blobId: row.blob_id, byteLength: row.byte_length }],
      ),
    };
  }

  /**
   * Holds `block`. A signing hold refuses a header whose `block_slot` is at
   * or below the follower's prune boundary: it can no longer land, and
   * retention has already passed it. A backfill hold is for a header that
   * landed, which retention keeps by its own rule, so it skips that check.
   * Either kind finds a standing row first and never writes a second one: a
   * backfill hold leaves a signed row as it is, and a signing hold returns a
   * backfilled row's `null` signature without signing.
   */
  async hold(block: BlockToHold, proof: HoldProof): Promise<HoldResult> {
    await this.#blobs.syncPending();
    const result = await this.#transaction((client) =>
      this.#holdRow(client, block, proof),
    );
    if (result.kind === "held" || result.kind === "already_held") {
      for (const blob of block.blobs) {
        await this.#blobs.move(blob.blobId);
      }
    }
    return result;
  }

  /**
   * Deletes the block's row and blob list, and first the files of the blobs
   * no other row names and `isNamed` does not name, by the rule retention
   * deletes with (`deleteHeldBlocksIn`), in a write transaction of its own.
   * A stop before the rows go leaves them, and the same call again finishes
   * the job.
   */
  async delete(
    headerHash: Uint8Array,
    isNamed: (blobId: Buffer) => boolean,
  ): Promise<void> {
    await this.#sql.transaction("write", (tx) =>
      deleteHeldBlocksIn(tx, this.#blobs, [Buffer.from(headerHash)], isNamed),
    );
  }

  /**
   * Deletes the files of the blobs no row names and `isNamed` does not name,
   * by the rule `delete` follows: the rows are read first, then `isNamed` is
   * asked and the files unlinked in one synchronous step. For blobs the
   * member stops keeping before or apart from any block it holds. Returns
   * the ids whose files it deleted.
   */
  async deleteUnheld(
    blobIds: readonly Uint8Array[],
    isNamed: (blobId: Buffer) => boolean,
  ): Promise<Buffer[]> {
    const ids = blobIds.map((blobId) => Buffer.from(blobId));
    const held = await this.#heldOf(ids);
    const deleted = ids.filter(
      (id) => !held.has(id.toString("hex")) && !isNamed(id),
    );
    for (const id of deleted) {
      this.#blobs.removeSync(id);
    }
    return deleted;
  }

  /**
   * Finishes what a stop left in `pending/`: a file a block row names is
   * moved into the store, which is a stop between a hold's commit and its
   * moves; every other file is deleted. Runs at start, before any block is
   * collected. The store itself is not listed.
   */
  async recoverPending(): Promise<void> {
    const pending = await this.#blobs.listPending();
    const held = await this.#heldOf(pending);
    for (const blobId of pending) {
      if (held.has(blobId.toString("hex"))) {
        await this.#blobs.move(blobId);
      } else {
        this.#blobs.removeSync(blobId);
      }
    }
    await this.#blobs.removePendingStrays();
  }

  /** The hex ids of `blobIds` that some row names. */
  async #heldOf(blobIds: readonly Buffer[]): Promise<Set<string>> {
    if (blobIds.length === 0) {
      return new Set();
    }
    const { rows } = await this.#pool.query<{ blob_id: Buffer }>(
      `SELECT DISTINCT blob_id FROM committee_block_blobs
        WHERE blob_id = ANY($1::bytea[])`,
      [blobIds],
    );
    return new Set(rows.map((row) => row.blob_id.toString("hex")));
  }

  async #holdRow(
    client: PoolClient,
    block: BlockToHold,
    proof: HoldProof,
  ): Promise<HoldResult> {
    // Its own statement, so every later read sees a row a concurrent hold
    // committed while this one waited.
    await client.query("SELECT pg_advisory_xact_lock($1, $2)", [
      HOLD_LOCK_SPACE,
      Buffer.from(block.headerHash).readInt32BE(0),
    ]);
    if (proof.kind === "sign" && (await cannotLand(client, block.blockSlot))) {
      return { kind: "cannot_land" };
    }
    const { rows } = await client.query<StoredBlock>(
      "SELECT commitment, signature FROM committee_blocks WHERE header_hash = $1",
      [block.headerHash],
    );
    const stored = rows[0];
    if (stored !== undefined) {
      return stored.commitment.equals(block.commitment)
        ? { kind: "already_held", signature: stored.signature }
        : { kind: "other_commitment" };
    }
    const signature =
      proof.kind === "sign" ? Buffer.from(await proof.sign()) : null;
    await client.query(
      `INSERT INTO committee_blocks
         (header_hash, header, commitment, signature, block_slot, landed)
       VALUES ($1, $2, $3, $4, $5, $6)`,
      [
        block.headerHash,
        block.header,
        block.commitment,
        signature,
        block.blockSlot,
        proof.kind === "landed",
      ],
    );
    await client.query(
      `INSERT INTO committee_block_blobs
         (header_hash, position, blob_id, byte_length)
       SELECT $1, (b.ordinality - 1)::smallint, b.blob_id, b.byte_length
         FROM unnest($2::bytea[], $3::integer[])
           WITH ORDINALITY AS b (blob_id, byte_length, ordinality)`,
      [
        block.headerHash,
        block.blobs.map((blob) => blob.blobId),
        block.blobs.map((blob) => blob.byteLength),
      ],
    );
    return { kind: "held", signature };
  }

  async #transaction<T>(run: (client: PoolClient) => Promise<T>): Promise<T> {
    const client = await this.#pool.connect();
    try {
      await client.query("BEGIN");
      const result = await run(client);
      await client.query("COMMIT");
      return result;
    } catch (error) {
      await client.query("ROLLBACK").catch(() => undefined);
      throw error;
    } finally {
      client.release();
    }
  }
}

/** Whether `blockSlot` is at or below the follower's prune boundary. Before
 * the follower has a cursor nothing has been pruned. */
const cannotLand = async (
  client: PoolClient,
  blockSlot: bigint,
): Promise<boolean> => {
  const { rows } = await client.query<{ pruned_through_slot: string }>(
    "SELECT pruned_through_slot FROM l1_follower_cursor",
  );
  const boundary = rows[0]?.pruned_through_slot;
  return boundary !== undefined && blockSlot <= BigInt(boundary);
};
