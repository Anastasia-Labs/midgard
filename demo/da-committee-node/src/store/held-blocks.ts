import type { DaBlobRef } from "@al-ft/midgard-core/da-messages";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type { Pool, PoolClient } from "pg";

import { deleteHeldBlocksIn } from "./delete-blocks.js";
import {
  HELD_BLOCK_BY_HEADER,
  type HeldManifestRow,
  manifestOf,
} from "./held-block-manifest.js";
import type { PostgresStoreInstanceLock } from "./postgres.instance-lock.js";
import { fencedTransaction } from "./postgres.schema.js";

/** A block the member holds, as its row and blob list record it. */
export interface HeldBlock {
  readonly header: Buffer;
  readonly commitment: Buffer;
  /** The member's own signature; `null` for a block held by backfill. */
  readonly signature: Buffer | null;
  /** The `block_time_ms` covered by `signature`, or `null` for backfill. */
  readonly signedBlockTimeMs: bigint | null;
  /** Whether the header has landed on L1. */
  readonly landed: boolean;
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
  | {
      readonly kind: "sign";
      readonly blockTimeMs: bigint;
      readonly sign: () => Promise<Uint8Array>;
    }
  | { readonly kind: "landed" };

export type HoldResult =
  /** The row was written now (or re-signed for a newer `blockTimeMs`). `signature` is `null` for backfill. */
  | { readonly kind: "held"; readonly signature: Buffer | null }
  /** A row with this commitment already stood (for the same `blockTimeMs` or already landed); its signature, never a new one. */
  | { readonly kind: "already_held"; readonly signature: Buffer | null }
  /** A row with another commitment stands. Nothing was signed or written. */
  | { readonly kind: "other_commitment" }
  /** The header can no longer land. Nothing was signed or written. */
  | { readonly kind: "cannot_land" };

type StoredBlockRow = {
  readonly commitment: Buffer;
  readonly signature: Buffer | null;
  readonly signed_block_time_ms: string | null;
  readonly landed: boolean;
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
 * hold finish. A hold looks for the row under the block write lock
 * before it signs, so the member signs one commitment per header hash, and a
 * repeated hold returns the stored signature.
 */
export class HeldBlocks {
  readonly #pool: Pool;
  readonly #blobs: DaBlobStore;
  readonly #lock: PostgresStoreInstanceLock;

  constructor(pool: Pool, blobs: DaBlobStore, lock: PostgresStoreInstanceLock) {
    this.#pool = pool;
    this.#blobs = blobs;
    this.#lock = lock;
  }

  /** The held block with this header hash, or `undefined`. */
  async lookup(headerHash: Uint8Array): Promise<HeldBlock | undefined> {
    const {
      rows: [row],
    } = await this.#pool.query<StoredBlockRow & HeldManifestRow>(
      `SELECT b.header, b.commitment, b.signature, b.signed_block_time_ms, b.landed, refs.* ${HELD_BLOCK_BY_HEADER}`,
      [headerHash],
    );
    return row === undefined
      ? undefined
      : {
          ...manifestOf(row),
          commitment: row.commitment,
          signature: row.signature,
          signedBlockTimeMs:
            row.signed_block_time_ms === null
              ? null
              : BigInt(row.signed_block_time_ms),
          landed: row.landed,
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
   * Re-signs an already-held unlanded block for an updated `blockTimeMs` under
   * the block write lock, without rewriting its blobs. Returns `already_held`
   * when already signed for `blockTimeMs` or already landed.
   */
  async resign(
    input: Readonly<{
      headerHash: Uint8Array;
      commitment: Uint8Array;
      blockSlot: bigint;
      blockTimeMs: bigint;
    }>,
    sign: () => Promise<Uint8Array>,
  ): Promise<HoldResult> {
    return this.#transaction(async (client) => {
      if (await cannotLand(client, input.blockSlot)) {
        return { kind: "cannot_land" };
      }
      const { rows } = await client.query<StoredBlockRow>(
        "SELECT commitment, signature, signed_block_time_ms, landed FROM committee_blocks WHERE header_hash = $1",
        [input.headerHash],
      );
      const stored = rows[0];
      if (stored === undefined || !stored.commitment.equals(input.commitment)) {
        return { kind: "other_commitment" };
      }
      if (
        stored.landed ||
        stored.signature === null ||
        stored.signed_block_time_ms === null ||
        BigInt(stored.signed_block_time_ms) === input.blockTimeMs
      ) {
        return { kind: "already_held", signature: stored.signature };
      }
      const signature = Buffer.from(await sign());
      await client.query(
        `UPDATE committee_blocks
            SET signature = $2,
                signed_block_time_ms = $3,
                block_slot = GREATEST(block_slot, $4)
          WHERE header_hash = $1`,
        [input.headerHash, signature, input.blockTimeMs, input.blockSlot],
      );
      return { kind: "held", signature };
    });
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
    await this.#transaction((client) =>
      deleteHeldBlocksIn(
        async (sql, params) => (await client.query(sql, params)).rows,
        this.#blobs,
        [Buffer.from(headerHash)],
        isNamed,
      ),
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
    if (ids.length === 0) return [];
    return this.#transaction(async (client) => {
      const held = await this.#heldOf(client, ids);
      const deleted = ids.filter(
        (id) => !held.has(id.toString("hex")) && !isNamed(id),
      );
      for (const id of deleted) {
        this.#blobs.removeSync(id);
      }
      return deleted;
    });
  }

  /**
   * Finishes what a stop left in `pending/`: a file a block row names is
   * moved into the store, which is a stop between a hold's commit and its
   * moves; every other file is deleted. Runs at start, before any block is
   * collected. The store itself is not listed.
   */
  async recoverPending(): Promise<void> {
    await this.#transaction(async (client) => {
      const pending = await this.#blobs.listPending();
      const held = await this.#heldOf(client, pending);
      for (const blobId of pending) {
        if (held.has(blobId.toString("hex"))) {
          await this.#blobs.move(blobId);
        } else {
          this.#blobs.removeSync(blobId);
        }
      }
      await this.#blobs.removePendingStrays();
    });
  }

  /** The hex ids of `blobIds` that some row names. */
  async #heldOf(
    client: PoolClient,
    blobIds: readonly Buffer[],
  ): Promise<Set<string>> {
    if (blobIds.length === 0) {
      return new Set();
    }
    const { rows } = await client.query<{ blob_id: Buffer }>(
      `SELECT asked.blob_id FROM unnest($1::bytea[]) AS asked(blob_id)
        WHERE EXISTS (SELECT 1 FROM committee_block_blobs held
                       WHERE held.blob_id = asked.blob_id)`,
      [blobIds],
    );
    return new Set(rows.map((row) => row.blob_id.toString("hex")));
  }

  async #holdRow(
    client: PoolClient,
    block: BlockToHold,
    proof: HoldProof,
  ): Promise<HoldResult> {
    if (proof.kind === "sign" && (await cannotLand(client, block.blockSlot))) {
      return { kind: "cannot_land" };
    }
    const { rows } = await client.query<StoredBlockRow>(
      "SELECT commitment, signature, signed_block_time_ms, landed FROM committee_blocks WHERE header_hash = $1",
      [block.headerHash],
    );
    const stored = rows[0];
    if (stored !== undefined) {
      if (!stored.commitment.equals(block.commitment)) {
        return { kind: "other_commitment" };
      }
      if (
        proof.kind === "sign" &&
        !stored.landed &&
        stored.signature !== null &&
        stored.signed_block_time_ms !== null &&
        BigInt(stored.signed_block_time_ms) !== proof.blockTimeMs
      ) {
        const signature = Buffer.from(await proof.sign());
        await client.query(
          `UPDATE committee_blocks
              SET signature = $2,
                  signed_block_time_ms = $3,
                  block_slot = GREATEST(block_slot, $4)
            WHERE header_hash = $1`,
          [block.headerHash, signature, proof.blockTimeMs, block.blockSlot],
        );
        return { kind: "held", signature };
      }
      return { kind: "already_held", signature: stored.signature };
    }
    const signature =
      proof.kind === "sign" ? Buffer.from(await proof.sign()) : null;
    const signedBlockTimeMs = proof.kind === "sign" ? proof.blockTimeMs : null;
    await client.query(
      `INSERT INTO committee_blocks
         (header_hash, header, commitment, signature, signed_block_time_ms, block_slot, landed)
       VALUES ($1, $2, $3, $4, $5, $6, $7)`,
      [
        block.headerHash,
        block.header,
        block.commitment,
        signature,
        signedBlockTimeMs,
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
    return fencedTransaction(this.#pool, this.#lock, run, true);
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
