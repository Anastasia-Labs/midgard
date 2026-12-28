import { randomBytes } from "node:crypto";
import { existsSync } from "node:fs";
import { mkdtemp } from "node:fs/promises";
import { join } from "node:path";

import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { openPostgresFactStore } from "@al-ft/midgard-l1-follower";
import { Pool } from "pg";
import { afterAll, expect, inject } from "vitest";

import {
  type BlockToHold,
  HeldBlocks,
  type HoldProof,
} from "../../src/store/held-blocks.js";
import {
  closeTestCommitteeStore,
  openTestCommitteeStore,
  testStoreDatabase,
  testStoreFor,
} from "./committee-store.js";
import { endPoolSessions } from "./postgres-database.js";

/** The follower's prune boundary in every held-blocks database. */
export const PRUNE_BOUNDARY = 1_000n;

const pools = new Set<Pool>();

afterAll(async () => {
  const closing = [...pools];
  pools.clear();
  await Promise.all(closing.map(endPoolSessions));
});

/**
 * A committee store database, left open for the file as a running node
 * keeps it, whose follower is initialized at slot `PRUNE_BOUNDARY`: the
 * follower sets its prune boundary to its origin slot.
 */
export const openHeldBlocksDatabase = async (): Promise<string> => {
  const database = await testStoreDatabase();
  const store = await openTestCommitteeStore(database);
  const follower = openPostgresFactStore({
    securityParameter: 10,
    trackedSet: {
      addresses: new Set(),
      paymentCredentials: new Set(),
      policies: new Set(),
    },
    connection: { connectionString: database.url, maxConnections: 2 },
    writerLease: async () => store.instanceLock.followerWriterLease(),
  });
  try {
    await expect(follower.start()).resolves.toMatchObject({ kind: "ready" });
    await expect(
      follower.initialize({
        point: { slot: Number(PRUNE_BOUNDARY), hash: Buffer.alloc(32, 0x07) },
        height: 1,
      }),
    ).resolves.toMatchObject({ kind: "initialized" });
  } finally {
    await follower.close();
  }
  return database.url;
};

/** The same initialized database, ready for a worker to own. */
export const closedHeldBlocksDatabase = async (): Promise<string> => {
  const url = await openHeldBlocksDatabase();
  await closeTestCommitteeStore(testStoreFor(url));
  return url;
};

/** A pool on `url`, ended after the file. */
export const testPool = (url: string): Pool => {
  const pool = new Pool({ connectionString: url, max: 2 });
  pools.add(pool);
  return pool;
};

/** A process's view of the held blocks: its own pool and blob store. Opening
 * it again on the same database and root is a restart. */
export const openHeldBlocks = (url: string, blobs: DaBlobStore): HeldBlocks =>
  new HeldBlocks(testPool(url), blobs, testStoreFor(url).instanceLock);

/** An empty blob root. */
export const blobRoot = (): Promise<string> =>
  mkdtemp(join(inject("tempRoot"), "held-blocks-"));

export interface TestBlob {
  readonly id: Buffer;
  readonly bytes: Buffer;
}

export const testBlob = (size = 1_024): TestBlob => {
  const bytes = randomBytes(size);
  return { id: daBlobId(bytes), bytes };
};

/** A block over `blobs` with a fresh header hash and commitment. */
export const testBlock = (
  blobs: readonly TestBlob[],
  blockSlot = PRUNE_BOUNDARY + 1n,
): BlockToHold => ({
  headerHash: randomBytes(28),
  header: randomBytes(48),
  commitment: randomBytes(40),
  blockSlot,
  blobs: blobs.map((blob) => ({
    blobId: blob.id,
    byteLength: blob.bytes.length,
  })),
});

/** Writes every blob to `pending/`, as the member does when it receives it. */
export const writePending = async (
  store: DaBlobStore,
  blobs: readonly TestBlob[],
): Promise<void> => {
  for (const blob of blobs) {
    await store.writePending(blob.id, blob.bytes);
  }
};

/** A signing proof that returns a different signature on each call and
 * counts its calls. `release`, when given, is awaited before it returns. */
export const countingSigner = (release?: Promise<void>, blockTimeMs = 0n) => {
  const signer = {
    calls: 0,
    proof: {
      kind: "sign",
      blockTimeMs,
      sign: async () => {
        signer.calls += 1;
        const signature = randomBytes(64);
        await release;
        return signature;
      },
    } satisfies HoldProof,
  };
  return signer;
};

export const BACKFILL: HoldProof = { kind: "landed" };

export const storePath = (root: string, blobId: Uint8Array): string => {
  const name = Buffer.from(blobId).toString("hex");
  return join(root, name.slice(0, 4), name);
};

export const pendingPath = (root: string, blobId: Uint8Array): string =>
  join(root, "pending", Buffer.from(blobId).toString("hex"));

/** Every blob is in the store and none is left in `pending/`. */
export const expectStored = (root: string, blobs: readonly TestBlob[]) => {
  for (const blob of blobs) {
    expect(existsSync(storePath(root, blob.id))).toBe(true);
    expect(existsSync(pendingPath(root, blob.id))).toBe(false);
  }
};

/** No file of any blob, in the store or in `pending/`. */
export const expectGone = (root: string, blobs: readonly TestBlob[]) => {
  for (const blob of blobs) {
    expect(existsSync(storePath(root, blob.id))).toBe(false);
    expect(existsSync(pendingPath(root, blob.id))).toBe(false);
  }
};

/** The rows the database holds for `headerHash`. */
export const rowsFor = async (pool: Pool, headerHash: Uint8Array) => {
  const { rows } = await pool.query<{ blocks: number; blobs: number }>(
    `SELECT
       (SELECT count(*)::int FROM committee_blocks WHERE header_hash = $1) AS blocks,
       (SELECT count(*)::int FROM committee_block_blobs WHERE header_hash = $1) AS blobs`,
    [headerHash],
  );
  return rows[0];
};

export class Stop extends Error {}

/**
 * A blob store that stops the process at a chosen point by throwing `Stop`:
 * after syncing `pending/`, before the move numbered `movesBeforeStop`, or
 * right after the removal numbered `removalsBeforeStop`.
 */
export class StoppingBlobStore extends DaBlobStore {
  readonly #stop: {
    readonly afterSync?: boolean;
    movesBeforeStop?: number;
    removalsBeforeStop?: number;
  };

  constructor(
    root: string,
    stop: {
      readonly afterSync?: boolean;
      readonly movesBeforeStop?: number;
      readonly removalsBeforeStop?: number;
    },
  ) {
    super(root);
    this.#stop = { ...stop };
  }

  override async syncPending(): Promise<void> {
    await super.syncPending();
    if (this.#stop.afterSync === true) {
      throw new Stop("stopped after syncing pending/");
    }
  }

  override async move(blobId: Uint8Array): Promise<void> {
    if (this.#stop.movesBeforeStop !== undefined) {
      if (this.#stop.movesBeforeStop === 0) {
        throw new Stop("stopped before a move");
      }
      this.#stop.movesBeforeStop -= 1;
    }
    await super.move(blobId);
  }

  override removeSync(blobId: Uint8Array): void {
    super.removeSync(blobId);
    if (this.#stop.removalsBeforeStop !== undefined) {
      this.#stop.removalsBeforeStop -= 1;
      if (this.#stop.removalsBeforeStop === 0) {
        throw new Stop("stopped after a removal");
      }
    }
  }
}
