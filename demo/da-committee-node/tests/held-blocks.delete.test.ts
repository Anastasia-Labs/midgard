import { existsSync } from "node:fs";
import { readdir, writeFile } from "node:fs/promises";
import { join } from "node:path";

import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type { Pool } from "pg";
import { beforeAll, describe, expect, it, vi } from "vitest";

import type { BlockToHold } from "../src/store/held-blocks.js";
import {
  blobRoot,
  countingSigner,
  expectGone,
  expectStored,
  openHeldBlocks,
  openHeldBlocksDatabase,
  pendingPath,
  rowsFor,
  Stop,
  StoppingBlobStore,
  type TestBlob,
  testBlob,
  testBlock,
  testPool,
  writePending,
} from "./helpers/held-blocks.js";

let url: string;
let observer: Pool;

beforeAll(async () => {
  url = await openHeldBlocksDatabase();
  observer = testPool(url);
});

/** A member with each list of blobs held as one signed block. */
const memberHolding = async (...blockBlobs: (readonly TestBlob[])[]) => {
  const root = await blobRoot();
  const store = new DaBlobStore(root);
  const blocks = openHeldBlocks(url, store);
  const held: BlockToHold[] = [];
  for (const blobs of blockBlobs) {
    await writePending(store, blobs);
    const block = testBlock(blobs);
    expect((await blocks.hold(block, countingSigner().proof)).kind).toBe(
      "held",
    );
    held.push(block);
  }
  return { root, blocks, held };
};

const nothingNamed = () => false;

describe("deleting a held block", () => {
  it("keeps a blob another block names, and deletes it with the last block that names it", async () => {
    const shared = testBlob();
    const onlyFirst = testBlob();
    const onlySecond = testBlob();
    const {
      root,
      blocks,
      held: [first, second],
    } = await memberHolding([shared, onlyFirst], [onlySecond, shared]);

    await blocks.delete(first.headerHash, nothingNamed);
    expectGone(root, [onlyFirst]);
    expectStored(root, [shared, onlySecond]);
    expect(await blocks.lookup(first.headerHash)).toBeUndefined();
    expect(await rowsFor(observer, first.headerHash)).toEqual({
      blocks: 0,
      blobs: 0,
    });
    expect(await blocks.lookup(second.headerHash)).toBeDefined();

    await blocks.delete(second.headerHash, nothingNamed);
    expectGone(root, [shared, onlySecond]);
    expect(await rowsFor(observer, second.headerHash)).toEqual({
      blocks: 0,
      blobs: 0,
    });
  });

  it.each(["retention", "release"])(
    "orders %s against a hold adopting the last shared file",
    async (kind) => {
      const blob = testBlob();
      const {
        root,
        blocks,
        held: [old],
      } = await memberHolding([blob]);
      const next = testBlock([blob]);
      if (kind === "release") {
        await blocks.delete(old.headerHash, () => true);
      }

      // Pause the hold with its prospective reference still invisible to other
      // transactions. A concurrent release must not act on an old snapshot.
      let finish!: () => void;
      const signer = countingSigner(
        new Promise<void>((resolve) => {
          finish = resolve;
        }),
      );
      const hold = blocks.hold(next, signer.proof);
      await vi.waitFor(() => expect(signer.calls).toBe(1));
      const removing =
        kind === "release"
          ? blocks.deleteUnheld([blob.id], nothingNamed)
          : blocks.delete(old.headerHash, nothingNamed);
      try {
        await vi.waitFor(async () => {
          const { rows } = await observer.query(
            "SELECT 1 FROM pg_stat_activity WHERE datname = current_database() AND wait_event_type = 'Lock'",
          );
          expect(rows.length).toBeGreaterThan(0);
        });
      } finally {
        finish();
      }
      await removing;
      await expect(hold).resolves.toMatchObject({ kind: "held" });
      expect(await blocks.lookup(next.headerHash)).toBeDefined();
      expectStored(root, [blob]);
    },
  );

  it("keeps a blob that a block being collected or a backfill names", async () => {
    const named = testBlob();
    const unnamed = testBlob();
    const {
      root,
      blocks,
      held: [block],
    } = await memberHolding([named, unnamed]);

    await blocks.delete(block.headerHash, (blobId) => blobId.equals(named.id));
    expectStored(root, [named]);
    expectGone(root, [unnamed]);
    expect(await rowsFor(observer, block.headerHash)).toEqual({
      blocks: 0,
      blobs: 0,
    });
  });

  it("unlinks the files before deleting the rows, so a stop between them is finished by the same delete again", async () => {
    const blobs = [testBlob(), testBlob()];
    const {
      root,
      held: [block],
    } = await memberHolding(blobs);
    const stopping = new StoppingBlobStore(root, { removalsBeforeStop: 2 });

    await expect(
      openHeldBlocks(url, stopping).delete(block.headerHash, nothingNamed),
    ).rejects.toBeInstanceOf(Stop);
    expectGone(root, blobs);
    expect(await rowsFor(observer, block.headerHash)).toEqual({
      blocks: 1,
      blobs: 2,
    });

    await openHeldBlocks(url, new DaBlobStore(root)).delete(
      block.headerHash,
      nothingNamed,
    );
    expect(await rowsFor(observer, block.headerHash)).toEqual({
      blocks: 0,
      blobs: 0,
    });
  });
});

describe("recovering pending/ at restart", () => {
  it("moves the files a row names into the store and deletes every other file, strays included", async () => {
    const root = await blobRoot();
    const stopping = new StoppingBlobStore(root, { movesBeforeStop: 0 });
    const named = [testBlob(), testBlob()];
    await writePending(stopping, named);
    await expect(
      openHeldBlocks(url, stopping).hold(
        testBlock(named),
        countingSigner().proof,
      ),
    ).rejects.toBeInstanceOf(Stop);
    const unnamed = testBlob();
    await writePending(stopping, [unnamed]);
    await writeFile(join(root, "pending", "partial.tmp"), "x");

    await openHeldBlocks(url, new DaBlobStore(root)).recoverPending();

    expectStored(root, named);
    expectGone(root, [unnamed]);
    expect(await readdir(join(root, "pending"))).toEqual([]);
  });

  it("is fine with a store nothing was written to", async () => {
    const root = await blobRoot();
    await openHeldBlocks(url, new DaBlobStore(root)).recoverPending();
    expect(await readdir(root)).toEqual(["pending"]);
    expect(await readdir(join(root, "pending"))).toEqual([]);
  });
});

describe("deleting blobs no held block needs", () => {
  it("deletes a file no row names and the caller does not name, keeps the others, and returns the id it deleted", async () => {
    const stored = testBlob();
    const {
      root,
      held: [block],
    } = await memberHolding([stored]);
    const store = new DaBlobStore(root);
    const blocks = openHeldBlocks(url, store);
    const [named, unnamed] = [testBlob(), testBlob()];
    await writePending(store, [named, unnamed]);

    const deleted = await blocks.deleteUnheld(
      [stored.id, named.id, unnamed.id],
      (blobId) => blobId.equals(named.id),
    );

    expect(deleted).toEqual([unnamed.id]);
    expectGone(root, [unnamed]);
    expect(existsSync(pendingPath(root, named.id))).toBe(true);
    expectStored(root, [stored]);
    expect(await rowsFor(observer, block.headerHash)).toEqual({
      blocks: 1,
      blobs: 1,
    });
  });
});
