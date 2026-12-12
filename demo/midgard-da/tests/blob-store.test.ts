import { randomBytes } from "node:crypto";
import { existsSync } from "node:fs";
import { readdir, readFile, truncate, writeFile } from "node:fs/promises";
import { dirname, join } from "node:path";

import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { createTrackedTempDirFactory } from "@al-ft/midgard-test-support/temp-files";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { DaBlobStore } from "../src/blob-store.js";

// Every `open`, `mkdir` and `readFile` the store makes goes through the real
// filesystem; these wrappers only record which paths were fsynced and
// created, and can run a step once after the next file read or directory
// creation.
const fsCalls = vi.hoisted(() => ({
  synced: [] as string[],
  made: [] as string[],
  afterOpen: undefined as (() => Promise<void>) | undefined,
  afterRead: undefined as (() => Promise<void>) | undefined,
  afterMkdir: undefined as (() => Promise<void>) | undefined,
}));

vi.mock("node:fs/promises", async (importOriginal) => {
  const actual = await importOriginal<typeof import("node:fs/promises")>();
  return {
    ...actual,
    open: async (...args: Parameters<typeof actual.open>) => {
      const handle = await actual.open(...args);
      const step = fsCalls.afterOpen;
      fsCalls.afterOpen = undefined;
      await step?.();
      const sync = handle.sync.bind(handle);
      handle.sync = () => {
        fsCalls.synced.push(String(args[0]));
        return sync();
      };
      return handle;
    },
    mkdir: async (...args: Parameters<typeof actual.mkdir>) => {
      fsCalls.made.push(String(args[0]));
      const step = fsCalls.afterMkdir;
      fsCalls.afterMkdir = undefined;
      try {
        return await actual.mkdir(...args);
      } finally {
        await step?.();
      }
    },
    readFile: async (...args: Parameters<typeof actual.readFile>) => {
      const step = fsCalls.afterRead;
      fsCalls.afterRead = undefined;
      try {
        return await actual.readFile(...args);
      } finally {
        await step?.();
      }
    },
  };
});

const tempDir = createTrackedTempDirFactory("midgard-da-blob-store-");

const blob = (size = 4_096) => {
  const bytes = randomBytes(size);
  return { bytes, id: daBlobId(bytes) };
};

const pendingPath = (root: string, id: Uint8Array) =>
  join(root, "pending", Buffer.from(id).toString("hex"));

const storePath = (root: string, id: Uint8Array) => {
  const name = Buffer.from(id).toString("hex");
  return join(root, name.slice(0, 4), name);
};

const expectHeld = async (
  store: DaBlobStore,
  item: { bytes: Buffer; id: Buffer },
) => {
  const read = await store.read(item.id);
  expect(read !== undefined && read.equals(item.bytes)).toBe(true);
};

/** Two blobs whose ids share their first two bytes, found by counting. */
const blobsSharingDirectory = () => {
  const seen = new Map<string, Buffer>();
  for (let n = 0; ; n += 1) {
    const bytes = Buffer.alloc(4);
    bytes.writeUInt32BE(n);
    const prefix = daBlobId(bytes).subarray(0, 2).toString("hex");
    const other = seen.get(prefix);
    if (other !== undefined) {
      return [
        { bytes: other, id: daBlobId(other) },
        { bytes, id: daBlobId(bytes) },
      ];
    }
    seen.set(prefix, bytes);
  }
};

describe("DaBlobStore", () => {
  let root: string;
  let store: DaBlobStore;

  beforeEach(async () => {
    root = await tempDir();
    store = new DaBlobStore(root);
    fsCalls.synced.length = 0;
    fsCalls.made.length = 0;
  });

  it("reads a written blob back from pending/ and, once moved, from the store", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    await store.syncPending();
    await expectHeld(store, item);

    await store.move(item.id);
    expect(await readdir(join(root, "pending"))).toEqual([]);
    expect((await readFile(storePath(root, item.id))).equals(item.bytes)).toBe(
      true,
    );
    await expectHeld(store, item);
  });

  it("finds a blob that moves to the store while it is read", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    fsCalls.afterRead = () => store.move(item.id);
    await expectHeld(store, item);
    expect(existsSync(storePath(root, item.id))).toBe(true);
  });

  it("does not hold a blob it was never given", async () => {
    expect(await store.read(blob().id)).toBeUndefined();
  });

  it("fsyncs the pending file on write and the pending directory on sync", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    expect(fsCalls.synced).toHaveLength(1);
    const [temporary] = fsCalls.synced;
    expect(temporary?.startsWith(`${pendingPath(root, item.id)}.`)).toBe(true);
    expect(existsSync(temporary!)).toBe(false);

    await store.syncPending();
    expect(fsCalls.synced).toEqual([temporary, join(root, "pending")]);
  });

  it("keeps the first copy readable when a hold moves it during a duplicate write", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    let moved: Buffer | undefined;
    fsCalls.afterOpen = async () => {
      await store.move(item.id);
      moved = await readFile(storePath(root, item.id));
    };

    await store.writePending(item.id, item.bytes);

    expect(moved).toEqual(item.bytes);
    await store.move(item.id);
    expect(await store.listPending()).toEqual([]);
    await expectHeld(store, item);
  });

  it("lists a pending blob to a second store after a stop before the move, which then moves it", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    await store.syncPending();

    const restarted = new DaBlobStore(root);
    const listed = await restarted.listPending();
    expect(listed).toHaveLength(1);
    expect(listed[0].equals(item.id)).toBe(true);

    await restarted.move(item.id);
    expect(await restarted.listPending()).toEqual([]);
    await expectHeld(restarted, item);
  });

  it("does not hold a truncated pending file", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    await truncate(pendingPath(root, item.id), item.bytes.length - 1);
    expect(await store.read(item.id)).toBeUndefined();
  });

  it("does not hold a store file whose bytes were changed", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    await store.move(item.id);
    const altered = Buffer.from(item.bytes);
    altered[0] ^= 1;
    await writeFile(storePath(root, item.id), altered);
    expect(await store.read(item.id)).toBeUndefined();
  });

  it("treats a second move of the same blob as done", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    await store.move(item.id);
    await store.move(item.id);
    await expectHeld(store, item);
  });

  it("moves one blob for two callers at once: the one whose rename comes second finds it moved", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    // The first move finds no directory for the blob and makes it; the
    // second runs whole before the first renames.
    let second: Promise<void> | undefined;
    fsCalls.afterMkdir = () => {
      second = store.move(item.id);
      return second;
    };

    await store.move(item.id);
    await second;
    expect(second).toBeDefined();
    expect(await readdir(join(root, "pending"))).toEqual([]);
    await expectHeld(store, item);
  });

  it("refuses to move a blob held in neither place", async () => {
    await expect(store.move(blob().id)).rejects.toMatchObject({
      code: "ENOENT",
    });
  });

  it("removes a blob from pending/ and from the store before returning, and a missing one quietly", async () => {
    const pending = blob();
    const stored = blob();
    await store.writePending(pending.id, pending.bytes);
    await store.writePending(stored.id, stored.bytes);
    await store.move(stored.id);

    store.removeSync(pending.id);
    store.removeSync(stored.id);
    store.removeSync(blob().id);
    expect(existsSync(pendingPath(root, pending.id))).toBe(false);
    expect(existsSync(storePath(root, stored.id))).toBe(false);

    expect(await store.read(pending.id)).toBeUndefined();
    expect(await store.read(stored.id)).toBeUndefined();
    expect(await store.listPending()).toEqual([]);
    expect(await readdir(dirname(storePath(root, stored.id)))).toEqual([]);
  });

  it("keeps two blobs whose ids share their first two bytes in one directory, created once", async () => {
    const [first, second] = blobsSharingDirectory();
    const directory = join(root, first.id.subarray(0, 2).toString("hex"));

    for (const item of [first, second]) {
      await store.writePending(item.id, item.bytes);
      await store.move(item.id);
    }

    expect(fsCalls.made.filter((path) => path === directory)).toEqual([
      directory,
    ]);
    expect((await readdir(directory)).sort()).toEqual(
      [first.id.toString("hex"), second.id.toString("hex")].sort(),
    );
    await expectHeld(store, first);
    await expectHeld(store, second);
  });

  it("lists only blob ids in pending/ and removes every other name there", async () => {
    const item = blob();
    await store.writePending(item.id, item.bytes);
    const strays = ["partial.tmp", item.id.toString("hex").toUpperCase()];
    for (const name of strays) {
      await writeFile(join(root, "pending", name), "x");
    }

    const listed = await store.listPending();
    expect(listed).toHaveLength(1);
    expect(listed[0].equals(item.id)).toBe(true);

    await store.removePendingStrays();
    expect(await readdir(join(root, "pending"))).toEqual([
      item.id.toString("hex"),
    ]);
  });

  it("creates pending/ when opened, so a sync and a listing work before anything was written", async () => {
    const fresh = join(root, "fresh");
    const opened = new DaBlobStore(fresh);
    expect(await readdir(join(fresh, "pending"))).toEqual([]);
    await opened.syncPending();
    expect(await opened.listPending()).toEqual([]);
    await opened.removePendingStrays();
  });
});
