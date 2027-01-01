/**
 * The native owner's node cache over a trie of thousands of nodes backed by
 * the embedded Rust binary KV store: start reads no node, a block warms only
 * the nodes it needs, the cache stays within its configured byte budget, and
 * incremental apply + native witness generation match reference roots.
 */
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { encodeNativeMpfEventLog } from "@al-ft/midgard-mpf-native";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import { NativeMpfWorkerPortClient } from "../src/services/mpf-native-owner/client.js";
import { prepareEventFlatDigest } from "../src/workers/utils/mpf-event-flat-digest.js";
import {
  nativeOwnerBinaryPath,
  nativeOwnerBinaryPresent,
  nativeOwnerBinarySha256,
  warnNativeOwnerBinaryAbsent,
} from "./helpers/native-owner-binary.js";
import { createOwnerService } from "./helpers/native-owner-ledger.js";
import {
  promoteBlock,
  referenceRoots,
  seedTrieLedger,
  trieBlocks,
  trieInsert,
} from "./helpers/native-owner-trie.js";

const binaryPath = nativeOwnerBinaryPath;
const binaryPresent = nativeOwnerBinaryPresent();
if (!binaryPresent) {
  warnNativeOwnerBinaryAbsent("mpf-native-owner-node-cache");
}

describe.skipIf(!binaryPresent)("native MPF owner node cache", () => {
  const temporaryPaths: string[] = [];
  const binarySha256 = nativeOwnerBinarySha256();

  beforeAll(async () => {
    await prepareEventFlatDigest();
  });

  afterEach(async () => {
    await Promise.all(
      temporaryPaths
        .splice(0)
        .map((path) => rm(path, { recursive: true, force: true })),
    );
  });

  const KEY_COUNT = 8_000;

  const openTrieOwner = async (
    prefix: string,
    options: { readonly nodeCacheBytes?: number } = {},
  ) => {
    const directory = await mkdtemp(join(tmpdir(), prefix));
    temporaryPaths.push(directory);
    const dbPath = join(directory, "ledger");
    const seeded = await seedTrieLedger(
      dbPath,
      { binaryPath, binarySha256 },
      KEY_COUNT,
    );
    const service = await createOwnerService(dbPath, {
      binaryPath,
      binarySha256,
      ...options,
    });
    return { dbPath, seeded, service };
  };

  it("starts over a seeded trie without reading a trie node", async () => {
    const { seeded, service } = await openTrieOwner(
      "midgard-native-owner-start-",
    );
    try {
      expect(seeded.nodes).toBeGreaterThan(KEY_COUNT);
      expect(await service.diagnostics()).toMatchObject({
        durableRoot: seeded.root,
        cachedNodes: 0,
        cachedBytes: 0,
      });
    } finally {
      await service.close();
    }
  });

  it("loads only the trie nodes the first block after start needs directly from KV", async () => {
    const blocks = trieBlocks({ keyCount: KEY_COUNT, blocks: 1 });
    const reference = await referenceRoots(KEY_COUNT, blocks);
    const { seeded, service } = await openTrieOwner(
      "midgard-native-owner-first-block-",
    );
    try {
      expect(seeded.root).toBe(reference.seeded);
      expect(await promoteBlock(service, seeded.root, blocks[0]!)).toEqual(
        reference.blocks[0],
      );
      const diagnostics = await service.diagnostics();
      expect(diagnostics.cachedNodes).toBeGreaterThan(0);
      expect(diagnostics.cachedNodes).toBeLessThan(seeded.nodes / 5);
    } finally {
      await service.close();
    }
  });

  it("keeps its node cache within a budget smaller than one block needs, block after block", async () => {
    const nodeCacheBytes = 4_096;
    const blocks = trieBlocks({ keyCount: KEY_COUNT, blocks: 8 });
    const reference = await referenceRoots(KEY_COUNT, blocks);
    const { seeded, service } = await openTrieOwner(
      "midgard-native-owner-small-cache-",
      { nodeCacheBytes },
    );
    try {
      let root = seeded.root;
      for (const [index, block] of blocks.entries()) {
        expect(await promoteBlock(service, root, block)).toEqual(
          reference.blocks[index],
        );
        root = reference.blocks[index]!.at(-1)!;
        const diagnostics = await service.diagnostics();
        expect(diagnostics.durableRoot).toBe(root);
        expect(diagnostics.cachedBytes).toBeLessThanOrEqual(nodeCacheBytes);
      }
    } finally {
      await service.close();
    }
  });

  it("promotes only successful children after refusals and preserves their proofs across GC", async () => {
    const { seeded, service, dbPath } = await openTrieOwner(
      "midgard-native-owner-append-",
      { nodeCacheBytes: 0 },
    );
    const worker = new NativeMpfWorkerPortClient(service.createWorkerPort());
    const a = trieInsert(KEY_COUNT);
    const b = trieInsert(KEY_COUNT + 1);
    let first: string;
    let second: string;
    let tip: string;
    try {
      const handle = await worker.fork(seeded.root);
      first = (
        await worker.applyEvents(
          handle,
          encodeNativeMpfEventLog(seeded.root, [[a]]),
        )
      ).candidateRoot;
      // A partial write of B before the duplicate A must not escape.
      await expect(
        worker.applyChild(handle, encodeNativeMpfEventLog(first, [[b, a]])),
      ).rejects.toThrow(/already exists/);
      second = (
        await worker.applyChild(
          handle,
          encodeNativeMpfEventLog(first, [[b, { type: "delete", key: a.key }]]),
        )
      ).candidateRoot;
      tip = (
        await worker.applyChild(handle, encodeNativeMpfEventLog(second, [[a]]))
      ).candidateRoot;
      await expect(
        worker.applyChild(handle, encodeNativeMpfEventLog(tip, [[b]])),
      ).rejects.toThrow(/already exists/);
      await expect(service.ledger(first)).rejects.toThrow(/not retained/);
      // The follower read the old tip. Its prune waits behind promotion,
      // so it cannot yet know about either intermediate ledger.
      const promotion = service.promote(handle);
      const stale = service.retain(new Set([seeded.root]), seeded.root);
      await promotion;
      await expect(stale).rejects.toThrow(/retention root changed/);
    } finally {
      worker.close();
      await service.close();
    }

    const reopened = await createOwnerService(dbPath, {
      binaryPath,
      binarySha256,
      nodeCacheBytes: 0,
    });
    try {
      expect(reopened.currentDurableRoot()).toBe(tip);
      expect(
        (await reopened.proveWitness(first, Buffer.from(a.key))).found,
      ).toBe(true);
      expect(
        (await reopened.proveWitness(second, Buffer.from(a.key))).found,
      ).toBe(false);
      await reopened.retain(new Set([tip]), tip);
      expect((await reopened.proveWitness(tip, Buffer.from(a.key))).found).toBe(
        true,
      );
      expect((await reopened.proveWitness(tip, Buffer.from(b.key))).found).toBe(
        true,
      );
    } finally {
      await reopened.close();
    }
  });

  it("supports applyIncremental staging and native proveWitness against KV state", async () => {
    const { seeded, service } = await openTrieOwner(
      "midgard-native-owner-inc-witness-",
    );
    try {
      const presentOp = trieInsert(0);
      const absentOp = trieInsert(9_999_999);
      const member = await service.proveWitness(
        seeded.root,
        Buffer.from(presentOp.key),
        "membership",
      );
      expect(member.found).toBe(true);
      if (presentOp.type !== "insert") throw new Error("expected insert op");
      expect(member.value).toEqual(Buffer.from(presentOp.value));

      const nonMember = await service.proveWitness(
        seeded.root,
        Buffer.from(absentOp.key),
        "non-membership",
      );
      expect(nonMember.found).toBe(false);

      const handle = await service.fork(seeded.root);
      const s1 = await service.applyIncremental(
        handle,
        encodeNativeMpfEventLog(seeded.root, [[trieInsert(5_000_000)]]),
      );
      const s2 = await service.applyIncremental(
        handle,
        encodeNativeMpfEventLog(s1.candidateRoot, [[trieInsert(5_000_001)]]),
      );
      await service.promote(handle);
      const reference = await referenceRoots(KEY_COUNT, [
        [[trieInsert(5_000_000), trieInsert(5_000_001)]],
      ]);
      expect(s2.candidateRoot).toBe(reference.blocks[0]![0]);
    } finally {
      await service.close();
    }
  });
});
