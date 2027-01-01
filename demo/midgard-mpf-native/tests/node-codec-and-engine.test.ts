import { describe, expect, it } from "vitest";

import {
  createNativeMpfBatchEngine,
  decodeStoredNodeBody,
  encodeStoredNodeBody,
  encodeTrustedStoredNodeRecord,
  NATIVE_MPF_EMPTY_ROOT,
  NativeMpfClosureIncomplete,
  NativeMpfMutationRefused,
  type NodeHash,
  parsePromotionRecords,
  resolveNativeMpfReplicaNodeCacheBytes,
  resolveNativeMpfSequencerNodeCacheBytes,
  type StoredNode,
} from "../src/index.js";

const EMPTY_ROOT = NATIVE_MPF_EMPTY_ROOT;

describe("stored-node binary codec", () => {
  it("round-trips Leaf and Branch nodes identically through body and wire record encodings", () => {
    const leaf: StoredNode = {
      __kind: "Leaf",
      prefix: "0a1f",
      key: "deadbeef",
      value: "0102030405",
    };
    const branch: StoredNode = {
      __kind: "Branch",
      prefix: "9c",
      children: [
        "11".repeat(32),
        null,
        null,
        "22".repeat(32),
        null,
        null,
        null,
        null,
        null,
        null,
        null,
        null,
        null,
        null,
        null,
        "ff".repeat(32),
      ],
      size: 42,
    };

    expect(decodeStoredNodeBody(encodeStoredNodeBody(leaf))).toEqual(leaf);
    expect(decodeStoredNodeBody(encodeStoredNodeBody(branch))).toEqual(branch);

    const hashA = "aa".repeat(32);
    const hashB = "bb".repeat(32);
    const wire = Buffer.concat([
      encodeTrustedStoredNodeRecord(hashA, leaf),
      encodeTrustedStoredNodeRecord(hashB, branch),
    ]);
    expect(parsePromotionRecords(wire)).toEqual([
      { hashHex: hashA, stored: leaf },
      { hashHex: hashB, stored: branch },
    ]);
  });

  it("rejects truncated and trailing-byte binary node bodies", () => {
    const encoded = encodeStoredNodeBody({
      __kind: "Leaf",
      prefix: "ab",
      key: "1234",
      value: "5678",
    });
    expect(() => decodeStoredNodeBody(encoded.subarray(0, 1))).toThrow(
      /truncated/,
    );
    expect(() =>
      decodeStoredNodeBody(encoded.subarray(0, encoded.length - 1)),
    ).toThrow(/truncated/);
    expect(() =>
      decodeStoredNodeBody(Buffer.concat([encoded, Buffer.from([0])])),
    ).toThrow(/trailing bytes/);
  });
});

describe("createNativeMpfBatchEngine", () => {
  it("applies inserts, deletes, rollbacks, and classifies mutation/closure refusals", async () => {
    const engine = createNativeMpfBatchEngine({
      nodeCacheBytes: 16 * 1024 * 1024,
    });
    const nodes = new Map<NodeHash, StoredNode>();
    const readNodes = async (hashes: readonly NodeHash[]) =>
      hashes.map((hash) => nodes.get(hash));
    const storeAll = (generated: ReadonlyMap<NodeHash, StoredNode>) => {
      for (const [hash, node] of generated) nodes.set(hash, node);
    };

    try {
      const k1 = Buffer.from("01".repeat(32), "hex");
      const k2 = Buffer.from("02".repeat(32), "hex");
      const k3 = Buffer.from("03".repeat(32), "hex");
      const v1 = Buffer.from("aa".repeat(32), "hex");
      const v2 = Buffer.from("bb".repeat(32), "hex");
      const v3 = Buffer.from("cc".repeat(32), "hex");

      const first = await engine.apply(
        EMPTY_ROOT,
        [
          { type: "insert", key: k1, value: v1 },
          { type: "insert", key: k2, value: v2 },
        ],
        readNodes,
      );
      expect(first.root).not.toBe(EMPTY_ROOT);
      expect(first.nodes.size).toBeGreaterThan(0);
      storeAll(first.nodes);

      // Duplicate insert throws NativeMpfMutationRefused("present") and leaves engine reusable.
      await expect(
        engine.apply(
          first.root,
          [{ type: "insert", key: k1, value: v3 }],
          readNodes,
        ),
      ).rejects.toSatisfy(
        (error: unknown) =>
          error instanceof NativeMpfMutationRefused &&
          error.reason === "present" &&
          error.keyHex === k1.toString("hex"),
      );

      // Absent delete throws NativeMpfMutationRefused("absent") and leaves engine reusable.
      await expect(
        engine.apply(first.root, [{ type: "delete", key: k3 }], readNodes),
      ).rejects.toSatisfy(
        (error: unknown) =>
          error instanceof NativeMpfMutationRefused &&
          error.reason === "absent" &&
          error.keyHex === k3.toString("hex"),
      );

      // Sequential apply on updated root + rollback back to first.root via SetRoot.
      const second = await engine.apply(
        first.root,
        [
          { type: "delete", key: k1 },
          { type: "insert", key: k3, value: v3 },
        ],
        readNodes,
      );
      storeAll(second.nodes);
      expect(second.root).not.toBe(first.root);

      const emptied = await engine.apply(
        first.root,
        [
          { type: "delete", key: k1 },
          { type: "delete", key: k2 },
        ],
        readNodes,
      );
      expect(emptied.root).toBe(EMPTY_ROOT);
      expect(emptied.nodes.size).toBe(0);

      // Multi-event applyEvents returns exact intermediate roots matching sequential apply.
      const seqStep1 = await engine.apply(
        first.root,
        [
          { type: "delete", key: k1 },
          { type: "insert", key: k3, value: v3 },
        ],
        readNodes,
      );
      storeAll(seqStep1.nodes);
      const seqStep2 = await engine.apply(
        seqStep1.root,
        [{ type: "delete", key: k2 }],
        readNodes,
      );
      storeAll(seqStep2.nodes);
      const batched = await engine.applyEvents(
        first.root,
        [
          [
            { type: "delete", key: k1 },
            { type: "insert", key: k3, value: v3 },
          ],
          [],
          [{ type: "delete", key: k2 }],
        ],
        readNodes,
      );
      expect(batched.roots).toEqual([
        seqStep1.root,
        seqStep1.root,
        seqStep2.root,
      ]);
      expect(batched.root).toBe(seqStep2.root);

      // Missing cold node throws NativeMpfClosureIncomplete.
      const freshEngine = createNativeMpfBatchEngine({
        nodeCacheBytes: 4 * 1024 * 1024,
      });
      try {
        await expect(
          freshEngine.apply(
            first.root,
            [{ type: "insert", key: k3, value: v3 }],
            async (hashes) => hashes.map(() => undefined),
          ),
        ).rejects.toBeInstanceOf(NativeMpfClosureIncomplete);
      } finally {
        await freshEngine.close();
      }
    } finally {
      await engine.close();
    }
  });

  it("programmatically sizes sequencer and replica node caches from cgroup and host RAM", () => {
    const miB = 1024 * 1024;
    const giB = 1024 * miB;
    // Sequencer: finite cgroup scales between 1 GiB floor and 8 GiB cap.
    expect(
      resolveNativeMpfSequencerNodeCacheBytes({
        cgroup: { kind: "finite", limitBytes: 8 * giB },
        v8HeapLimitBytes: 4 * giB,
      }),
    ).toBe(1.5 * giB);
    expect(
      resolveNativeMpfSequencerNodeCacheBytes({
        cgroup: { kind: "finite", limitBytes: 16 * giB },
        v8HeapLimitBytes: 4 * giB,
      }),
    ).toBe(5.5 * giB);
    expect(
      resolveNativeMpfSequencerNodeCacheBytes({
        cgroup: { kind: "finite", limitBytes: 32 * giB },
        v8HeapLimitBytes: 4 * giB,
      }),
    ).toBe(8 * giB);
    // Undersized container stays at 1 GiB floor so budget enforcement fails fast.
    expect(
      resolveNativeMpfSequencerNodeCacheBytes({
        cgroup: { kind: "finite", limitBytes: 8 * giB },
        v8HeapLimitBytes: 7 * giB,
      }),
    ).toBe(giB);
    // Sequencer unconstrained host: totalMem / 8 clamped to [1 GiB, 8 GiB].
    expect(
      resolveNativeMpfSequencerNodeCacheBytes({
        cgroup: { kind: "unlimited" },
        v8HeapLimitBytes: 4 * giB,
        totalMemBytes: 32 * giB,
      }),
    ).toBe(4 * giB);
    expect(
      resolveNativeMpfSequencerNodeCacheBytes({
        cgroup: { kind: "unlimited" },
        v8HeapLimitBytes: 4 * giB,
        totalMemBytes: 128 * giB,
      }),
    ).toBe(8 * giB);

    // Replica: finite cgroup = 25% clamped to [64 MiB, 4 GiB].
    expect(
      resolveNativeMpfReplicaNodeCacheBytes({
        cgroup: { kind: "finite", limitBytes: 512 * miB },
      }),
    ).toBe(128 * miB);
    expect(
      resolveNativeMpfReplicaNodeCacheBytes({
        cgroup: { kind: "finite", limitBytes: 8 * giB },
      }),
    ).toBe(2 * giB);
    expect(
      resolveNativeMpfReplicaNodeCacheBytes({
        cgroup: { kind: "finite", limitBytes: 32 * giB },
      }),
    ).toBe(4 * giB);
    // Replica unconstrained host: totalMem / 16 clamped to [512 MiB, 4 GiB].
    expect(
      resolveNativeMpfReplicaNodeCacheBytes({
        cgroup: { kind: "unlimited" },
        totalMemBytes: 8 * giB,
      }),
    ).toBe(512 * miB);
    expect(
      resolveNativeMpfReplicaNodeCacheBytes({
        cgroup: { kind: "unlimited" },
        totalMemBytes: 32 * giB,
      }),
    ).toBe(2 * giB);
    expect(
      resolveNativeMpfReplicaNodeCacheBytes({
        cgroup: { kind: "unavailable", containerized: true },
        totalMemBytes: 64 * giB,
      }),
    ).toBe(512 * miB);
  });
});
