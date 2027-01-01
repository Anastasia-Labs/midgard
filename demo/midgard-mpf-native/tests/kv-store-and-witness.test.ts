import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterEach, describe, expect, it, vi } from "vitest";

import {
  encodeNativeMpfEventLog,
  encodeReadMembership,
  hashRecoveryId,
  inspectNativeKvRoot,
  NATIVE_MPF_EMPTY_ROOT,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NativeKvClient,
  type NativeMpfEventOp,
  NativeMpfMutationRefused,
  NativeMpfRootNotRetained,
  NativeMpfRpcKind as Kind,
  rpcReadMembership,
  type StoredNode,
} from "../src/index.js";

const kvKey = (n: number): Buffer => {
  const buf = Buffer.alloc(34);
  buf.writeUInt32BE(n, 0);
  buf.write(`key-${n}`, 4);
  return buf;
};

const kvVal = (n: number, tag = "v1"): Buffer =>
  Buffer.from(`output-${tag}-${n}`, "utf8");

describe("NativeKvClient, Epoch GC, Witnesses, and Rayon PHAS", () => {
  const tempDirs: string[] = [];
  const clients: NativeKvClient[] = [];

  const makeTempDir = async (): Promise<string> => {
    const dir = await mkdtemp(join(tmpdir(), "midgard-mpf-kv-test-"));
    tempDirs.push(dir);
    return dir;
  };

  afterEach(async () => {
    while (clients.length > 0) {
      await clients
        .pop()!
        .close()
        .catch(() => undefined);
    }
    while (tempDirs.length > 0) {
      await rm(tempDirs.pop()!, { recursive: true, force: true });
    }
  });

  it("reports a busy store and releases the lock before close resolves", async () => {
    const dbPath = await makeTempDir();
    let ownerPid = 0;
    const client = await NativeKvClient.open({
      dbPath,
      initialRoot: NATIVE_MPF_EMPTY_ROOT,
      onChildSpawnForTests: (pid) => {
        ownerPid = pid;
      },
    });
    clients.push(client);
    await expect(NativeKvClient.open({ dbPath })).rejects.toThrow(
      /open.*(lock|use)/i,
    );
    await client.close();
    expect(ownerPid).toBeGreaterThan(0);
    expect(() => process.kill(ownerPid, 0)).toThrow();
    const reopened = await NativeKvClient.open({ dbPath });
    clients.push(reopened);
    expect(await reopened.durableRoot()).toBe(NATIVE_MPF_EMPTY_ROOT);
  });

  it("allows database recovery to use the request timeout before HelloAck", async () => {
    const dbPath = await makeTempDir();
    vi.useFakeTimers({ toFake: ["setTimeout", "clearTimeout"] });
    try {
      const client = await NativeKvClient.open({
        dbPath,
        initialRoot: NATIVE_MPF_EMPTY_ROOT,
        onChildSpawnForTests: () => {
          // Cross the ordinary worker handshake deadline before the first reply.
          queueMicrotask(() => {
            vi.advanceTimersByTime(
              NATIVE_MPF_OWNER_DEFAULT_CAPS.handshakeTimeoutMs + 1,
            );
          });
        },
      });
      clients.push(client);
      expect(await client.durableRoot()).toBe(NATIVE_MPF_EMPTY_ROOT);
    } finally {
      vi.useRealTimers();
    }
  });

  it("splits snapshot outputs and adoption across frames without publishing an incomplete root", async () => {
    const client = await NativeKvClient.open({
      dbPath: await makeTempDir(),
      maxFrameBytes: 1024,
      nodeCacheBytes: 0,
      initialRoot: NATIVE_MPF_EMPTY_ROOT,
    });
    clients.push(client);
    const outputs = Array.from(
      { length: 32 },
      (_, i) => [kvKey(i), Buffer.alloc(256, i)] as const,
    );
    expect(await client.putUtxos(outputs)).toBe(outputs.length);
    for (const [key, value] of outputs)
      expect(await client.getUtxos([key])).toEqual([value]);
    expect(await client.durableRoot()).toBe(NATIVE_MPF_EMPTY_ROOT);
    const source = await NativeKvClient.open({
      dbPath: await makeTempDir(),
      nodeCacheBytes: 0,
      initialRoot: NATIVE_MPF_EMPTY_ROOT,
    });
    clients.push(source);
    const handle = await source.fork(NATIVE_MPF_EMPTY_ROOT);
    const applied = await source.applyEvents(
      handle,
      encodeNativeMpfEventLog(NATIVE_MPF_EMPTY_ROOT, [
        outputs.map(([key, value]) => ({
          type: "insert" as const,
          key,
          value,
        })),
      ]),
    );
    await source.promoteEpoch(handle);
    const root = applied.candidateRoot;
    const nodes = new Map<string, StoredNode>();
    const pending = [root];
    while (pending.length > 0) {
      const hash = pending.pop()!;
      const [node] = await source.readNodes([hash]);
      nodes.set(hash, node!);
      if (node!.__kind === "Branch")
        for (const child of node!.children) if (child) pending.push(child);
    }
    const incomplete = new Map(nodes);
    incomplete.delete(root);
    await expect(
      client.adoptRoot({
        root,
        nodes: incomplete,
        moveMarker: true,
        utxos: outputs,
      }),
    ).rejects.toThrow(/LedgerNodeMissing/);
    expect(await client.hasRoot(root)).toBe(false);
    expect(await client.durableRoot()).toBe(NATIVE_MPF_EMPTY_ROOT);
    await client.adoptRoot({
      root,
      nodes: incomplete,
      staging: true,
      utxos: outputs,
    });
    expect(await client.hasRoot(root)).toBe(false);
    expect(await client.listRetainedRoots()).toEqual([]);
    const keys = [kvKey(31), kvKey(33), kvKey(0), kvKey(31)];
    const membership = encodeReadMembership(root, keys);
    await expect(rpcReadMembership(client.rpc, membership)).rejects.toThrow(
      /RootNotRetained/,
    );
    await expect(client.rewindToRoot({ targetRoot: root })).rejects.toThrow(
      /RootNotRetained|not retained/,
    );
    expect((await client.retainRoots(new Set([root]))).notRetained).toContain(
      root,
    );
    expect((await client.storeStats()).nodeCount).toBe(0);
    await client.adoptRoot({ root, nodes, moveMarker: false, utxos: outputs });
    expect(await client.hasRoot(root)).toBe(true);
    expect(await client.durableRoot()).toBe(NATIVE_MPF_EMPTY_ROOT);
    expect([...(await rpcReadMembership(client.rpc, membership))]).toEqual([
      1, 0, 1, 1,
    ]);
    expect([
      ...(await rpcReadMembership(
        client.rpc,
        encodeReadMembership(NATIVE_MPF_EMPTY_ROOT, keys),
      )),
    ]).toEqual([0, 0, 0, 0]);
    await expect(
      rpcReadMembership(client.rpc, membership.subarray(0, -1)),
    ).rejects.toThrow(/truncated/);
    await expect(
      rpcReadMembership(client.rpc, Buffer.concat([membership, Buffer.of(0)])),
    ).rejects.toThrow(/trailing bytes/);
  });

  it("promotes epochs, reopens cold, inspects root offline, and matches Rayon PHAS", async () => {
    const dbPath = await makeTempDir();
    expect(await inspectNativeKvRoot(dbPath)).toBeUndefined();

    const client = await NativeKvClient.open({
      dbPath,
      nodeCacheBytes: 8 * 1024 * 1024,
      initialRoot: NATIVE_MPF_EMPTY_ROOT,
    });
    clients.push(client);

    const ops: NativeMpfEventOp[] = [];
    const phasEntries: { key: Buffer; value: Buffer }[] = [];
    for (let i = 0; i < 200; i += 1) {
      const key = kvKey(i);
      const value = kvVal(i);
      ops.push({ type: "insert", key, value });
      phasEntries.push({ key, value });
    }

    const handle = await client.fork(NATIVE_MPF_EMPTY_ROOT);
    const applied = await client.applyEvents(
      handle,
      encodeNativeMpfEventLog(NATIVE_MPF_EMPTY_ROOT, [ops]),
    );
    const promoted = await client.promoteEpoch(handle);
    expect(promoted.candidateRoot).toBe(applied.candidateRoot);
    expect(promoted.epoch).toBe(1);
    expect(promoted.writtenNodes).toBeGreaterThan(200);

    const phasRoot = await client.buildScratchRoot(phasEntries);
    expect(phasRoot).toBe(promoted.candidateRoot);
    expect(await client.buildScratchRoot([])).toBe(NATIVE_MPF_EMPTY_ROOT);

    await client.putUtxos([[kvKey(0), kvVal(0)]]);
    expect(await client.getUtxos([kvKey(0), kvKey(999)])).toEqual([
      kvVal(0),
      undefined,
    ]);
    await client.setMeta("verified_head", Buffer.from("abcd", "hex"));
    expect(await client.getMeta("verified_head")).toEqual(
      Buffer.from("abcd", "hex"),
    );

    const [rootNode] = await client.readNodes([promoted.candidateRoot]);
    expect(rootNode).toBeDefined();
    expect(rootNode!.__kind).toBe("Branch");

    await client.close();
    clients.pop();

    expect(await inspectNativeKvRoot(dbPath)).toBe(promoted.candidateRoot);

    const reopened = await NativeKvClient.open({
      dbPath,
      nodeCacheBytes: 8 * 1024 * 1024,
    });
    clients.push(reopened);

    const stats = await reopened.storeStats();
    expect(stats.durableRoot).toBe(promoted.candidateRoot);
    expect(stats.tipEpoch).toBe(1);
    expect(await reopened.hasRoot(promoted.candidateRoot)).toBe(true);
    expect(await reopened.listRetainedRoots()).toContain(
      promoted.candidateRoot,
    );
    expect(await reopened.getMeta("verified_head")).toEqual(
      Buffer.from("abcd", "hex"),
    );

    // Cold membership and non-membership witnesses from persisted KV store
    const member = await reopened.proveWitness(
      promoted.candidateRoot,
      kvKey(42),
      "membership",
    );
    expect(member.found).toBe(true);
    expect(member.value).toEqual(kvVal(42));
    expect(member.proofCbor[0]).toBe(0x9f);
    expect(member.proofCbor[member.proofCbor.length - 1]).toBe(0xff);

    const missing = await reopened.proveWitness(
      promoted.candidateRoot,
      kvKey(9999),
      "non-membership",
    );
    expect(missing.found).toBe(false);
    expect(missing.value).toBeUndefined();
    expect(missing.proofCbor[0]).toBe(0x9f);
    expect(missing.proofCbor[missing.proofCbor.length - 1]).toBe(0xff);
  });

  it("supports applyIncremental with atomic rollback on refusal", async () => {
    const dbPath = await makeTempDir();
    const client = await NativeKvClient.open({
      dbPath,
      nodeCacheBytes: 4 * 1024 * 1024,
      initialRoot: NATIVE_MPF_EMPTY_ROOT,
    });
    clients.push(client);

    const handle = await client.fork(NATIVE_MPF_EMPTY_ROOT);
    const step1 = await client.applyIncremental(
      handle,
      encodeNativeMpfEventLog(NATIVE_MPF_EMPTY_ROOT, [
        [
          { type: "insert", key: kvKey(1), value: kvVal(1) },
          { type: "insert", key: kvKey(2), value: kvVal(2) },
        ],
      ]),
    );

    // Duplicate insert must fail with NativeMpfMutationRefused and roll back
    await expect(
      client.applyIncremental(
        handle,
        encodeNativeMpfEventLog(step1.candidateRoot, [
          [
            { type: "insert", key: kvKey(3), value: kvVal(3) },
            { type: "insert", key: kvKey(1), value: kvVal(1) },
          ],
        ]),
      ),
    ).rejects.toBeInstanceOf(NativeMpfMutationRefused);

    // Generation remains intact at step1.candidateRoot and accepts key 3 cleanly
    const step2 = await client.applyIncremental(
      handle,
      encodeNativeMpfEventLog(step1.candidateRoot, [
        [{ type: "insert", key: kvKey(3), value: kvVal(3) }],
      ]),
    );
    const promoted = await client.promoteEpoch(handle);
    expect(promoted.candidateRoot).toBe(step2.candidateRoot);
    expect(promoted.candidateRoot).toBe(
      await client.buildScratchRoot([
        { key: kvKey(1), value: kvVal(1) },
        { key: kvKey(2), value: kvVal(2) },
        { key: kvKey(3), value: kvVal(3) },
      ]),
    );
  });

  it("refuses stale or malformed side adoption and never promotes a replay handle", async () => {
    const base = NATIVE_MPF_EMPTY_ROOT;
    const client = await NativeKvClient.open({
      dbPath: await makeTempDir(),
      initialRoot: base,
    });
    clients.push(client);
    const { rpc } = client;
    const fork = async (baseRoot: string = base) => {
      const frame = await rpc.request(
        Kind.ForkRetained,
        Buffer.from(baseRoot, "hex"),
        Kind.Forked,
      );
      return {
        baseRoot,
        ownerEpoch: rpc.epoch,
        generationId: frame.payload.subarray(0, 16),
      };
    };
    const adopt = (payload: Uint8Array) =>
      rpc.request(Kind.AdoptRetained, payload, Kind.RootAdopted);
    await expect(
      rpc.request(Kind.ForkRetained, Buffer.alloc(32, 1), Kind.Forked),
    ).rejects.toThrow(/RootNotRetained/);
    const stale = await fork();
    const handle = await fork();
    const log = encodeNativeMpfEventLog(base, [
      [{ type: "insert", key: kvKey(1), value: kvVal(1) }],
    ]);
    await expect(client.applyEvents(stale, log)).rejects.toThrow(/stale/);
    const { candidateRoot } = await client.applyEvents(handle, log);
    const root = Buffer.from(candidateRoot, "hex");
    await expect(client.promoteEpoch(handle)).rejects.toThrow(/stale/);
    await expect(adopt(handle.generationId)).rejects.toThrow(
      /Invalid retained/,
    );
    await expect(
      adopt(Buffer.concat([stale.generationId, root])),
    ).rejects.toThrow(/stale/);
    await expect(
      adopt(Buffer.concat([handle.generationId, Buffer.alloc(32)])),
    ).rejects.toThrow(/stale/);
    expect(await client.hasRoot(candidateRoot)).toBe(false);
    await adopt(Buffer.concat([handle.generationId, root]));
    expect(await client.hasRoot(candidateRoot)).toBe(true);
    await expect(client.promoteEpoch(handle)).rejects.toThrow(/stale/);
    expect(await client.durableRoot()).toBe(base);

    // Collection can drop a detached base between apply and adoption.
    const child = await fork(candidateRoot);
    const next = await client.applyEvents(
      child,
      encodeNativeMpfEventLog(candidateRoot, [
        [{ type: "insert", key: kvKey(2), value: kvVal(2) }],
      ]),
    );
    await client.retainRoots([base]);
    await expect(
      adopt(
        Buffer.concat([
          child.generationId,
          Buffer.from(next.candidateRoot, "hex"),
        ]),
      ),
    ).rejects.toThrow(/RootNotRetained/);
    expect(await client.hasRoot(next.candidateRoot)).toBe(false);
    expect(await client.durableRoot()).toBe(base);
  });

  it("handles Epoch GC resurrection, rewind receipts, and retainRoots", async () => {
    const dbPath = await makeTempDir();
    const client = await NativeKvClient.open({
      dbPath,
      nodeCacheBytes: 4 * 1024 * 1024,
      initialRoot: NATIVE_MPF_EMPTY_ROOT,
    });
    clients.push(client);

    const promote = async (base: string, ops: NativeMpfEventOp[]) => {
      const h = await client.fork(base);
      await client.applyEvents(h, encodeNativeMpfEventLog(base, [ops]));
      return await client.promoteEpoch(h);
    };

    const e1 = await promote(NATIVE_MPF_EMPTY_ROOT, [
      { type: "insert", key: kvKey(1), value: kvVal(1) },
      { type: "insert", key: kvKey(2), value: kvVal(2) },
    ]);
    // Retire key 2 in epoch 2
    const e2 = await promote(e1.candidateRoot, [
      { type: "delete", key: kvKey(2) },
    ]);
    // Only the surviving leaf stays cached. Epoch 1 is still provable.
    expect((await client.diagnostics()).cachedNodes).toBe(1);
    const prior = await client.proveWitness(e1.candidateRoot, kvKey(2));
    expect(prior.value).toEqual(kvVal(2));
    // Resurrect identical key 2 in epoch 3
    const e3 = await promote(e2.candidateRoot, [
      { type: "insert", key: kvKey(2), value: kvVal(2) },
    ]);

    // Prune epochs < 3: resurrected nodes must survive!
    const pruned = await client.pruneBeforeEpoch(3);
    expect(pruned.skippedResurrected).toBeGreaterThan(0);

    const witnessAfterPrune = await client.proveWitness(
      e3.candidateRoot,
      kvKey(2),
      "membership",
    );
    expect(witnessAfterPrune.found).toBe(true);
    expect(witnessAfterPrune.value).toEqual(kvVal(2));

    // Rewind with receipt idempotency
    const e4 = await promote(e3.candidateRoot, [
      { type: "insert", key: kvKey(10), value: kvVal(10) },
    ]);
    const recHash = hashRecoveryId("recovery-test-1");
    const receipt = Buffer.from(
      JSON.stringify({ expected: e4.candidateRoot, target: e3.candidateRoot }),
    );
    const rw1 = await client.rewindToRoot({
      targetRoot: e3.candidateRoot,
      expectedRoot: e4.candidateRoot,
      recovery: { recoveryIdHash: recHash, receipt },
    });
    expect(rw1.targetRoot).toBe(e3.candidateRoot);
    // Replay same recoveryId + receipt is idempotent
    const rw2 = await client.rewindToRoot({
      targetRoot: e3.candidateRoot,
      expectedRoot: e4.candidateRoot,
      recovery: { recoveryIdHash: recHash, receipt },
    });
    expect(rw2.targetRoot).toBe(e3.candidateRoot);
    // Rewind to unretained root throws NativeMpfRootNotRetained
    await expect(
      client.rewindToRoot({ targetRoot: "aa".repeat(32) }),
    ).rejects.toBeInstanceOf(NativeMpfRootNotRetained);

    // retainRoots drops old roots while preserving durable root
    const retained = await client.retainRoots([e3.candidateRoot]);
    expect(retained.notRetained).toEqual([]);
    expect(await client.hasRoot(e3.candidateRoot)).toBe(true);
  });
});
