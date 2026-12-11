import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterAll, afterEach, describe, expect, it } from "vitest";

import {
  closeNativePhasClient,
  computeNativePhasRoot,
  encodeNativeMpfEventLog,
  hashRecoveryId,
  inspectNativeKvRoot,
  NATIVE_MPF_EMPTY_ROOT,
  NativeKvClient,
  type NativeMpfEventOp,
  NativeMpfMutationRefused,
  NativeMpfRootNotRetained,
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

  afterAll(async () => {
    await closeNativePhasClient();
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

    const phasRoot = await computeNativePhasRoot(phasEntries);
    expect(phasRoot).toBe(promoted.candidateRoot);
    expect(await computeNativePhasRoot([])).toBe(NATIVE_MPF_EMPTY_ROOT);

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
      await computeNativePhasRoot([
        { key: kvKey(1), value: kvVal(1) },
        { key: kvKey(2), value: kvVal(2) },
        { key: kvKey(3), value: kvVal(3) },
      ]),
    );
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
