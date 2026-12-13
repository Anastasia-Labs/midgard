/**
 * The native owner's `retain` against the pinned child and its embedded Rust
 * binary KV store with Epoch GC: sliding-window pruning, protected roots
 * (durable root, on-disk marker, leased worker fork bases), canonical restore
 * refusal after drop, concurrent retain + promote/restore interleaving, and
 * side-branch `persistLedger` lifecycle.
 */
import { createHash } from "node:crypto";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { LedgerNotRetained } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  encodeNativeMpfEventLog,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  type NativeChildRpc,
  NativeMpfRpcKind,
  rpcStoreStats,
} from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { afterEach, beforeAll, describe, expect, it, vi } from "vitest";

import { NativeMpfWorkerPortClient } from "../src/services/mpf-native-owner/client.js";
import { NativeMpfRootNotRetained } from "../src/services/mpf-native-owner/protocol.js";
import {
  kvListRetainedRoots,
  kvReadNodes,
} from "../src/services/mpf-native-owner/service.kv-helpers.js";
import type {
  NativeMpfEventOp,
  NativeMpfOwnerServiceOptions,
} from "../src/services/mpf-native-owner/service.normalize-owner-options.js";
import { ProductionNativeMpfOwnerService } from "../src/services/mpf-native-owner/service.production-native-mpf-owner-service.js";
import { prepareEventFlatDigest } from "../src/workers/utils/mpf-event-flat-digest.js";
import { simDigest, simOutput } from "./helpers/landed-blocks-sim.universe.js";
import {
  nativeOwnerBinaryPath,
  nativeOwnerBinaryPresent,
  nativeOwnerBinarySha256,
  warnNativeOwnerBinaryAbsent,
} from "./helpers/native-owner-binary.js";
import {
  createOwnerService,
  seedOwnerLedger,
} from "./helpers/native-owner-ledger.js";
import { makeOutRefCbor } from "./midgard-output-helpers.js";

const binaryPresent = nativeOwnerBinaryPresent();
if (!binaryPresent) warnNativeOwnerBinaryAbsent("mpf-native-owner-retention");

const keyOf = (index: number) =>
  createHash("sha256").update(`retention-key-${index.toString()}`).digest();

const valueOf = (index: number, version: number) =>
  Buffer.concat([
    createHash("sha256")
      .update(`retention-value-${index.toString()}-${version.toString()}`)
      .digest(),
    Buffer.alloc(32, 7),
  ]);

const inserts = (from: number, count: number): NativeMpfEventOp[] =>
  Array.from({ length: count }, (_, offset) => ({
    type: "insert" as const,
    key: keyOf(from + offset),
    value: valueOf(from + offset, 0),
  }));

const rewrite = (index: number, version: number): NativeMpfEventOp[] => [
  { type: "delete", key: keyOf(index) },
  { type: "insert", key: keyOf(index), value: valueOf(index, version) },
];

type Held = {
  readonly durableRoot: string;
  readonly retained: Set<string>;
  readonly nodeCount: number;
  readonly reachable: Set<string>;
};

describe.skipIf(!binaryPresent)("native MPF owner retention", () => {
  const paths: string[] = [];
  const services = new Set<ProductionNativeMpfOwnerService>();
  let options: NativeMpfOwnerServiceOptions;

  beforeAll(async () => {
    await prepareEventFlatDigest();
    options = {
      binaryPath: nativeOwnerBinaryPath,
      binarySha256: nativeOwnerBinarySha256(),
    };
  });

  afterEach(async () => {
    await Promise.all([...services].map((service) => service.close()));
    services.clear();
    await Promise.all(
      paths.splice(0).map((path) => rm(path, { recursive: true, force: true })),
    );
  });

  const rpcOf = (service: ProductionNativeMpfOwnerService): NativeChildRpc =>
    (service as unknown as { rpc: NativeChildRpc }).rpc;

  const openOwner = async (
    extra: Partial<NativeMpfOwnerServiceOptions> = {},
  ) => {
    const directory = await mkdtemp(join(tmpdir(), "midgard-native-retain-"));
    paths.push(directory);
    const dbPath = join(directory, "ledger");
    await seedOwnerLedger(dbPath, SDK.EMPTY_MERKLE_TREE_ROOT);
    const service = await createOwnerService(dbPath, {
      ...options,
      ...extra,
    });
    services.add(service);

    const promote = async (ops: readonly NativeMpfEventOp[]) => {
      const base = (await service.diagnostics()).durableRoot;
      const handle = await service.fork(base);
      const applied = await service.applyEvents(
        handle,
        encodeNativeMpfEventLog(base, [ops]),
      );
      await service.promote(handle);
      return applied.candidateRoot;
    };

    const records = async (): Promise<Held> => {
      const rpc = rpcOf(service);
      const stats = await rpcStoreStats(rpc);
      const retained = new Set(await kvListRetainedRoots(rpc));
      const reachable = new Set<string>();
      let level: string[] = [...retained].filter(
        (h) => h !== SDK.EMPTY_MERKLE_TREE_ROOT,
      );
      while (level.length > 0) {
        const unread = [...new Set(level)].filter((h) => !reachable.has(h));
        if (unread.length === 0) break;
        const nodes = await kvReadNodes(rpc, unread);
        const next: string[] = [];
        for (let i = 0; i < unread.length; i += 1) {
          const hash = unread[i]!;
          const node = nodes[i];
          expect(node, `node ${hash}`).toBeDefined();
          reachable.add(hash);
          if (node?.__kind === "Branch") {
            for (const child of node.children) {
              if (child !== null && !reachable.has(child)) next.push(child);
            }
          }
        }
        level = next;
      }
      return {
        durableRoot: stats.durableRoot ?? "",
        retained,
        nodeCount: stats.nodeCount,
        reachable,
      };
    };

    return { service, dbPath, promote, records };
  };

  /** Every retained root's closure is intact and zero unreferenced nodes remain. */
  const expectExact = (held: Held) => {
    expect(held.nodeCount).toBe(held.reachable.size);
  };

  it("keeps the node count to the window's ledgers over more promotions than the window holds", async () => {
    const { service, promote, records } = await openOwner();
    const roots = [await promote(inserts(0, 48))];
    const written = new Set<string>();
    let held: Held | undefined;
    for (let version = 1; version <= 12; version += 1) {
      roots.push(await promote(rewrite(version % 48, version)));
      for (const hash of (await records()).reachable) written.add(hash);
      const window = roots.slice(-3);
      const { notRetained } = await service.retain(
        new Set(window),
        window.at(-1)!,
      );
      expect(notRetained).toEqual(new Set());
      held = await records();
      expect(held.retained).toEqual(new Set(window));
      expectExact(held);
    }
    expect(held!.nodeCount).toBeLessThan(written.size);
  });

  it("keeps its durable root, its marker and a leased fork base that the roots leave out", async () => {
    const injected = { armed: false };
    const owner = await openOwner({
      faultInjectionForTests(point) {
        if (injected.armed && point === "after_promotion_batch_before_ack")
          throw new Error("injected acknowledgement failure");
      },
    });
    const { service, promote } = owner;
    const leased = await promote(inserts(0, 8));
    const worker = new NativeMpfWorkerPortClient(service.createWorkerPort());
    const lease = await worker.fork(leased);
    const durable = await promote(rewrite(1, 1));
    const older = await promote(rewrite(2, 1));
    const newest = await promote(rewrite(3, 1));
    expect(older).not.toBe(newest);

    // PromoteEpoch commits on disk; injected ack failure leaves TS durableRoot at newest.
    injected.armed = true;
    const handle = await service.fork(newest);
    const ahead = await service.applyEvents(
      handle,
      encodeNativeMpfEventLog(newest, [rewrite(4, 1)]),
    );
    await expect(service.promote(handle)).rejects.toThrow(
      /injected acknowledgement failure/,
    );
    expect(service.currentDurableRoot()).toBe(newest);
    expect((await owner.records()).durableRoot).toBe(ahead.candidateRoot);

    await service.retain(new Set([durable]), newest);
    const held = await owner.records();
    expect(held.retained).toEqual(
      new Set([durable, newest, ahead.candidateRoot, leased]),
    );
    expectExact(held);
    for (const root of [newest, ahead.candidateRoot, leased]) {
      await service.ledger(root);
    }
    await expect(service.ledger(older)).rejects.toBeInstanceOf(
      LedgerNotRetained,
    );
    worker.close();
    expect(lease.baseRoot).toBe(leased);
  });

  const restore = async (
    service: ProductionNativeMpfOwnerService,
    targetRoot: string,
  ) => {
    const expectedRoot = (await service.diagnostics()).durableRoot;
    await service.restoreCanonicalRoot({
      recoveryId: createHash("sha256")
        .update(`${expectedRoot}:${targetRoot}`)
        .digest("hex"),
      expectedRoot,
      targetRoot,
    });
  };

  it("restores a retained root, refuses a dropped one, and reclaims orphaned nodes", async () => {
    const { service, promote, records } = await openOwner();
    const dropped = await promote(inserts(0, 48));
    const kept = await promote(rewrite(1, 1));
    const tip = await promote(rewrite(2, 1));

    await service.retain(new Set([kept]), tip);
    const refusal = await restore(service, dropped).then(
      () => undefined,
      (error: unknown) => error,
    );
    expect(refusal).toBeInstanceOf(NativeMpfRootNotRetained);
    expect((refusal as Error).cause).toBeInstanceOf(LedgerNotRetained);
    expect((await records()).durableRoot).toBe(tip);
    expect((await service.diagnostics()).durableRoot).toBe(tip);

    await restore(service, kept);
    expect((await records()).durableRoot).toBe(kept);
    expect(await promote(rewrite(3, 1))).not.toBe(kept);
    await service.retain(new Set(), service.currentDurableRoot());
    expectExact(await records());
  });

  it("orders concurrent retain and promotion cleanly and keeps the promoted root", async () => {
    const { service, promote, records } = await openOwner();
    const dropped = await promote(inserts(0, 600));
    const base = await promote([
      ...inserts(0, 600).map(({ key }) => ({ type: "delete" as const, key })),
      ...inserts(600, 1),
    ]);
    const retaining = service.retain(new Set(), base);
    const promoting = promote(rewrite(600, 1));
    const [candidate] = await Promise.all([promoting, retaining]);

    const held = await records();
    expect(held.retained.has(candidate)).toBe(true);
    expect(held.retained.has(dropped)).toBe(false);
    expectExact(held);
    expect(held.durableRoot).toBe(candidate);
    await service.ledger(candidate);
    expect(base).not.toBe(candidate);
  });

  it("refuses a restore called after a retain that drops its target", async () => {
    const { service, promote, records } = await openOwner();
    const dropped = await promote(inserts(0, 8));
    const tip = await promote(rewrite(1, 1));
    const retaining = service.retain(new Set(), tip);
    const restoring = restore(service, dropped).then(
      () => undefined,
      (error: unknown) => error,
    );
    await retaining;
    const refusal = await restoring;

    expect(refusal).toBeInstanceOf(NativeMpfRootNotRetained);
    expect((await records()).durableRoot).toBe(tip);
    expect((await service.diagnostics()).durableRoot).toBe(tip);
    const held = await records();
    expect(held.retained).toEqual(new Set([tip]));
    expectExact(held);
  });

  it("restores unpersisted replay after child replacement and preserves earlier ledger reads", async () => {
    const { service, records } = await openOwner();
    const root = service.currentDurableRoot();
    const insert = (index: number) => ({
      type: "insert" as const,
      outRef: makeOutRefCbor(simDigest("restore-replay"), index),
      output: simOutput(3_000_000n),
    });
    const first = await (await service.ledger(root)).apply([insert(0)]);
    const { maxEvents } = NATIVE_MPF_OWNER_DEFAULT_CAPS;
    const { ledger: second, roots } = await first.applySteps!([
      ...Array.from({ length: maxEvents }, () => []),
      [insert(1)],
    ]);
    expect(roots).toHaveLength(maxEvents + 1);
    expect(roots[maxEvents - 1]).toBe(first.root);
    expect(roots[maxEvents]).toBe(second.root);
    const [a, b] = [insert(0).outRef, insert(1).outRef];
    const prior = await first.read([a, b]);
    expect(prior.get(a.toString("hex"))?.output).toEqual(insert(0).output);
    expect(prior.get(b.toString("hex"))?.output).toBeUndefined();
    await rpcOf(service).close();
    await service.persistLedger(second);
    expect((await service.diagnostics()).childRestarts).toBe(1);
    const requests = vi.spyOn(rpcOf(service), "request");
    try {
      const read = await second.read([a, b]);
      expect(read.get(a.toString("hex"))?.output).toEqual(insert(0).output);
      expect(read.get(b.toString("hex"))?.output).toEqual(insert(1).output);
      await read.get(b.toString("hex"))!.proof();
      expect(requests.mock.calls.map(([kind]) => kind)).toEqual([
        NativeMpfRpcKind.ReadMembership,
        NativeMpfRpcKind.ProveWitness,
      ]);
    } finally {
      requests.mockRestore();
    }
    const held = await records();
    expect(held.durableRoot).toBe(root);
    expect(held.retained).toEqual(new Set([second.root]));
    expectExact(held);
  });

  it("persists a retained branch before a later retain while both worker forks are leased", async () => {
    const { service, promote, records } = await openOwner();
    const parent = await promote(inserts(0, 8));
    const tip = await promote(rewrite(1, 1));
    const worker = new NativeMpfWorkerPortClient(service.createWorkerPort());
    try {
      const a = await worker.fork(tip);
      const b = await worker.fork(tip);
      const ledger = await service.ledger(parent);
      const spend = (index: number) => ({
        type: "delete" as const,
        outRef: keyOf(index),
      });
      await expect(
        ledger.applySteps!([[spend(2)], [spend(2)]]),
      ).rejects.toMatchObject({
        name: "LedgerMutationRefused",
        reason: "absent",
      });
      const [batch, sibling] = await Promise.all([
        ledger.applySteps!([[spend(2)], [spend(3)]]),
        ledger.apply([spend(3)]),
      ]);
      const child = await sibling.apply([spend(2)]);
      expect(batch.roots).toEqual([
        (await ledger.apply([spend(2)])).root,
        child.root,
      ]);
      await expect(service.ledger(child.root)).rejects.toBeInstanceOf(
        LedgerNotRetained,
      );
      const [, retained] = await Promise.all([
        service.persistLedger(child),
        service.retain(new Set([parent, child.root]), tip),
        worker.applyEvents(a, encodeNativeMpfEventLog(tip, [rewrite(4, 1)])),
      ]);
      expect(retained.notRetained).toEqual(new Set());
      const old = await service.proveWitness(child.root, keyOf(1));
      expect(old.value).toEqual(valueOf(1, 0));
      expect((await service.proveWitness(child.root, keyOf(2))).found).toBe(
        false,
      );
      const held = await records();
      expect(held.durableRoot).toBe(tip);
      expect(held.retained).toEqual(new Set([parent, tip, child.root]));
      expectExact(held);
      await worker.discard(a);
      await worker.discard(b);
      await service.retain(new Set([child.root]), tip);
      const tail = await child.apply([spend(4)]);
      await service.persistLedger(tail);
      expect((await service.proveWitness(tail.root, keyOf(4))).found).toBe(
        false,
      );
    } finally {
      worker.close();
    }
  });

  it("keeps a ledger it is handed to persist, without moving its durable root, until a retain leaves it out", async () => {
    const { service, records } = await openOwner();
    const durable = (await service.diagnostics()).durableRoot;
    const after = await (
      await service.ledger(durable)
    ).apply([
      {
        type: "insert",
        outRef: makeOutRefCbor(simDigest("retention:persisted"), 0),
        output: simOutput(3_000_000n),
      },
    ]);
    await expect(service.ledger(after.root)).rejects.toBeInstanceOf(
      LedgerNotRetained,
    );

    await service.persistLedger(after);
    expect((await service.ledger(after.root)).root).toBe(after.root);
    expect((await service.diagnostics()).durableRoot).toBe(durable);
    const kept = await records();
    expect(kept.retained.has(after.root)).toBe(true);
    expectExact(kept);

    await service.retain(new Set([durable]), durable);
    await expect(service.ledger(after.root)).rejects.toBeInstanceOf(
      LedgerNotRetained,
    );
    expectExact(await records());
  });
});
