/**
 * A worker reads a ledger through its owner port: trie nodes by hash
 * (`readNodes`) from the owner's ledger store, outputs from its own reader.
 * What it reads, the proofs it builds and the roots its applies give are
 * those of the owner's own ledger at the same root. A request that does not
 * name node hashes is refused.
 */
import { once } from "node:events";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  EMPTY_LEDGER_ROOT,
  LedgerOutputMissing,
  type StoredNode,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import { encodeNativeMpfEventLog } from "@al-ft/midgard-mpf-native";
import { afterAll, beforeAll, describe, expect, it, vi } from "vitest";

import { NativeMpfWorkerPortClient } from "../src/services/mpf-native-owner/client.js";
import type { ProductionNativeMpfOwnerService } from "../src/services/mpf-native-owner/service.production-native-mpf-owner-service.js";
import { workerLedger } from "../src/services/mpf-native-owner/worker-ledger.js";
import { prepareEventFlatDigest } from "../src/workers/utils/mpf-event-flat-digest.js";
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

const binaryPresent = nativeOwnerBinaryPresent();
if (!binaryPresent)
  warnNativeOwnerBinaryAbsent("mpf-native-owner-worker-reads");

const keys = [11, 22, 33].map((byte) => Buffer.alloc(32, byte));
const absent = Buffer.alloc(32, 44);
const outputOf = (key: Buffer) => Buffer.concat([Buffer.from("out:"), key]);
const outputs = (outRefs: readonly string[]) =>
  Promise.resolve(
    outRefs.map((outRef) => outputOf(Buffer.from(outRef, "hex"))),
  );

describe.skipIf(!binaryPresent)("worker reads through the owner port", () => {
  let directory = "";
  let service: ProductionNativeMpfOwnerService;
  let root = "";

  beforeAll(async () => {
    await prepareEventFlatDigest();
    directory = await mkdtemp(join(tmpdir(), "midgard-worker-reads-"));
    const levelPath = join(directory, "ledger");
    await seedOwnerLedger(levelPath, EMPTY_LEDGER_ROOT);
    service = await createOwnerService(
      levelPath,
      {
        binaryPath: nativeOwnerBinaryPath,
        binarySha256: nativeOwnerBinarySha256(),
      },
      outputs,
    );
    const handle = await service.fork(EMPTY_LEDGER_ROOT);
    root = (
      await service.applyEvents(
        handle,
        encodeNativeMpfEventLog(EMPTY_LEDGER_ROOT, [
          keys.map((key) => ({
            type: "insert" as const,
            key,
            value: outputOf(key),
          })),
        ]),
      )
    ).candidateRoot;
    await service.promote(handle);
  }, 60_000);

  afterAll(async () => {
    await service?.close();
    await rm(directory, { recursive: true, force: true });
  });

  it("reads outputs and proofs, and applies to the roots, the owner's ledger gives", async () => {
    const client = new NativeMpfWorkerPortClient(service.createWorkerPort());
    try {
      const readOutputs = vi.fn(outputs);
      const worker = workerLedger(client, root, readOutputs);
      const owner = await service.ledger(root);
      const nodeReads = vi.spyOn(client, "readNodes");
      const asked = [keys[1]!, absent, keys[0]!, keys[1]!];
      const [first, second] = keys.map((key) => key.toString("hex"));
      expect(
        await worker.held!([second!, absent.toString("hex"), first!]),
      ).toEqual([second, first]);
      expect(readOutputs).not.toHaveBeenCalled();
      const [fromWorker, fromOwner] = await Promise.all(
        [worker, owner].map((ledger) => ledger.read(asked)),
      );
      expect(nodeReads).not.toHaveBeenCalled();
      for (const key of asked) {
        const outRef = key.toString("hex");
        const read = fromWorker!.get(outRef)!;
        expect(read.output).toEqual(fromOwner!.get(outRef)!.output);
        expect(await read.proof()).toEqual(
          await fromOwner!.get(outRef)!.proof(),
        );
      }
      expect(fromWorker!.get(keys[1]!.toString("hex"))!.output).toEqual(
        outputOf(keys[1]!),
      );
      expect(fromWorker!.get(absent.toString("hex"))!.output).toBeUndefined();
      const deleted = [{ type: "delete" as const, outRef: keys[0]! }];
      const after = await worker.apply(deleted);
      expect(after.root).toBe((await owner.apply(deleted)).root);
      const reread = await after.read([keys[0]!, keys[1]!]);
      expect(reread.get(keys[0]!.toString("hex"))!.output).toBeUndefined();
      expect(reread.get(keys[1]!.toString("hex"))!.output).toEqual(
        outputOf(keys[1]!),
      );
      await expect(
        workerLedger(client, root, async () => []).read([keys[0]!]),
      ).rejects.toBeInstanceOf(LedgerOutputMissing);
    } finally {
      client.close();
    }
  });

  it("answers a hash the store does not hold with nothing", async () => {
    const client = new NativeMpfWorkerPortClient(service.createWorkerPort());
    try {
      const [rootNode, missing] = await client.readNodes([
        root,
        "ab".repeat(32),
      ]);
      expect(rootNode?.__kind).toBe("Branch");
      expect(missing).toBeUndefined();
    } finally {
      client.close();
    }
  });

  it.each([
    ["a string, not an array", "ab".repeat(32)],
    ["the root marker key", ["__root__"]],
    ["upper-case hex", ["AB".repeat(32)]],
    ["a short hash", ["ab".repeat(31)]],
    ["a number", [7]],
  ])("refuses a readNodes request naming %s", async (_, hashes) => {
    const port = service.createWorkerPort();
    try {
      port.postMessage({ requestId: 1, method: "readNodes", hashes });
      const [response] = (await once(port, "message")) as [
        Record<string, unknown>,
      ];
      expect(response).toMatchObject({ requestId: 1, ok: false });
    } finally {
      port.close();
    }
  });
});

describe("workerLedger readNodes microtask batching", () => {
  const leaf = (key: Buffer): StoredNode => ({
    __kind: "Leaf",
    prefix: "",
    key: key.toString("hex"),
    value: "00".repeat(32),
  });
  const branch = (children: readonly (string | null)[]): StoredNode => ({
    __kind: "Branch",
    prefix: "",
    children: Array.from({ length: 16 }, (_, index) => children[index] ?? null),
    size: children.filter((child) => child !== null).length,
  });

  it("coalesces concurrent sibling misses into one readNodes batch and caches hits", async () => {
    const childA = "aa".repeat(32);
    const childB = "bb".repeat(32);
    const rootHash = "11".repeat(32);
    const calls: string[][] = [];
    const table = new Map<string, StoredNode>([
      [
        rootHash,
        branch(
          Array.from({ length: 16 }, (_, i) => (i % 2 === 0 ? childA : childB)),
        ),
      ],
      [childA, leaf(keys[0]!)],
      [childB, leaf(keys[1]!)],
    ]);
    const ledger = workerLedger(
      {
        readNodes: vi.fn(async (hashes) => {
          calls.push([...hashes]);
          return hashes.map((hash: string) => table.get(hash));
        }),
      },
      rootHash,
      outputs,
    );
    await ledger.read([keys[0]!, keys[1]!, keys[2]!]);
    expect(calls[0]).toEqual([rootHash]);
    expect(calls[1]).toHaveLength(2);
    expect(new Set(calls[1])).toEqual(new Set([childA, childB]));
    expect(calls).toHaveLength(2);
    await ledger.read([keys[0]!, keys[1]!]);
    expect(calls).toHaveLength(2);
  });

  it("propagates missing hashes alongside sibling hits without failing the sibling", async () => {
    const rootHash = "22".repeat(32);
    const presentHash = "cc".repeat(32);
    const missingHash = "dd".repeat(32);
    const source = (
      workerLedger(
        {
          readNodes: async (hashes) =>
            hashes.map((hash) =>
              hash === presentHash ? leaf(keys[0]!) : undefined,
            ),
        },
        rootHash,
        outputs,
      ) as unknown as {
        source: { node: (h: string) => Promise<StoredNode | undefined> };
      }
    ).source;
    const [hit, miss] = await Promise.all([
      source.node(presentHash),
      source.node(missingHash),
    ]);
    expect(hit).toEqual(leaf(keys[0]!));
    expect(miss).toBeUndefined();
  });

  it("propagates sync throws, async rejections, and length mismatches and evicts failed cache entries", async () => {
    let mode: "sync" | "async" | "mismatch" | "ok" = "sync";
    const hashA = "a1".repeat(32);
    const hashB = "b2".repeat(32);
    const source = (
      workerLedger(
        {
          readNodes: (hashes) => {
            if (mode === "sync") throw new Error("sync boom");
            if (mode === "async")
              return Promise.reject(new Error("async boom"));
            if (mode === "mismatch") return Promise.resolve([]);
            return Promise.resolve(hashes.map(() => leaf(keys[0]!)));
          },
        },
        "00".repeat(32),
        outputs,
      ) as unknown as {
        source: { node: (h: string) => Promise<StoredNode | undefined> };
      }
    ).source;

    await expect(
      Promise.all([source.node(hashA), source.node(hashB)]),
    ).rejects.toThrow("sync boom");

    mode = "async";
    await expect(
      Promise.all([source.node(hashA), source.node(hashB)]),
    ).rejects.toThrow("async boom");

    mode = "mismatch";
    await expect(
      Promise.all([source.node(hashA), source.node(hashB)]),
    ).rejects.toThrow(/returned 0 node\(s\) for 2 hash\(es\)/);

    mode = "ok";
    const [a, b] = await Promise.all([source.node(hashA), source.node(hashB)]);
    expect(a).toEqual(leaf(keys[0]!));
    expect(b).toEqual(leaf(keys[0]!));
  });

  it("keeps concurrent batches isolated when a second batch starts while the first is in flight", async () => {
    const deferred: {
      hashes: readonly string[];
      resolve: (nodes: (StoredNode | undefined)[]) => void;
    }[] = [];
    const source = (
      workerLedger(
        {
          readNodes: (hashes) =>
            new Promise((resolve) => {
              deferred.push({ hashes: [...hashes], resolve });
            }),
        },
        "00".repeat(32),
        outputs,
      ) as unknown as {
        source: { node: (h: string) => Promise<StoredNode | undefined> };
      }
    ).source;

    const first = Promise.all([
      source.node("10".repeat(32)),
      source.node("20".repeat(32)),
    ]);
    await Promise.resolve();
    const second = source.node("30".repeat(32));
    await Promise.resolve();

    expect(deferred.map((entry) => entry.hashes)).toEqual([
      ["10".repeat(32), "20".repeat(32)],
      ["30".repeat(32)],
    ]);
    deferred[1]!.resolve([leaf(keys[2]!)]);
    deferred[0]!.resolve([leaf(keys[0]!), leaf(keys[1]!)]);
    expect(await second).toEqual(leaf(keys[2]!));
    expect(await first).toEqual([leaf(keys[0]!), leaf(keys[1]!)]);
  });
});
