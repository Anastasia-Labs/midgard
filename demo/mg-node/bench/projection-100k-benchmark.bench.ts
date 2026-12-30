import { once } from "node:events";
import { mkdtempSync, rmSync, statSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { Worker } from "node:worker_threads";

import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
} from "@al-ft/midgard-core/codec";
import { ALICE_ADDR_BYTES } from "@al-ft/midgard-replica/tests/test-block-builder";
import { afterEach, describe, expect, it } from "vitest";

import { MgNodeProjectionReader } from "../src/projection/reader.js";
import { MgNodeProjectionStore } from "../src/projection/store.js";
import { bulkProjectionBlock } from "../tests/support/bulk-projection.js";
import {
  ALICE_ADDR,
  BOB_ADDR,
  BOB_ADDR_BYTES,
} from "../tests/support/chain-fixture.js";

const cleanups: (() => void)[] = [];

afterEach(() => {
  while (cleanups.length > 0) cleanups.pop()!();
});

const percentile = (sorted: readonly number[], p: number): number => {
  if (sorted.length === 0) return 0;
  const idx = Math.min(
    sorted.length - 1,
    Math.max(0, Math.ceil((p / 100) * sorted.length) - 1),
  );
  return sorted[idx]!;
};

type ReaderResult = {
  byAddress: number[];
  byOutRef: number[];
  errors: number;
};

const summarizeReads = (workload: string, times: number[]) => {
  times.sort((a, b) => a - b);
  return {
    workload,
    operations: times.length,
    samples: times.length,
    latencyMs: {
      p50: percentile(times, 50),
      p95: percentile(times, 95),
      p99: percentile(times, 99),
    },
    maxMs: times.at(-1),
  };
};

describe("mg-node 100k-tx SQLite projection throughput & concurrent reader latency", () => {
  it("applies a 100,000-tx landed block in < 5 s while concurrent SQLite WAL queries stay < 50 ms p99", async () => {
    const TX_COUNT = 100_000;
    const dir = mkdtempSync(join(tmpdir(), "mg-node-100k-proj-"));
    cleanups.push(() => rmSync(dir, { recursive: true, force: true }));
    const dbPath = join(dir, "projection.sqlite");

    const store = new MgNodeProjectionStore({ path: dbPath });
    cleanups.push(() => store.close());

    const distinctOutputs: Buffer[] = [
      encodeMidgardTxOutput({
        address: ALICE_ADDR_BYTES,
        value: { lovelace: 2_000_000n, assets: new Map() },
      }),
      encodeMidgardTxOutput({
        address: BOB_ADDR_BYTES,
        value: { lovelace: 1_900_000n, assets: new Map() },
      }),
    ];
    for (let a = 2; a < 256; a += 1) {
      const addrBytes = Buffer.alloc(29);
      addrBytes[0] = 0x60;
      addrBytes.writeUInt32BE((a * 2654435761) >>> 0, 1);
      addrBytes.writeUInt32BE((a * 2246822519) >>> 0, 25);
      distinctOutputs.push(
        encodeMidgardTxOutput({
          address: addrBytes,
          value: { lovelace: 1_500_000n + BigInt(a), assets: new Map() },
        }),
      );
    }
    const aliceOut = distinctOutputs[0]!;
    const bobOut = distinctOutputs[1]!;

    const fillPseudoHash = (buf: Buffer, seed: number, salt: number): void => {
      let x = (seed ^ salt) >>> 0;
      for (let w = 0; w < 8; w += 1) {
        x = Math.imul(x ^ (x >>> 16), 0x45d9f3b) >>> 0;
        x = Math.imul(x ^ (x >>> 16), 0x45d9f3b) >>> 0;
        x = (x ^ (x >>> 16)) >>> 0;
        buf.writeUInt32BE(x, w * 4);
        x = (x + 0x9e3779b9) >>> 0;
      }
    };

    const seedEntries = new Array<{ outRef: Buffer; output: Buffer }>(TX_COUNT);
    const outputs = new Array<Buffer>(TX_COUNT);
    const txIdScratch = Buffer.alloc(32);

    for (let i = 0; i < TX_COUNT; i += 1) {
      fillPseudoHash(txIdScratch, i + 1, 0x11111111);
      const oldRef = encodeMidgardSpendInputItem({
        txId: txIdScratch,
        outputIndex: 0,
      });
      seedEntries[i] = {
        outRef: oldRef,
        output: i < 100 ? aliceOut : distinctOutputs[i & 255]!,
      };
      outputs[i] =
        i < 50 ? aliceOut : i < 100 ? bobOut : distinctOutputs[i & 255]!;
    }

    // The block spends every seed input. Keep the point lookup live across commit.
    const hotOutRef = encodeMidgardSpendInputItem({
      txId: txIdScratch,
      outputIndex: 1,
    });
    const bootstrapStart = performance.now();
    await store.applySnapshotBootstrap({
      headerHash: "aa".repeat(28),
      utxosRoot: "11".repeat(32),
      headLevel: "final",
      ledger: {
        root: "11".repeat(32),
        entries: async function* () {
          for (const entry of seedEntries) yield entry;
          yield { outRef: hotOutRef, output: aliceOut };
        },
      } as unknown as Parameters<
        MgNodeProjectionStore["applySnapshotBootstrap"]
      >[0]["ledger"],
    });

    const bootstrapMs = performance.now() - bootstrapStart;

    const reader = new MgNodeProjectionReader({ path: dbPath });
    cleanups.push(() => reader.close());
    expect(
      reader.querySpendableUtxosByAddress({ address: ALICE_ADDR, limit: 25 })
        .rows.length,
    ).toBe(26);

    const block100k = await bulkProjectionBlock(
      seedEntries.map(({ outRef }) => outRef),
      outputs,
    );

    const stopFlag = new Int32Array(new SharedArrayBuffer(4));
    const readerWorker = new Worker(
      `
          const { DatabaseSync } = require("node:sqlite");
          const { parentPort, workerData } = require("node:worker_threads");
          const stop = new Int32Array(workerData.stopBuffer);
          const db = new DatabaseSync(workerData.dbPath);
          db.exec("PRAGMA busy_timeout = 5000; PRAGMA query_only = ON; PRAGMA cache_size = -65536; PRAGMA temp_store = MEMORY; PRAGMA mmap_size = 268435456;");
          const byAddr = db.prepare("SELECT outref, address, output_cbor FROM live_utxos WHERE address = ? AND outref > ? AND spent_seq IS NULL ORDER BY outref ASC LIMIT ?");
          const byRef = db.prepare("SELECT output_cbor FROM live_utxos WHERE outref = ? AND spent_seq IS NULL");
          const emptyCursor = Buffer.alloc(0);
          const byAddress = [];
          const byOutRef = [];
          let errors = 0;
          parentPort.postMessage("ready");
          while (Atomics.load(stop, 0) === 0) {
            try {
              const start = performance.now();
              const rows = byAddr.all(workerData.address, emptyCursor, 26);
              byAddress.push(performance.now() - start);
              if (rows.length === 0) errors += 1;

              const refStart = performance.now();
              const row = byRef.get(workerData.hotOutRef);
              byOutRef.push(performance.now() - refStart);
              if (!(row?.output_cbor instanceof Uint8Array)) errors += 1;
            } catch {
              errors += 1;
            }
          }
          db.close();
          parentPort.postMessage({ byAddress, byOutRef, errors });
        `,
      {
        eval: true,
        execArgv: [],
        workerData: {
          dbPath,
          address: ALICE_ADDR,
          hotOutRef,
          stopBuffer: stopFlag.buffer,
        },
      },
    );

    let applyDurationMs: number;
    let readerResult: ReaderResult;
    try {
      await once(readerWorker, "message");
      try {
        const applyStart = performance.now();
        store.applyBlock(block100k);
        applyDurationMs = performance.now() - applyStart;
      } finally {
        Atomics.store(stopFlag, 0, 1);
      }
      [readerResult] = await once(readerWorker, "message");
    } finally {
      await readerWorker.terminate();
    }

    const applyTps = TX_COUNT / (applyDurationMs / 1000);
    const dbWalMiB =
      (statSync(dbPath).size + statSync(`${dbPath}-wal`).size) / 1024 ** 2;
    const memory = {
      scope: "process",
      rssMiB: process.memoryUsage.rss() / 1024 ** 2,
      hwmMiB: process.resourceUsage().maxRSS / 1024,
    };
    const reads = [
      summarizeReads("projection-reads-by-address", readerResult.byAddress),
      summarizeReads("projection-reads-by-outref", readerResult.byOutRef),
    ];
    const sortedLat = readerResult.byAddress
      .concat(readerResult.byOutRef)
      .sort((a, b) => a - b);
    const p99 = percentile(sortedLat, 99);
    console.info(
      `[100k-tx-projection] bootstrap=${bootstrapMs.toFixed(1)}ms, applyBlock=${applyDurationMs.toFixed(1)}ms (${applyTps.toFixed(0)} tx/s), DB+WAL=${dbWalMiB.toFixed(1)} MiB, concurrentReads=${sortedLat.length}, errors=${readerResult.errors}`,
    );

    const emit = (metrics: object) =>
      console.info(
        `VERIFY_PR_BENCH ${JSON.stringify({ suite: "mg-node-projection", ...metrics, memory })}`,
      );
    emit({
      workload: "projection-apply-100k",
      operations: TX_COUNT,
      samples: 1,
      durationMs: applyDurationMs,
      throughput: { value: applyTps, unit: "tx/s" },
      latencyMs: { p50: null, p95: null, p99: null },
      bootstrapMs,
      dbWalMiB,
      target: { metric: "durationMs", operator: "<", value: 5_000 },
      status: applyDurationMs < 5_000 ? "passed" : "failed",
    });
    for (const read of reads) {
      emit({
        ...read,
        durationMs: null,
        throughput: null,
        target: { metric: "latencyMs.p99", operator: "<", value: 50 },
        status:
          read.latencyMs.p99 < 50 &&
          readerResult.errors === 0 &&
          sortedLat.length > 50
            ? "passed"
            : "failed",
      });
    }

    expect(applyDurationMs).toBeLessThan(5_000);
    expect(readerResult.errors).toBe(0);
    expect(sortedLat.length).toBeGreaterThan(50);
    expect(p99).toBeLessThan(50);
    for (const read of reads) {
      expect(read.latencyMs.p99).toBeLessThan(50);
    }

    reader.refreshMeta();
    expect(reader.tip()?.headerHash).toBe(block100k.headerHash);
    expect(reader.tip()?.seq).toBe(1);
    expect(
      reader.querySpendableUtxosByAddress({ address: ALICE_ADDR, limit: 100 })
        .rows.length,
    ).toBe(101);
    expect(
      reader.querySpendableUtxosByAddress({ address: BOB_ADDR, limit: 25 }).rows
        .length,
    ).toBe(26);
    expect(
      reader.queryTxByHash(Buffer.from(block100k.txIds[TX_COUNT - 1]!, "hex")),
    ).toBeDefined();
  });
});
