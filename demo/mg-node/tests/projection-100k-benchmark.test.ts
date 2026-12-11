import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { Worker } from "node:worker_threads";

import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
} from "@al-ft/midgard-core/codec";
import type { ReplicaAppliedBlock } from "@al-ft/midgard-replica";
import { ALICE_ADDR_BYTES } from "@al-ft/midgard-replica/tests/test-block-builder";
import { afterEach, describe, expect, it } from "vitest";

import { MgNodeProjectionReader } from "../src/projection/reader.js";
import { MgNodeProjectionStore } from "../src/projection/store.js";
import {
  ALICE_ADDR,
  BOB_ADDR,
  BOB_ADDR_BYTES,
} from "./support/chain-fixture.js";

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

describe("mg-node 100k-tx SQLite projection throughput & concurrent reader latency", () => {
  it("applies a 100,000-tx landed block in < 5 s while concurrent WAL /utxos reads stay < 50 ms p99", async () => {
    const TX_COUNT = 100_000;
    const dir = mkdtempSync(join(tmpdir(), "mg-node-100k-proj-"));
    cleanups.push(() => rmSync(dir, { recursive: true, force: true }));
    const dbPath = join(dir, "projection.sqlite");

    const store = new MgNodeProjectionStore({ path: dbPath });
    cleanups.push(() => store.close());

    // Build 256 distinct valid enterprise addresses + ALICE/BOB for realistic B-tree & cache distribution.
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
      addrBytes[0] = 0x60; // testnet enterprise key-hash address header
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
    const sampleTxCborHex = Buffer.alloc(160, 0xab).toString("hex");

    // Deterministic non-monotonic 32-byte hashes (simulating random Blake2b-256 txIds).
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

    // Pre-build 100k seed UTxOs (to be spent) + 100k produced UTxOs + 100k tx_inclusions.
    const seedEntries = new Array<{ outRef: Buffer; output: Buffer }>(TX_COUNT);
    const spentList: string[] = new Array<string>(TX_COUNT);
    const producedMap = new Map<string, Buffer>();
    const txIds: string[] = new Array<string>(TX_COUNT);
    const transactions: (readonly [string, string])[] = new Array<
      readonly [string, string]
    >(TX_COUNT);
    const txIdScratch = Buffer.alloc(32);
    const newTxIdScratch = Buffer.alloc(32);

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
      spentList[i] = oldRef.toString("hex");

      fillPseudoHash(newTxIdScratch, i + 1, 0x22222222);
      const newTxIdHex = newTxIdScratch.toString("hex");
      txIds[i] = newTxIdHex;
      transactions[i] = [newTxIdHex, sampleTxCborHex];

      const newRef = encodeMidgardSpendInputItem({
        txId: newTxIdScratch,
        outputIndex: 0,
      });
      producedMap.set(
        newRef.toString("hex"),
        i < 50 ? aliceOut : i < 100 ? bobOut : distinctOutputs[i & 255]!,
      );
    }

    // Bootstrap initial 100,000 live UTxOs.
    await store.applySnapshotBootstrap({
      headerHash: "aa".repeat(28),
      utxosRoot: "11".repeat(32),
      headLevel: "final",
      ledger: {
        root: "11".repeat(32),
        entries: async function* () {
          for (const entry of seedEntries) yield entry;
        },
      } as unknown as Parameters<
        MgNodeProjectionStore["applySnapshotBootstrap"]
      >[0]["ledger"],
    });

    const reader = new MgNodeProjectionReader({ path: dbPath });
    cleanups.push(() => reader.close());
    expect(
      reader.querySpendableUtxosByAddress({ address: ALICE_ADDR, limit: 25 })
        .rows.length,
    ).toBe(26);

    const block100k = {
      headerHash: "bb".repeat(28),
      prevHeaderHash: "aa".repeat(28),
      header: {
        prevUtxosRoot: "11".repeat(32),
        utxosRoot: "22".repeat(32),
        transactionsRoot: "33".repeat(32),
        depositsRoot: "44".repeat(32),
        withdrawalsRoot: "55".repeat(32),
        forcedTransactionsRoot: "66".repeat(32),
        startTime: 10_000n,
        endTime: 30_000n,
        operatorVkey: "77".repeat(28),
      },
      blockTimeMs: 20_000,
      anchorSlot: 1_000,
      anchorHeight: 100,
      headLevel: "landed",
      txIds,
      depositIds: [],
      withdrawalIds: [],
      forcedTxIds: [],
      spent: spentList,
      produced: producedMap,
      transactions,
      payloadEnvelopeCbor: Buffer.alloc(1024, 0xcd),
      payload: {
        block_body: {
          txs: [],
          deposits: [],
          withdrawals: [],
          forced_txs: [],
        },
      },
    } as unknown as ReplicaAppliedBlock;

    // Spawn a separate OS thread running continuous MgNodeProjectionReader SQL queries
    // concurrently throughout the entire 100k-tx applyBlock + PASSIVE WAL checkpoint.
    const stopFlag = new Int32Array(new SharedArrayBuffer(4));
    const hotOutRefHex = seedEntries[0]!.outRef.toString("hex");
    const readerWorker = new Worker(
      `
          const { DatabaseSync } = require("node:sqlite");
          const { parentPort, workerData } = require("node:worker_threads");
          const stop = new Int32Array(workerData.stopBuffer);
          const db = new DatabaseSync(workerData.dbPath);
          db.exec("PRAGMA busy_timeout = 5000; PRAGMA query_only = ON; PRAGMA cache_size = -65536; PRAGMA temp_store = MEMORY; PRAGMA mmap_size = 268435456;");
          const byAddr = db.prepare("SELECT outref, address, output_cbor FROM live_utxos WHERE address = ? AND outref > ? ORDER BY outref ASC LIMIT ?");
          const byRef = db.prepare("SELECT output_cbor FROM live_utxos WHERE outref = ?");
          const emptyCursor = Buffer.alloc(0);
          const refBuf = Buffer.from(workerData.hotOutRefHex, "hex");
          const latencies = [];
          let errors = 0;
          parentPort.postMessage("ready");
          let iter = 0;
          while (Atomics.load(stop, 0) === 0) {
            const t0 = performance.now();
            try {
              if ((iter & 1) === 0) {
                byAddr.all(workerData.address, emptyCursor, 26);
              } else {
                byRef.get(refBuf);
              }
            } catch {
              errors += 1;
            }
            latencies.push(performance.now() - t0);
            iter += 1;
          }
          db.close();
          parentPort.postMessage({ count: latencies.length, errors, latencies });
        `,
      {
        eval: true,
        execArgv: [],
        workerData: {
          dbPath,
          address: ALICE_ADDR,
          hotOutRefHex,
          stopBuffer: stopFlag.buffer,
        },
      },
    );

    await new Promise<void>((resolve, reject) => {
      readerWorker.once("message", (m) => {
        if (m === "ready") resolve();
      });
      readerWorker.once("error", reject);
    });

    const readerResultPromise = new Promise<{
      count: number;
      errors: number;
      latencies: number[];
    }>((resolve, reject) => {
      readerWorker.once("message", (msg) =>
        resolve(msg as { count: number; errors: number; latencies: number[] }),
      );
      readerWorker.once("error", reject);
    });

    const applyStart = performance.now();
    store.applyBlock(block100k);
    const applyDurationMs = performance.now() - applyStart;

    Atomics.store(stopFlag, 0, 1);
    const readerResult = await readerResultPromise;
    await readerWorker.terminate();

    const sortedLat = [...readerResult.latencies].sort((a, b) => a - b);
    const p50 = percentile(sortedLat, 50);
    const p95 = percentile(sortedLat, 95);
    const p99 = percentile(sortedLat, 99);
    const maxLat = sortedLat[sortedLat.length - 1] ?? 0;

    console.info(
      `[100k-tx-projection] applyBlock=${applyDurationMs.toFixed(1)}ms, concurrentReads=${readerResult.count}, errors=${readerResult.errors}, p50=${p50.toFixed(2)}ms, p95=${p95.toFixed(2)}ms, p99=${p99.toFixed(2)}ms, max=${maxLat.toFixed(2)}ms`,
    );

    expect(applyDurationMs).toBeLessThan(5_000);
    expect(readerResult.errors).toBe(0);
    expect(readerResult.count).toBeGreaterThan(50);
    expect(p99).toBeLessThan(50);

    // Verify post-commit reader consistency on MgNodeProjectionReader.
    reader.refreshMeta();
    expect(reader.tip()?.headerHash).toBe("bb".repeat(28));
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
      reader.queryTxByHash(Buffer.from(txIds[TX_COUNT - 1]!, "hex")),
    ).toBeDefined();
  }, 30_000);
});
