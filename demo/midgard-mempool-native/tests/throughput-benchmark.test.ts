import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { performance } from "node:perf_hooks";

import { afterEach, describe, expect, it } from "vitest";

import { CausalMempool, type TxAdmissionInput } from "../src/index.js";

const tempDirs: string[] = [];

afterEach(() => {
  while (tempDirs.length > 0) {
    rmSync(tempDirs.pop()!, { recursive: true, force: true });
  }
});

const makeTxId = (seed: number): Uint8Array => {
  const buf = new Uint8Array(32);
  const view = new DataView(buf.buffer);
  view.setBigUint64(0, BigInt(seed), true);
  view.setBigUint64(
    8,
    (BigInt(seed) * 0x9e3779b97f4a7c15n) & 0xffffffffffffffffn,
    true,
  );
  return buf;
};

const makeOutref = (txSeed: number, index: number): Uint8Array => {
  const buf = new Uint8Array(36);
  buf.set(makeTxId(txSeed), 0);
  new DataView(buf.buffer).setUint32(32, index, true);
  return buf;
};

describe("Real fdatasync NVMe group-commit throughput & p99 latency", () => {
  it("sustains >= 15,000 durable TPS with < 15 ms p99 commit latency over N-API", async () => {
    const walDir = mkdtempSync(join(tmpdir(), "mg-mempool-bench-"));
    tempDirs.push(walDir);

    const pool = CausalMempool.open({
      walDir,
      segmentMaxBytes: 64n * 1024n * 1024n,
      groupCommitWindowUs: 2_000,
      groupCommitMaxRecords: 1_024,
      groupCommitMaxBytes: 2 * 1024 * 1024,
      syncMode: "fdatasync",
    });

    try {
      const concurrency = 8;
      const batchesPerLane = 100;
      const txsPerBatch = 64;
      const totalTxs = concurrency * batchesPerLane * txsPerBatch; // 51,200 txs
      const outputTemplate = new Uint8Array(48).fill(0xa1);
      const cborTemplate = new Uint8Array(320).fill(0x84);

      // Warm up V8 JIT and WAL file page cache with a small initial batch before
      // measuring steady-state sustained throughput & p99 commit latency.
      const warmupRes = await pool.admitBatch(
        [
          {
            submitSource: "native",
            fee: 100n,
            exUnitsMem: 0n,
            exUnitsSteps: 0n,
            txId: makeTxId(8_888_888),
            txCbor: cborTemplate,
            spentOutrefs: [makeOutref(8_888_880, 0)],
            producedOutputs: [
              { outref: makeOutref(8_888_888, 0), output: outputTemplate },
            ],
          },
        ],
        { allOrNothing: true },
      );
      expect(warmupRes.acceptedCount).toBe(1);

      // Pre-build realistic chained batches so we measure pure engine + N-API + fdatasync,
      // not JS test fixture allocation noise.
      const laneBatches: TxAdmissionInput[][][] = [];
      for (let lane = 0; lane < concurrency; lane += 1) {
        const batches: TxAdmissionInput[][] = [];
        let prevOutref = makeOutref(9_000_000 + lane, 0);
        for (let b = 0; b < batchesPerLane; b += 1) {
          const batch: TxAdmissionInput[] = [];
          for (let i = 0; i < txsPerBatch; i += 1) {
            const seed = (lane + 1) * 100_000 + b * txsPerBatch + i + 1;
            const out0 = makeOutref(seed, 0);
            const out1 = makeOutref(seed, 1);
            batch.push({
              submitSource: "native",
              fee: BigInt(250 + i),
              exUnitsMem: 0n,
              exUnitsSteps: 0n,
              txId: makeTxId(seed),
              txCbor: cborTemplate,
              spentOutrefs: [prevOutref],
              producedOutputs: [
                { outref: out0, output: outputTemplate },
                { outref: out1, output: outputTemplate },
              ],
            });
            prevOutref = out0;
          }
          batches.push(batch);
        }
        laneBatches.push(batches);
      }

      const latenciesMs: number[] = [];
      const startMs = performance.now();

      await Promise.all(
        laneBatches.map(async (batches) => {
          for (const batch of batches) {
            const t0 = performance.now();
            const res = await pool.admitBatch(batch, { allOrNothing: true });
            const elapsed = performance.now() - t0;
            expect(res.acceptedCount).toBe(txsPerBatch);
            latenciesMs.push(elapsed);
          }
        }),
      );

      const wallSec = (performance.now() - startMs) / 1000;
      const durableTps = totalTxs / wallSec;
      latenciesMs.sort((a, b) => a - b);
      const p50 = latenciesMs[Math.floor(latenciesMs.length * 0.5)]!;
      const p95 = latenciesMs[Math.floor(latenciesMs.length * 0.95)]!;
      const p99 = latenciesMs[Math.floor(latenciesMs.length * 0.99)]!;
      const max = latenciesMs[latenciesMs.length - 1]!;
      const diag = pool.diagnostics();

      console.log(
        `[NVMe fdatasync N-API bench] totalTxs=${totalTxs} wall=${wallSec.toFixed(3)}s ` +
          `durableTps=${Math.round(durableTps)} p50=${p50.toFixed(2)}ms ` +
          `p95=${p95.toFixed(2)}ms p99=${p99.toFixed(2)}ms max=${max.toFixed(2)}ms ` +
          `fsyncs=${diag.totalFsyncs.toString()} maxFsync=${(Number(diag.maxFsyncLatencyUs) / 1000).toFixed(2)}ms ` +
          `avgTxsPerFsync=${(totalTxs / Number(diag.totalFsyncs || 1n)).toFixed(1)}`,
      );

      expect(diag.pendingTxCount).toBe(BigInt(totalTxs + 1));
      expect(diag.totalFsyncs).toBeGreaterThan(0n);
      expect(durableTps).toBeGreaterThanOrEqual(15_000);
      expect(p99).toBeLessThan(15);
    } finally {
      pool.close();
    }
  });
});
