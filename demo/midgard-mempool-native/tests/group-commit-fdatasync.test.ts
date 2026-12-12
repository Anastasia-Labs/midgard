import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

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

describe("Real fdatasync group-commit coalescing", () => {
  it("coalesces concurrent chained batches across real fdatasync commits and recovers 100%", async () => {
    const walDir = mkdtempSync(join(tmpdir(), "mg-mempool-group-commit-"));
    tempDirs.push(walDir);

    const concurrency = 8;
    const batchesPerLane = 12;
    const txsPerBatch = 32;
    const totalTxs = concurrency * batchesPerLane * txsPerBatch; // 3,072 durable txs
    const outputTemplate = new Uint8Array(48).fill(0xa1);
    const cborTemplate = new Uint8Array(240).fill(0x84);

    const pool = CausalMempool.open({
      walDir,
      segmentMaxBytes: 16n * 1024n * 1024n,
      groupCommitWindowUs: 2_000,
      groupCommitMaxRecords: 1_024,
      groupCommitMaxBytes: 2 * 1024 * 1024,
      syncMode: "fdatasync",
    });

    try {
      const laneBatches: TxAdmissionInput[][][] = [];
      for (let lane = 0; lane < concurrency; lane += 1) {
        const batches: TxAdmissionInput[][] = [];
        let prevOutref = makeOutref(7_000_000 + lane, 0);
        for (let b = 0; b < batchesPerLane; b += 1) {
          const batch: TxAdmissionInput[] = [];
          for (let i = 0; i < txsPerBatch; i += 1) {
            const seed = (lane + 1) * 100_000 + b * txsPerBatch + i + 1;
            const out0 = makeOutref(seed, 0);
            batch.push({
              submitSource: "native",
              fee: BigInt(250 + i),
              exUnitsMem: 0n,
              exUnitsSteps: 0n,
              txId: makeTxId(seed),
              txCbor: cborTemplate,
              spentOutrefs: [prevOutref],
              producedOutputs: [{ outref: out0, output: outputTemplate }],
            });
            prevOutref = out0;
          }
          batches.push(batch);
        }
        laneBatches.push(batches);
      }

      await Promise.all(
        laneBatches.map(async (batches) => {
          for (const batch of batches) {
            const res = await pool.admitBatch(batch, { allOrNothing: true });
            expect(res.acceptedCount).toBe(txsPerBatch);
          }
        }),
      );

      const diag = pool.diagnostics();
      expect(diag.pendingTxCount).toBe(BigInt(totalTxs));
      expect(diag.durableHeadSeq).toBe(BigInt(totalTxs));
      expect(diag.totalFsyncs).toBeGreaterThan(0n);
      const avgTxsPerFsync = totalTxs / Number(diag.totalFsyncs);
      expect(avgTxsPerFsync).toBeGreaterThan(txsPerBatch);
    } finally {
      pool.close();
    }

    const reopened = CausalMempool.open({ walDir, syncMode: "fdatasync" });
    try {
      expect(reopened.openSummary.recoveredTxCount).toBe(BigInt(totalTxs));
      expect(reopened.openSummary.truncatedTailBytes).toBe(0n);
      const ordered = reopened.peekCausalBatch({
        order: "accept_seq",
        maxTxs: totalTxs + 10,
        includeCbor: false,
      });
      expect(ordered).toHaveLength(totalTxs);
      const seen = new Set<bigint>();
      for (const tx of ordered) {
        for (const p of tx.parentSeqs) {
          expect(seen.has(p)).toBe(true);
        }
        seen.add(tx.acceptSeq);
      }
    } finally {
      reopened.close();
    }
  });
});
