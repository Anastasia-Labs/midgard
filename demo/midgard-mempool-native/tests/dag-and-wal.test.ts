import { mkdtempSync, readdirSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterEach, describe, expect, it } from "vitest";

import {
  CausalMempool,
  crc32c,
  decodeWalFrames,
  type SelectedTx,
  type TxAdmissionInput,
} from "../src/index.js";

const tempDirs: string[] = [];

const makeTempDir = (prefix: string): string => {
  const dir = mkdtempSync(join(tmpdir(), prefix));
  tempDirs.push(dir);
  return dir;
};

afterEach(() => {
  while (tempDirs.length > 0) {
    const dir = tempDirs.pop()!;
    rmSync(dir, { recursive: true, force: true });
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
  view.setBigUint64(16, BigInt(seed) ^ 0xa5a55a5a12345678n, true);
  view.setBigUint64(24, BigInt(seed) + 0x1337n, true);
  return buf;
};

const makeOutref = (txSeed: number, index: number): Uint8Array => {
  const buf = new Uint8Array(36);
  buf.set(makeTxId(txSeed), 0);
  new DataView(buf.buffer).setUint32(32, index, true);
  return buf;
};

const makeOutput = (seed: number): Uint8Array => {
  const buf = new Uint8Array(48);
  buf.fill(0xa1);
  new DataView(buf.buffer).setBigUint64(0, BigInt(seed), true);
  return buf;
};

const makeTx = (
  seed: number,
  fee: bigint,
  spentOutrefs: readonly Uint8Array[],
  producedCount = 1,
  opts?: {
    readonly cborLen?: number;
    readonly exUnitsMem?: bigint;
    readonly exUnitsSteps?: bigint;
    readonly submitSource?: "native" | "peer";
  },
): TxAdmissionInput => {
  const cbor = new Uint8Array(opts?.cborLen ?? 200);
  cbor.fill(0x84);
  new DataView(cbor.buffer).setBigUint64(0, BigInt(seed), true);
  const producedOutputs = [];
  for (let i = 0; i < producedCount; i += 1) {
    producedOutputs.push({
      outref: makeOutref(seed, i),
      output: makeOutput(seed * 100 + i),
    });
  }
  return {
    submitSource: opts?.submitSource ?? "native",
    fee,
    exUnitsMem: opts?.exUnitsMem ?? 0n,
    exUnitsSteps: opts?.exUnitsSteps ?? 0n,
    txId: makeTxId(seed),
    txCbor: cbor,
    spentOutrefs,
    producedOutputs,
  };
};

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

const assertStrictTopological = (txs: readonly SelectedTx[]): void => {
  const seen = new Set<bigint>();
  for (const tx of txs) {
    for (const parentSeq of tx.parentSeqs) {
      expect(seen.has(parentSeq)).toBe(true);
    }
    expect(seen.has(tx.acceptSeq)).toBe(false);
    seen.add(tx.acceptSeq);
  }
};

describe("@al-ft/midgard-mempool-native CausalMempool", () => {
  it("matches RFC 3720 CRC32C check vector in TypeScript wire helper", () => {
    expect(crc32c(new Uint8Array())).toBe(0);
    expect(crc32c(Buffer.from("123456789"))).toBe(0xe3069283);
  });

  it("enforces depth-50 causal chain ordering, watermark advancement, and double-spend rejection", async () => {
    const walDir = makeTempDir("mg-mempool-depth50-");
    const baseOutref = makeOutref(900_000, 0);
    const pool = CausalMempool.open(
      {
        walDir,
        requireBaseUtxos: true,
        groupCommitWindowUs: 500,
      },
      [{ outref: baseOutref, output: makeOutput(900_000) }],
    );

    try {
      let prev = baseOutref;
      for (let start = 1; start <= 50; start += 10) {
        const batch: TxAdmissionInput[] = [];
        for (let i = start; i < start + 10; i += 1) {
          batch.push(makeTx(i, BigInt(i * 100), [prev], 1));
          prev = makeOutref(i, 0);
        }
        const admitted = await pool.admitBatch(batch, { allOrNothing: true });
        expect(admitted.acceptedCount).toBe(10);
        expect(admitted.rejectedCount).toBe(0);
        expect(admitted.firstAcceptSeq).toBe(BigInt(start));
        expect(admitted.lastAcceptSeq).toBe(BigInt(start + 9));
      }

      const orderedBySeq = pool.peekCausalBatch({
        order: "accept_seq",
        maxTxs: 100,
      });
      expect(orderedBySeq).toHaveLength(50);
      assertStrictTopological(orderedBySeq);
      expect(orderedBySeq.map((t) => t.acceptSeq)).toEqual(
        Array.from({ length: 50 }, (_, i) => BigInt(i + 1)),
      );

      const orderedByFee = pool.peekCausalBatch({
        order: "ancestor_fee_rate",
        maxTxs: 100,
      });
      expect(orderedByFee).toHaveLength(50);
      assertStrictTopological(orderedByFee);

      // Advance own-block watermark through seq 30; seqs 31..50 must survive intact.
      const headerHash = new Uint8Array(28).fill(0x42);
      const wm = await pool.advanceWatermark(30n, headerHash);
      expect(wm.committedThroughSeq).toBe(30n);
      expect(wm.retiredTxCount).toBe(30n);
      expect(wm.remainingPendingCount).toBe(20n);

      const remaining = pool.peekCausalBatch({ maxTxs: 100 });
      expect(remaining).toHaveLength(20);
      expect(remaining[0]!.acceptSeq).toBe(31n);
      expect(remaining[0]!.parentSeqs).toEqual([]);
      assertStrictTopological(remaining);

      // Spending committed U30 (already spent by pending tx 31) must be rejected as double_spend.
      const doubleSpend = await pool.admitBatch([
        makeTx(99_999, 50_000n, [makeOutref(30, 0)], 1),
      ]);
      expect(doubleSpend.acceptedCount).toBe(0);
      expect(doubleSpend.results[0]!.status).toBe("double_spend");

      // Missing base input must be rejected cleanly without polluting DAG.
      const missing = await pool.admitBatch([
        makeTx(99_998, 50_000n, [makeOutref(777_777, 0)], 1),
      ]);
      expect(missing.acceptedCount).toBe(0);
      expect(missing.results[0]!.status).toBe("missing_input");
      expect(pool.hasTx(makeTxId(99_998))).toBe(false);
    } finally {
      pool.close();
    }

    // Reopen from disk and confirm watermark + 20 surviving chained txs recover identically.
    const reopened = CausalMempool.open({ walDir, groupCommitWindowUs: 500 });
    try {
      expect(reopened.openSummary.committedThroughSeq).toBe(30n);
      expect(hex(reopened.openSummary.committedHeaderHash)).toBe(
        "42".repeat(28),
      );
      expect(reopened.openSummary.recoveredTxCount).toBe(20n);
      const recovered = reopened.peekCausalBatch({ maxTxs: 100 });
      expect(recovered).toHaveLength(20);
      expect(recovered[0]!.acceptSeq).toBe(31n);
      expect(recovered[19]!.acceptSeq).toBe(50n);
      assertStrictTopological(recovered);
    } finally {
      reopened.close();
    }
  });

  it("supports CPFP ancestor fee-rate ordering, ExUnits weighting, and cascading eviction", async () => {
    const walDir = makeTempDir("mg-mempool-cpfp-");
    const pool = CausalMempool.open({ walDir, groupCommitWindowUs: 300 });
    try {
      // Low-fee parent (10) lifted by high-fee child (10_000): package rate = 50.05.
      const parent = makeTx(1, 10n, [makeOutref(1000, 0)], 1, { cborLen: 100 });
      const child = makeTx(2, 10_000n, [makeOutref(1, 0)], 1, { cborLen: 100 });
      // Standalone medium tx: rate = 10.0.
      const medium = makeTx(3, 1_000n, [makeOutref(1001, 0)], 1, {
        cborLen: 100,
      });
      // Script spam tx: 100 bytes, fee 2000, huge ExUnits -> low effective rate!
      const scriptSpam = makeTx(4, 2_000n, [makeOutref(1002, 0)], 1, {
        cborLen: 100,
        exUnitsMem: 15_000_000n,
        exUnitsSteps: 8_000_000_000n,
      });
      // Low-fee parent (10) + low-fee child (20) => descendant rate 0.15 < child 0.20 => cascades together!
      const lowParent = makeTx(5, 10n, [makeOutref(1003, 0)], 1, {
        cborLen: 100,
      });
      const lowChild = makeTx(6, 20n, [makeOutref(5, 0)], 1, { cborLen: 100 });

      const res = await pool.admitBatch(
        [parent, child, medium, scriptSpam, lowParent, lowChild],
        { allOrNothing: true },
      );
      expect(res.acceptedCount).toBe(6);

      const prioritized = pool.peekCausalBatch({
        order: "ancestor_fee_rate",
        maxTxs: 6,
      });
      assertStrictTopological(prioritized);
      expect(prioritized.slice(0, 3).map((t) => t.acceptSeq)).toEqual([
        1n,
        2n,
        3n,
      ]);

      // Script spam (rate = 2000 / 23100 = 0.086) is lowest -> evicted first!
      const ev1 = pool.evictLowestFee(1);
      expect(ev1.evicted.map((e) => e.acceptSeq)).toEqual([4n]);

      // Next lowest is lowParent (desc rate 0.15) -> cascades cleanly to lowChild!
      const ev2 = pool.evictLowestFee(1);
      const ev2Seqs = ev2.evicted
        .map((e) => e.acceptSeq)
        .sort((a, b) => Number(a - b));
      expect(ev2Seqs).toEqual([5n, 6n]);
      expect(pool.hasTx(makeTxId(5))).toBe(false);
      expect(pool.hasTx(makeTxId(6))).toBe(false);
      // CPFP pair (1, 2) and medium (3) remain intact!
      expect(pool.hasTx(makeTxId(1))).toBe(true);
      expect(pool.hasTx(makeTxId(2))).toBe(true);
    } finally {
      pool.close();
    }
  });

  it("handles foreign-block partial inclusion, conflict cascade, cursor streaming, and O(1) pruning", async () => {
    const walDir = makeTempDir("mg-mempool-reconcile-");
    const pool = CausalMempool.open({
      walDir,
      segmentMaxBytes: 4096n,
      groupCommitWindowUs: 300,
    });
    try {
      // Chain A: 1 -> 2 -> 3 (foreign block includes 1, leaves 2 -> 3)
      // Chain B: 4 -> 5 -> 6 (foreign block conflicts on 4's base input -> evicts 4, 5, 6)
      const batch1 = [
        makeTx(1, 100n, [makeOutref(2000, 0)], 1),
        makeTx(2, 100n, [makeOutref(1, 0)], 1),
        makeTx(3, 100n, [makeOutref(2, 0)], 1),
        makeTx(4, 100n, [makeOutref(2001, 0)], 1),
        makeTx(5, 100n, [makeOutref(4, 0)], 1),
        makeTx(6, 100n, [makeOutref(5, 0)], 1),
      ];
      expect(
        (await pool.admitBatch(batch1, { allOrNothing: true })).acceptedCount,
      ).toBe(6);

      const rec = pool.reconcileForeignBlock({
        includedTxIds: [makeTxId(1)],
        conflictSpentOutrefs: [makeOutref(2000, 0), makeOutref(2001, 0)],
      });
      expect(rec.includedRemoved.map(hex)).toEqual([hex(makeTxId(1))]);
      expect(new Set(rec.conflictedEvicted.map(hex))).toEqual(
        new Set([hex(makeTxId(4)), hex(makeTxId(5)), hex(makeTxId(6))]),
      );
      expect(rec.survivingCount).toBe(2n);

      const surviving = pool.peekCausalBatch({ maxTxs: 10 });
      expect(surviving.map((t) => t.acceptSeq)).toEqual([2n, 3n]);
      expect(surviving[0]!.parentSeqs).toEqual([]);
      expect(surviving[1]!.parentSeqs).toEqual([2n]);

      // Push enough batches to rotate across many segments, then test cursor reads + O(1) pruning.
      for (let b = 0; b < 15; b += 1) {
        const chunk: TxAdmissionInput[] = [];
        for (let j = 0; j < 10; j += 1) {
          const seed = 100 + b * 10 + j;
          chunk.push(
            makeTx(seed, 200n, [makeOutref(50_000 + seed, 0)], 1, {
              cborLen: 260,
              submitSource: seed % 2 === 0 ? "peer" : "native",
            }),
          );
        }
        expect(
          (await pool.admitBatch(chunk, { allOrNothing: true })).acceptedCount,
        ).toBe(10);
      }

      const beforePruneDiag = pool.diagnostics();
      expect(beforePruneDiag.segmentCount).toBeGreaterThanOrEqual(8);

      // Stream every WAL record with readWalRange + decodeWalFrames CRC32C check.
      let cursor = 0n;
      const streamedSeqs: bigint[] = [];
      for (;;) {
        const range = pool.readWalRange(cursor, {
          maxBytes: 4096,
          maxRecords: 20,
        });
        const decoded = decodeWalFrames(range.frames);
        expect(decoded).toHaveLength(range.recordCount);
        for (const entry of decoded) {
          streamedSeqs.push(entry.acceptSeq);
        }
        cursor = range.nextAfterSeq;
        if (!range.hasMore) break;
      }
      expect(streamedSeqs).toHaveLength(156);
      expect(streamedSeqs[0]).toBe(1n);
      expect(streamedSeqs[155]).toBe(156n);

      // Advance watermark to 120 and unlink closed segments O(1).
      await pool.advanceWatermark(120n, new Uint8Array(28).fill(0x99));
      const filesBefore = readdirSync(walDir).filter((f) =>
        f.endsWith(".log"),
      ).length;
      const pruned = pool.pruneWalThrough(120n);
      const filesAfter = readdirSync(walDir).filter((f) =>
        f.endsWith(".log"),
      ).length;
      expect(pruned.unlinkedSegments).toBeGreaterThanOrEqual(4);
      expect(pruned.reclaimedBytes).toBeGreaterThan(0n);
      expect(filesAfter).toBe(filesBefore - pruned.unlinkedSegments);
      expect(filesAfter).toBe(pruned.remainingSegments);
    } finally {
      pool.close();
    }
  });

  it("supports drainOrdered, seedBaseUtxos, applyBaseDelta, and live UTxO overlay resolution", async () => {
    const walDir = makeTempDir("mg-mempool-drain-");
    const pool = CausalMempool.open({
      walDir,
      requireBaseUtxos: true,
      groupCommitWindowUs: 300,
    });
    try {
      const base0 = makeOutref(70_000, 0);
      const base1 = makeOutref(70_001, 0);
      expect(
        pool.seedBaseUtxos([
          { outref: base0, output: makeOutput(70_000) },
          { outref: base1, output: makeOutput(70_001) },
        ]),
      ).toBe(2);
      expect(pool.getLiveUtxo(base0)).toBeDefined();

      // Chain 1 -> 2 -> 3 from base0
      const res = await pool.admitBatch(
        [
          makeTx(1, 500n, [base0], 1),
          makeTx(2, 500n, [makeOutref(1, 0)], 1),
          makeTx(3, 500n, [makeOutref(2, 0)], 1),
        ],
        { allOrNothing: true },
      );
      expect(res.acceptedCount).toBe(3);
      expect(pool.getLiveUtxo(base0)).toBeUndefined();
      expect(pool.getLiveUtxo(makeOutref(3, 0))).toBeDefined();

      // Drain first 2 txs; tx 3 must stay intact with parentSeqs == [] anchored to base!
      const drained = pool.drainOrdered({ order: "accept_seq", maxTxs: 2 });
      expect(drained.map((t) => t.acceptSeq)).toEqual([1n, 2n]);
      const rest = pool.peekCausalBatch({ maxTxs: 10 });
      expect(rest.map((t) => t.acceptSeq)).toEqual([3n]);
      expect(rest[0]!.parentSeqs).toEqual([]);

      // Apply base delta spending base1 and producing base2; base1 becomes unavailable.
      const base2 = makeOutref(70_002, 0);
      pool.applyBaseDelta(
        [base1],
        [{ outref: base2, output: makeOutput(70_002) }],
      );
      expect(pool.getLiveUtxo(base1)).toBeUndefined();
      expect(pool.getLiveUtxo(base2)).toBeDefined();
    } finally {
      pool.close();
    }
  });
});
