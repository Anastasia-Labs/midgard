import { describe, expect, it } from "vitest";

import {
  advanceMmrPeaks,
  buildEventBlockProofs,
  buildMmrAppendWitness,
  buildMmrAppendWitnessFromPeaks,
  computeMmrRoot,
  EMPTY_MMR_PEAK_STATE,
  MMR_EMPTY_ROOT,
  mmrAppendBatchRoot,
  mmrAppendRoot,
  type MmrLeafInput,
  type MmrPeakState,
} from "../src/mmr.js";

const deterministicHash32 = (seed: number, salt: number): string => {
  const buf = Buffer.alloc(32);
  let state = (seed * 0x9e3779b1 + salt * 0x85ebca6b) >>> 0;
  for (let i = 0; i < 8; i += 1) {
    state ^= state << 13;
    state ^= state >>> 17;
    state ^= state << 5;
    buf.writeUInt32BE(state >>> 0, i * 4);
  }
  return buf.toString("hex");
};

const makeLeaf = (index: number): MmrLeafInput => ({
  withdrawalsRoot: deterministicHash32(index + 1, 1),
  forcedTransactionsRoot: deterministicHash32(index + 1, 2),
});

const popcount = (n: bigint): number => {
  let rem = n;
  let ones = 0;
  while (rem > 0n) {
    if ((rem & 1n) === 1n) ones += 1;
    rem >>= 1n;
  }
  return ones;
};

describe("incremental O(log N) MMR peak state", () => {
  it("opens only initial peaks touched by a whole batch across binary carries", () => {
    let state = EMPTY_MMR_PEAK_STATE;
    const leaves = Array.from({ length: 100 }, (_, i) => makeLeaf(i));
    for (let i = 0; i < 65; i++) {
      for (const count of [1, 2, 3, 7, 16, 31]) {
        const proof = buildMmrAppendWitnessFromPeaks(state, count);
        const appended = leaves.slice(i, i + count);
        expect(
          mmrAppendBatchRoot(
            BigInt(i),
            proof.currentRoot,
            appended,
            proof.witness,
          ),
        ).toBe(computeMmrRoot(leaves.slice(0, i + count)));
        if (i === 10 && count === 2)
          expect(proof.witness.carryPeaks).toEqual(state.peaks.slice(0, 1));
        if (proof.witness.carryPeaks.length > 0) {
          expect(() =>
            mmrAppendBatchRoot(BigInt(i), proof.currentRoot, appended, {
              tailBag: proof.currentRoot,
              carryPeaks: [],
            }),
          ).toThrow(/Missing carry peak/);
        }
      }
      state = advanceMmrPeaks(state, leaves[i]!).nextState;
    }
  });

  it("matches full-leaf folding and independent range-tree proofs bit-for-bit across counts 0..130 including power-of-2 edges and rollbacks", () => {
    const edgeCounts = new Set([
      0, 1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65, 127, 128, 129,
    ]);
    let state: MmrPeakState = EMPTY_MMR_PEAK_STATE;
    const leaves: MmrLeafInput[] = [];
    const snapshots = new Map<number, MmrPeakState>();
    snapshots.set(0, state);

    expect(buildMmrAppendWitnessFromPeaks(state)).toEqual({
      witness: { carryPeaks: [], tailBag: MMR_EMPTY_ROOT },
      currentRoot: MMR_EMPTY_ROOT,
    });

    for (let count = 0; count <= 130; count += 1) {
      const fromPeaks = buildMmrAppendWitnessFromPeaks(state);
      const fromLeaves = {
        witness: buildMmrAppendWitness(leaves),
        currentRoot: computeMmrRoot(leaves),
      };

      expect(fromPeaks).toEqual(fromLeaves);
      expect(state.peaks).toHaveLength(popcount(state.eventBlocksCount));

      const leaf = makeLeaf(count);
      const advanced = advanceMmrPeaks(state, leaf);
      expect(advanced.carryCount).toBe(fromPeaks.witness.carryPeaks.length);
      expect(advanced.newPeakHeight).toBe(advanced.carryCount);

      const verifiedNextRoot = mmrAppendRoot(
        BigInt(count),
        fromPeaks.currentRoot,
        leaf.withdrawalsRoot,
        leaf.forcedTransactionsRoot,
        fromPeaks.witness,
      );
      const nextFromPeaks = buildMmrAppendWitnessFromPeaks(advanced.nextState);
      expect(nextFromPeaks.currentRoot).toBe(verifiedNextRoot);

      leaves.push(leaf);
      state = advanced.nextState;
      snapshots.set(count + 1, state);

      if (edgeCounts.has(count + 1)) {
        // Cross-check against independent range-decomposition tree builder.
        const independent = buildEventBlockProofs(leaves, [0]);
        expect(nextFromPeaks.currentRoot).toBe(independent.mmrRoot);
        expect(computeMmrRoot(leaves)).toBe(independent.mmrRoot);
      }
    }

    // Simulated rollback rewinds to arbitrary historical snapshots and re-forks with new leaves.
    for (const rewindTo of [64, 63, 31, 16, 7, 1, 0]) {
      let rewound = snapshots.get(rewindTo)!;
      const forkedLeaves = leaves.slice(0, rewindTo);
      expect(buildMmrAppendWitnessFromPeaks(rewound)).toEqual({
        witness: buildMmrAppendWitness(forkedLeaves),
        currentRoot: computeMmrRoot(forkedLeaves),
      });
      for (let step = 0; step < 5; step += 1) {
        const altLeaf: MmrLeafInput = {
          withdrawalsRoot: deterministicHash32(rewindTo * 100 + step, 99),
          forcedTransactionsRoot: deterministicHash32(
            rewindTo * 100 + step,
            77,
          ),
        };
        const before = buildMmrAppendWitnessFromPeaks(rewound);
        expect(before.witness).toEqual(buildMmrAppendWitness(forkedLeaves));
        expect(before.currentRoot).toBe(computeMmrRoot(forkedLeaves));
        const advanced = advanceMmrPeaks(rewound, altLeaf);
        forkedLeaves.push(altLeaf);
        rewound = advanced.nextState;
        expect(buildMmrAppendWitnessFromPeaks(rewound).currentRoot).toBe(
          computeMmrRoot(forkedLeaves),
        );
      }
    }
  });

  it("rejects negative counts, mismatched peak lengths, and malformed peak hashes", () => {
    expect(() =>
      buildMmrAppendWitnessFromPeaks({
        eventBlocksCount: -1n,
        peaks: [],
      }),
    ).toThrow(/non-negative/u);
    expect(() =>
      buildMmrAppendWitnessFromPeaks({
        eventBlocksCount: 3n,
        peaks: ["aa".repeat(32)],
      }),
    ).toThrow(/peak count mismatch/u);
    expect(() =>
      buildMmrAppendWitnessFromPeaks({
        eventBlocksCount: 1n,
        peaks: ["not-hex"],
      }),
    ).toThrow(/32 lowercase hex bytes/u);
  });

  it("preserves exact O(log N) peak structure, carry bounds, and mmrAppendRoot parity at 1M+ and 2^50-1 leaves", () => {
    const nextLeaf = makeLeaf(1_048_575);

    // 1. Synthetic height-20 full-carry state: 2^20 - 1 = 1,048,575 leaves
    //    (20 peaks -> 20 carries <= 21 -> collapses to 1 peak at height 20).
    const full20Count = (1n << 20n) - 1n;
    const full20Peaks = Array.from({ length: 20 }, (_, idx) =>
      deterministicHash32(idx + 100, 1),
    );
    const full20State: MmrPeakState = {
      eventBlocksCount: full20Count,
      peaks: full20Peaks,
    };
    const full20Witness = buildMmrAppendWitnessFromPeaks(full20State);
    expect(full20Witness.witness.carryPeaks).toHaveLength(20);
    expect(full20Witness.witness.tailBag).toBe(MMR_EMPTY_ROOT);

    const full20Advanced = advanceMmrPeaks(full20State, nextLeaf);
    expect(full20Advanced.carryCount).toBe(20);
    expect(full20Advanced.carryCount).toBeLessThanOrEqual(21);
    expect(full20Advanced.newPeakHeight).toBe(20);
    expect(full20Advanced.nextState.eventBlocksCount).toBe(1n << 20n);
    expect(full20Advanced.nextState.peaks).toEqual([
      full20Advanced.newPeakHash,
    ]);
    expect(
      mmrAppendRoot(
        full20Count,
        full20Witness.currentRoot,
        nextLeaf.withdrawalsRoot,
        nextLeaf.forcedTransactionsRoot,
        full20Witness.witness,
      ),
    ).toBe(
      buildMmrAppendWitnessFromPeaks(full20Advanced.nextState).currentRoot,
    );

    // 2. Sparse 1,000,000-leaf state (0b11110100001001000000 -> 7 peaks, 0 carries).
    const sparseCount = 1_000_000n;
    const sparsePeaks = Array.from({ length: 7 }, (_, idx) =>
      deterministicHash32(idx + 500, 2),
    );
    const sparseState: MmrPeakState = {
      eventBlocksCount: sparseCount,
      peaks: sparsePeaks,
    };
    const sparseWitness = buildMmrAppendWitnessFromPeaks(sparseState);
    expect(sparseWitness.witness.carryPeaks).toHaveLength(0);
    expect(sparseWitness.witness.tailBag).toBe(sparseWitness.currentRoot);

    const sparseAdvanced = advanceMmrPeaks(sparseState, nextLeaf);
    expect(sparseAdvanced.carryCount).toBe(0);
    expect(sparseAdvanced.newPeakHeight).toBe(0);
    expect(sparseAdvanced.nextState.eventBlocksCount).toBe(1_000_001n);
    expect(sparseAdvanced.nextState.peaks).toHaveLength(8);
    expect(
      mmrAppendRoot(
        sparseCount,
        sparseWitness.currentRoot,
        nextLeaf.withdrawalsRoot,
        nextLeaf.forcedTransactionsRoot,
        sparseWitness.witness,
      ),
    ).toBe(
      buildMmrAppendWitnessFromPeaks(sparseAdvanced.nextState).currentRoot,
    );

    // 3. Worst-case 50 trailing ones: 2^50 - 1 leaves (50 peaks -> 50 carries -> 1 peak).
    const worstCaseCount = (1n << 50n) - 1n;
    const worstCasePeaks = Array.from({ length: 50 }, (_, idx) =>
      deterministicHash32(idx + 1000, 3),
    );
    const worstCaseState: MmrPeakState = {
      eventBlocksCount: worstCaseCount,
      peaks: worstCasePeaks,
    };
    const worstWitness = buildMmrAppendWitnessFromPeaks(worstCaseState);
    expect(worstWitness.witness.carryPeaks).toHaveLength(50);
    expect(worstWitness.witness.tailBag).toBe(MMR_EMPTY_ROOT);

    const worstAdvanced = advanceMmrPeaks(worstCaseState, nextLeaf);
    expect(worstAdvanced.carryCount).toBe(50);
    expect(worstAdvanced.newPeakHeight).toBe(50);
    expect(worstAdvanced.nextState.eventBlocksCount).toBe(1n << 50n);
    expect(worstAdvanced.nextState.peaks).toHaveLength(1);
    expect(
      mmrAppendRoot(
        worstCaseCount,
        worstWitness.currentRoot,
        nextLeaf.withdrawalsRoot,
        nextLeaf.forcedTransactionsRoot,
        worstWitness.witness,
      ),
    ).toBe(buildMmrAppendWitnessFromPeaks(worstAdvanced.nextState).currentRoot);
  });
});
