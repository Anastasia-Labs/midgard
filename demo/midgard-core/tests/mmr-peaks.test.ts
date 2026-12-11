import { performance } from "node:perf_hooks";

import { describe, expect, it } from "vitest";

import {
  advanceMmrPeaks,
  appendMmrLeafToPeaks,
  buildMmrAppendWitnessFromPeaks,
  buildMmrAppendWitnessWithRoot,
  computeMmrPeaks,
  computeMmrRoot,
  EMPTY_MMR_PEAK_STATE,
  MMR_EMPTY_ROOT,
  mmrAppendRoot,
  type MmrLeafInput,
  mmrPeakHeights,
  type MmrPeakState,
  mmrRootFromPeaks,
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

describe("incremental O(log N) MMR peak state", () => {
  it("matches full-leaf buildMmrAppendWitnessWithRoot and computeMmrRoot bit-for-bit across counts 0..130 including all power-of-2 edges", () => {
    const edgeCounts = new Set([
      0, 1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65, 127, 128, 129,
    ]);
    let state: MmrPeakState = EMPTY_MMR_PEAK_STATE;
    const leaves: MmrLeafInput[] = [];
    const snapshots = new Map<number, MmrPeakState>();
    snapshots.set(0, state);

    expect(mmrRootFromPeaks(state)).toBe(MMR_EMPTY_ROOT);
    expect(mmrPeakHeights(0n)).toEqual([]);

    for (let count = 0; count <= 130; count += 1) {
      const fromPeaks = buildMmrAppendWitnessFromPeaks(state);
      const fromLeaves = buildMmrAppendWitnessWithRoot(leaves);

      expect(fromPeaks).toEqual(fromLeaves);
      expect(mmrRootFromPeaks(state)).toBe(fromLeaves.currentRoot);
      expect(computeMmrPeaks(leaves)).toEqual(state);
      expect(mmrPeakHeights(state.eventBlocksCount).length).toBe(
        state.peaks.length,
      );

      const leaf = makeLeaf(count);
      const appended = appendMmrLeafToPeaks(state, leaf);
      expect(appended.witness).toEqual(fromLeaves.witness);
      expect(appended.currentRoot).toBe(fromLeaves.currentRoot);

      const advanced = advanceMmrPeaks(state, leaf);
      expect(advanced.nextState).toEqual(appended.nextState);
      expect(advanced.carryCount).toBe(appended.carryCount);
      expect(advanced.newPeakHeight).toBe(appended.newPeakHeight);
      expect(advanced.newPeakHash).toBe(appended.newPeakHash);

      const verifiedRoot = mmrAppendRoot(
        BigInt(count),
        fromLeaves.currentRoot,
        leaf.withdrawalsRoot,
        leaf.forcedTransactionsRoot,
        appended.witness,
      );
      expect(appended.nextRoot).toBe(verifiedRoot);

      leaves.push(leaf);
      state = appended.nextState;
      snapshots.set(count + 1, state);

      if (edgeCounts.has(count + 1)) {
        expect(mmrRootFromPeaks(state)).toBe(computeMmrRoot(leaves));
      }
    }

    // Simulated rollback rewinds to arbitrary historical snapshots and re-forking with new leaves.
    for (const rewindTo of [64, 63, 31, 16, 7, 1, 0]) {
      let rewound = snapshots.get(rewindTo)!;
      const forkedLeaves = leaves.slice(0, rewindTo);
      expect(buildMmrAppendWitnessFromPeaks(rewound)).toEqual(
        buildMmrAppendWitnessWithRoot(forkedLeaves),
      );
      for (let step = 0; step < 5; step += 1) {
        const altLeaf: MmrLeafInput = {
          withdrawalsRoot: deterministicHash32(rewindTo * 100 + step, 99),
          forcedTransactionsRoot: deterministicHash32(
            rewindTo * 100 + step,
            77,
          ),
        };
        const res = appendMmrLeafToPeaks(rewound, altLeaf);
        const fullBefore = buildMmrAppendWitnessWithRoot(forkedLeaves);
        expect(res.witness).toEqual(fullBefore.witness);
        expect(res.currentRoot).toBe(fullBefore.currentRoot);
        forkedLeaves.push(altLeaf);
        rewound = res.nextState;
        expect(res.nextRoot).toBe(computeMmrRoot(forkedLeaves));
      }
    }
  });

  it("rejects negative counts, mismatched peak lengths, and malformed peak hashes", () => {
    expect(() => mmrPeakHeights(-1n)).toThrow(/non-negative/u);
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

  it("builds append witnesses in < 1 ms and constant peak memory at 1,000,000 leaves and 50-peak worst case", () => {
    // Build a genuine 1,000,000-leaf MMR incrementally via advanceMmrPeaks.
    // Every peak hash is derived by real Blake2b-256 folding of 1,000,000 leaves.
    const TARGET_LEAVES = 1_000_000;
    const baseLeaf: MmrLeafInput = makeLeaf(42);
    const altLeaf: MmrLeafInput = makeLeaf(43);

    let state: MmrPeakState = EMPTY_MMR_PEAK_STATE;
    for (let i = 0; i < TARGET_LEAVES; i += 1) {
      state = advanceMmrPeaks(
        state,
        (i & 1) === 0 ? baseLeaf : altLeaf,
      ).nextState;
    }

    expect(state.eventBlocksCount).toBe(1_000_000n);
    // 1_000_000 = 0b11110100001001000000 -> popcount = 7 peaks.
    expect(mmrPeakHeights(state.eventBlocksCount)).toEqual([
      6, 9, 14, 16, 17, 18, 19,
    ]);
    expect(state.peaks).toHaveLength(7);

    // Warm up JIT, then measure buildMmrAppendWitnessFromPeaks + appendMmrLeafToPeaks at 1,000,000 leaves.
    const nextLeaf = makeLeaf(TARGET_LEAVES);
    for (let w = 0; w < 20; w += 1) {
      buildMmrAppendWitnessFromPeaks(state);
    }

    const startWitness = performance.now();
    const { witness, currentRoot } = buildMmrAppendWitnessFromPeaks(state);
    const witnessMs = performance.now() - startWitness;

    const startAppend = performance.now();
    const appended = appendMmrLeafToPeaks(state, nextLeaf);
    const appendMs = performance.now() - startAppend;

    expect(witnessMs).toBeLessThan(1);
    expect(appendMs).toBeLessThan(1);
    expect(
      mmrAppendRoot(
        state.eventBlocksCount,
        currentRoot,
        nextLeaf.withdrawalsRoot,
        nextLeaf.forcedTransactionsRoot,
        witness,
      ),
    ).toBe(appended.nextRoot);

    // Also benchmark worst-case 50 trailing ones (count = 2^50 - 1, 50 peaks / 50 carries).
    const worstCaseCount = (1n << 50n) - 1n;
    const worstCasePeaks = Array.from({ length: 50 }, (_, idx) =>
      deterministicHash32(idx + 1000, 3),
    );
    const worstCaseState: MmrPeakState = {
      eventBlocksCount: worstCaseCount,
      peaks: worstCasePeaks,
    };

    const startWorst = performance.now();
    const worstWitness = buildMmrAppendWitnessFromPeaks(worstCaseState);
    const worstMs = performance.now() - startWorst;

    expect(worstMs).toBeLessThan(1);
    expect(worstWitness.witness.carryPeaks).toHaveLength(50);
    expect(worstWitness.witness.tailBag).toBe(MMR_EMPTY_ROOT);

    const worstAppended = appendMmrLeafToPeaks(worstCaseState, nextLeaf);
    expect(worstAppended.nextState.eventBlocksCount).toBe(1n << 50n);
    expect(worstAppended.nextState.peaks).toHaveLength(1);
    expect(
      mmrAppendRoot(
        worstCaseCount,
        worstWitness.currentRoot,
        nextLeaf.withdrawalsRoot,
        nextLeaf.forcedTransactionsRoot,
        worstWitness.witness,
      ),
    ).toBe(worstAppended.nextRoot);

    console.info(
      `[mmr-peaks benchmark] 1,000,000 leaves: witness=${witnessMs.toFixed(4)}ms, append=${appendMs.toFixed(4)}ms, peaks=${state.peaks.length}; 50-carry worst-case: witness=${worstMs.toFixed(4)}ms`,
    );
  });
});
