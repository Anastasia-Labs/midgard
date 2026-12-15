import {
  bagPeaksBytes,
  leafInputToBytes,
  type MmrAppendWitness,
  type MmrLeafInput,
  nodeHashBytes,
  requireHash32Bytes,
} from "./mmr-primitives.js";

/**
 * Compact $O(\log N)$ representation of the confirmed MMR frontier:
 * the total leaf count plus the $\le 64$ peak hashes in LSB-first order
 * (lowest / newest peak at index 0, matching ascending set-bit positions of
 * `eventBlocksCount`).
 */
export type MmrPeakState = Readonly<{
  readonly eventBlocksCount: bigint;
  readonly peaks: readonly string[];
}>;

/** Empty MMR peak state (`eventBlocksCount = 0n`, `peaks = []`). */
export const EMPTY_MMR_PEAK_STATE: MmrPeakState = Object.freeze({
  eventBlocksCount: 0n,
  peaks: Object.freeze([]),
});

export type MmrPeakAdvance = Readonly<{
  readonly nextState: MmrPeakState;
  /** Number of low peaks folded into the new peak (`trailing_ones(oldCount)`). */
  readonly carryCount: number;
  /** Height (bit position) of the newly created peak (`=== carryCount`). */
  readonly newPeakHeight: number;
  /** 32-byte lowercase hex hash of the newly created peak. */
  readonly newPeakHash: string;
}>;

const assertNonNegativeCount = (count: bigint, fieldName: string): void => {
  if (count < 0n) {
    throw new Error(`${fieldName} must be non-negative (got ${count})`);
  }
};

const popcountBigInt = (count: bigint): number => {
  let n = count;
  let ones = 0;
  while (n > 0n) {
    if ((n & 1n) === 1n) ones += 1;
    n >>= 1n;
  }
  return ones;
};

const trailingOnesBigInt = (count: bigint): number => {
  let n = count;
  let ones = 0;
  while ((n & 1n) === 1n) {
    ones += 1;
    n >>= 1n;
  }
  return ones;
};

const validatePeaksBytes = (state: MmrPeakState): Buffer[] => {
  assertNonNegativeCount(state.eventBlocksCount, "eventBlocksCount");
  const expectedPeaks = popcountBigInt(state.eventBlocksCount);
  if (state.peaks.length !== expectedPeaks) {
    throw new Error(
      `MMR peak count mismatch for eventBlocksCount=${state.eventBlocksCount.toString()}: expected ${expectedPeaks}, got ${state.peaks.length}`,
    );
  }
  return state.peaks.map((peak, idx) =>
    requireHash32Bytes(peak, `peaks[${idx}]`),
  );
};

/**
 * Builds the `MmrAppendWitness` and current bagged `mmr_root` directly from
 * `MmrPeakState` in $O(\log N)$ time and space (at most `popcount(N)` hashes).
 */
export const buildMmrAppendWitnessFromPeaks = (
  state: MmrPeakState,
  appendCount = 1,
): { readonly witness: MmrAppendWitness; readonly currentRoot: string } => {
  const peakBytes = validatePeaksBytes(state);
  // Peaks above the highest changed bit are untouched by the whole batch.
  const changed =
    state.eventBlocksCount ^ (state.eventBlocksCount + BigInt(appendCount));
  const mask = (1n << BigInt(changed.toString(2).length)) - 1n;
  const carries = popcountBigInt(state.eventBlocksCount & mask);
  const carryPeakBytes = peakBytes.slice(0, carries);
  const tailBagBytes = bagPeaksBytes(peakBytes.slice(carries));
  const currentRootBytes = bagPeaksBytes(carryPeakBytes, tailBagBytes);
  return {
    witness: {
      carryPeaks: state.peaks.slice(0, carries),
      tailBag: tailBagBytes.toString("hex"),
    },
    currentRoot: currentRootBytes.toString("hex"),
  };
};

/**
 * Advances `MmrPeakState` by appending one leaf without computing bagged roots
 * (amortized $O(1)$ hashes per append, worst-case $O(\log N)$).
 */
export const advanceMmrPeaks = (
  state: MmrPeakState,
  leaf: MmrLeafInput,
): MmrPeakAdvance => {
  const peakBytes = validatePeaksBytes(state);
  const carries = trailingOnesBigInt(state.eventBlocksCount);
  let node = leafInputToBytes(leaf);
  for (let i = 0; i < carries; i += 1) {
    node = nodeHashBytes(peakBytes[i]!, node);
  }
  const newPeakHash = node.toString("hex");
  return {
    nextState: {
      eventBlocksCount: state.eventBlocksCount + 1n,
      peaks: [newPeakHash, ...state.peaks.slice(carries)],
    },
    carryCount: carries,
    newPeakHeight: carries,
    newPeakHash,
  };
};
