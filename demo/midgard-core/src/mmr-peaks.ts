import {
  bagPeaksBytes,
  bagStepBytes,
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

export type MmrPeakAppendResult = MmrPeakAdvance &
  Readonly<{
    readonly witness: MmrAppendWitness;
    readonly currentRoot: string;
    readonly nextRoot: string;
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

/**
 * Returns the ascending peak heights (set bit positions) of `eventBlocksCount`,
 * matching the LSB-first ordering of `MmrPeakState.peaks`.
 */
export const mmrPeakHeights = (eventBlocksCount: bigint): number[] => {
  assertNonNegativeCount(eventBlocksCount, "eventBlocksCount");
  const heights: number[] = [];
  let n = eventBlocksCount;
  let bit = 0;
  while (n > 0n) {
    if ((n & 1n) === 1n) heights.push(bit);
    n >>= 1n;
    bit += 1;
  }
  return heights;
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
 * Computes the fixed 32-byte bagged `mmr_root` directly from `MmrPeakState`
 * in $O(\log N)$ time and space.
 */
export const mmrRootFromPeaks = (state: MmrPeakState): string =>
  bagPeaksBytes(validatePeaksBytes(state)).toString("hex");

/**
 * Builds the `MmrAppendWitness` and current bagged `mmr_root` directly from
 * `MmrPeakState` in $O(\log N)$ time and space (at most `popcount(N)` hashes).
 */
export const buildMmrAppendWitnessFromPeaks = (
  state: MmrPeakState,
): { readonly witness: MmrAppendWitness; readonly currentRoot: string } => {
  const peakBytes = validatePeaksBytes(state);
  const carries = trailingOnesBigInt(state.eventBlocksCount);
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

/**
 * Derives the `MmrAppendWitness`, `currentRoot`, updated `nextState`, and
 * `nextRoot` for appending `leaf` onto `state` in $O(\log N)$ time and space.
 */
export const appendMmrLeafToPeaks = (
  state: MmrPeakState,
  leaf: MmrLeafInput,
): MmrPeakAppendResult => {
  const peakBytes = validatePeaksBytes(state);
  const carries = trailingOnesBigInt(state.eventBlocksCount);
  const carryPeakBytes = peakBytes.slice(0, carries);
  const unchangedPeakBytes = peakBytes.slice(carries);
  const tailBagBytes = bagPeaksBytes(unchangedPeakBytes);
  const currentRootBytes = bagPeaksBytes(carryPeakBytes, tailBagBytes);

  let node = leafInputToBytes(leaf);
  for (let i = 0; i < carries; i += 1) {
    node = nodeHashBytes(carryPeakBytes[i]!, node);
  }
  const newPeakHash = node.toString("hex");
  const nextRootBytes = bagStepBytes(node, tailBagBytes);

  return {
    witness: {
      carryPeaks: state.peaks.slice(0, carries),
      tailBag: tailBagBytes.toString("hex"),
    },
    currentRoot: currentRootBytes.toString("hex"),
    nextState: {
      eventBlocksCount: state.eventBlocksCount + 1n,
      peaks: [newPeakHash, ...state.peaks.slice(carries)],
    },
    nextRoot: nextRootBytes.toString("hex"),
    carryCount: carries,
    newPeakHeight: carries,
    newPeakHash,
  };
};

/**
 * Folds a sequence of leaves into its compact `MmrPeakState` in $O(N)$ time
 * and $O(\log N)$ working memory.
 */
export const computeMmrPeaks = (
  leaves: readonly MmrLeafInput[],
): MmrPeakState => {
  let state = EMPTY_MMR_PEAK_STATE;
  for (const leaf of leaves) {
    state = advanceMmrPeaks(state, leaf).nextState;
  }
  return state;
};
