import {
  advanceMmrPeaks,
  buildMmrAppendWitnessFromPeaks,
  EMPTY_MMR_PEAK_STATE,
  type MmrPeakAdvance,
  type MmrPeakState,
} from "./mmr-peaks.js";
import {
  bagPeaksBytes,
  bagStepBytes,
  EMPTY_MERKLE_TREE_ROOT,
  HEX_32_BYTES_REGEX,
  leafHashBytes,
  leafInputToBytes,
  MMR_EMPTY_ROOT,
  MMR_EMPTY_ROOT_BYTES,
  type MmrAppendWitness,
  type MmrLeafInput,
  nodeHashBytes,
  requireHash32Bytes,
} from "./mmr-primitives.js";

export {
  advanceMmrPeaks,
  buildMmrAppendWitnessFromPeaks,
  EMPTY_MERKLE_TREE_ROOT,
  EMPTY_MMR_PEAK_STATE,
  MMR_EMPTY_ROOT,
  type MmrAppendWitness,
  type MmrLeafInput,
  type MmrPeakAdvance,
  type MmrPeakState,
};

type PeakRange = {
  readonly height: number;
  readonly startIndex: number;
  readonly size: number;
};

/**
 * Decomposes `leafCount` into its MMR peak ranges in **LSB-first** order
 * (newest / smallest peak at index 0, oldest / tallest peak last).
 */
const decomposePeakRangesLsbFirst = (leafCount: number): PeakRange[] => {
  const rangesMsbFirst: PeakRange[] = [];
  let start = 0;
  let rem = leafCount;
  while (rem > 0) {
    const height = Math.floor(Math.log2(rem));
    const size = 2 ** height;
    rangesMsbFirst.push({ height, startIndex: start, size });
    start += size;
    rem -= size;
  }
  rangesMsbFirst.reverse();
  return rangesMsbFirst;
};

const computePeakRootBytes = (
  leaves: readonly MmrLeafInput[],
  range: PeakRange,
): Buffer => {
  let level: Buffer[] = new Array<Buffer>(range.size);
  for (let i = 0; i < range.size; i += 1) {
    level[i] = leafInputToBytes(leaves[range.startIndex + i]!);
  }
  while (level.length > 1) {
    const next: Buffer[] = new Array<Buffer>(level.length / 2);
    for (let j = 0; j < next.length; j += 1) {
      next[j] = nodeHashBytes(level[2 * j]!, level[2 * j + 1]!);
    }
    level = next;
  }
  return level[0]!;
};

const computePeakRootAndSiblings = (
  leaves: readonly MmrLeafInput[],
  range: PeakRange,
  localIndices: readonly number[],
): {
  readonly root: Buffer;
  readonly siblingsByLocalIndex: Map<number, readonly string[]>;
} => {
  const siblingsByLocalIndex = new Map<number, string[]>();
  const cursors = new Map<number, number>();
  for (const localIdx of localIndices) {
    siblingsByLocalIndex.set(localIdx, []);
    cursors.set(localIdx, localIdx);
  }

  let level: Buffer[] = new Array<Buffer>(range.size);
  for (let i = 0; i < range.size; i += 1) {
    level[i] = leafInputToBytes(leaves[range.startIndex + i]!);
  }
  for (let h = 0; h < range.height; h += 1) {
    for (const [localIdx, cursor] of cursors) {
      siblingsByLocalIndex
        .get(localIdx)!
        .push(level[cursor ^ 1]!.toString("hex"));
      cursors.set(localIdx, Math.floor(cursor / 2));
    }
    const next: Buffer[] = new Array<Buffer>(level.length / 2);
    for (let j = 0; j < next.length; j += 1) {
      next[j] = nodeHashBytes(level[2 * j]!, level[2 * j + 1]!);
    }
    level = next;
  }

  return { root: level[0]!, siblingsByLocalIndex };
};

export type EventBlockProof = {
  readonly withdrawalsRoot: string;
  readonly forcedTransactionsRoot: string;
  /** Bit `i` (LSB-first): `0` when node at level `i` is left child, `1` when right child. */
  readonly pathBits: bigint;
  /** Bottom-up sibling hashes within the peak's perfect binary tree. */
  readonly siblings: readonly string[];
  /** Newer peaks ahead of this block's peak in LSB-first order. */
  readonly prefixPeaks: readonly string[];
  /** Bagged hash of all older peaks (`MMR_EMPTY_ROOT` for the oldest peak). */
  readonly tailBag: string;
};

/**
 * Only blocks carrying withdrawals or forced transaction orders need an MMR entry.
 * Pure-L2 blocks and deposit-only blocks never touch `ConfirmedState.mmr_root`.
 */
export const headerNeedsMmrEntry = (
  withdrawalsRoot: string,
  forcedTransactionsRoot: string,
): boolean =>
  withdrawalsRoot !== EMPTY_MERKLE_TREE_ROOT ||
  forcedTransactionsRoot !== EMPTY_MERKLE_TREE_ROOT;

const foldLeafPeaks = (leaves: readonly MmrLeafInput[]): MmrPeakState => {
  let state = EMPTY_MMR_PEAK_STATE;
  for (const leaf of leaves) {
    state = advanceMmrPeaks(state, leaf).nextState;
  }
  return state;
};

/** Computes the fixed 32-byte bagged `mmr_root` over `leaves` in $O(\log N)$ memory. */
export const computeMmrRoot = (leaves: readonly MmrLeafInput[]): string =>
  buildMmrAppendWitnessFromPeaks(foldLeafPeaks(leaves)).currentRoot;

/**
 * Builds the exact `MmrAppendWitness` required by `state_queue`
 * `MergeToConfirmedStateV1` to append the next event-bearing block onto
 * `existingLeaves` in $O(\log N)$ memory.
 */
export const buildMmrAppendWitness = (
  existingLeaves: readonly MmrLeafInput[],
): MmrAppendWitness =>
  buildMmrAppendWitnessFromPeaks(foldLeafPeaks(existingLeaves)).witness;

/** Verify one witness for the initial low peaks, then bag only the final frontier. */
export const mmrAppendBatchRoot = (
  count: bigint,
  root: string,
  leaves: readonly MmrLeafInput[],
  witness: MmrAppendWitness,
): string => {
  if (count < 0n) throw new Error("oldCount must be non-negative");
  const peaks = witness.carryPeaks.map((peak) =>
    requireHash32Bytes(peak, "carryPeak"),
  );
  const tail = requireHash32Bytes(witness.tailBag, "tailBag");
  if (bagPeaksBytes(peaks, tail).toString("hex") !== root) {
    throw new Error("MMR append witness does not match oldMmrRoot");
  }
  for (const leaf of leaves) {
    let node = leafInputToBytes(leaf);
    for (let n = count; (n & 1n) !== 0n; n >>= 1n) {
      const left = peaks.shift();
      if (left === undefined) throw new Error("Missing carry peak");
      node = nodeHashBytes(left, node);
    }
    peaks.unshift(node);
    count++;
  }
  return bagPeaksBytes(peaks, tail).toString("hex");
};

export const mmrAppendRoot = (
  oldCount: bigint,
  oldMmrRoot: string,
  withdrawalsRoot: string,
  forcedTransactionsRoot: string,
  witness: MmrAppendWitness,
): string =>
  mmrAppendBatchRoot(
    oldCount,
    oldMmrRoot,
    [{ withdrawalsRoot, forcedTransactionsRoot }],
    witness,
  );

/**
 * Builds `EventBlockProof`s for one or more `leafIndices` plus the bagged
 * `mmrRoot` in a single pass over `leaves` (every peak is hashed at most once).
 */
export const buildEventBlockProofs = (
  leaves: readonly MmrLeafInput[],
  leafIndices: readonly number[],
): {
  readonly mmrRoot: string;
  readonly proofs: Map<number, EventBlockProof>;
} => {
  const ranges = decomposePeakRangesLsbFirst(leaves.length);
  const localIndicesByPeak = new Map<number, number[]>();
  const uniqueLeafIndices = [...new Set(leafIndices)];
  for (const leafIndex of uniqueLeafIndices) {
    if (
      !Number.isInteger(leafIndex) ||
      leafIndex < 0 ||
      leafIndex >= leaves.length
    ) {
      throw new RangeError(
        `leafIndex ${leafIndex} out of bounds for ${leaves.length} MMR leaves`,
      );
    }
    let peakIdx = -1;
    for (let i = 0; i < ranges.length; i += 1) {
      const range = ranges[i]!;
      if (
        leafIndex >= range.startIndex &&
        leafIndex < range.startIndex + range.size
      ) {
        peakIdx = i;
        break;
      }
    }
    const list = localIndicesByPeak.get(peakIdx);
    const localIdx = leafIndex - ranges[peakIdx]!.startIndex;
    if (list === undefined) {
      localIndicesByPeak.set(peakIdx, [localIdx]);
    } else {
      list.push(localIdx);
    }
  }

  const peakRoots = new Array<Buffer>(ranges.length);
  const siblingsByPeak = new Map<number, Map<number, readonly string[]>>();
  for (let i = 0; i < ranges.length; i += 1) {
    const range = ranges[i]!;
    const wanted = localIndicesByPeak.get(i);
    if (wanted === undefined) {
      peakRoots[i] = computePeakRootBytes(leaves, range);
    } else {
      const { root, siblingsByLocalIndex } = computePeakRootAndSiblings(
        leaves,
        range,
        wanted,
      );
      peakRoots[i] = root;
      siblingsByPeak.set(i, siblingsByLocalIndex);
    }
  }

  // Precompute suffix tail bags in O(log N) so every peak gets its exact tailBag in O(1).
  const suffixBags = new Array<Buffer>(ranges.length + 1);
  suffixBags[ranges.length] = MMR_EMPTY_ROOT_BYTES;
  for (let i = ranges.length - 1; i >= 0; i -= 1) {
    suffixBags[i] = bagStepBytes(peakRoots[i]!, suffixBags[i + 1]!);
  }
  const peakRootHex = peakRoots.map((root) => root.toString("hex"));

  const proofs = new Map<number, EventBlockProof>();
  for (const [peakIdx, wanted] of localIndicesByPeak) {
    const range = ranges[peakIdx]!;
    const siblingsMap = siblingsByPeak.get(peakIdx)!;
    const prefixPeaks = peakRootHex.slice(0, peakIdx);
    const tailBag = suffixBags[peakIdx + 1]!.toString("hex");
    for (const localIdx of wanted) {
      const leafIndex = range.startIndex + localIdx;
      const targetLeaf = leaves[leafIndex]!;
      proofs.set(leafIndex, {
        withdrawalsRoot: targetLeaf.withdrawalsRoot,
        forcedTransactionsRoot: targetLeaf.forcedTransactionsRoot,
        pathBits: BigInt(localIdx),
        siblings: siblingsMap.get(localIdx)!,
        prefixPeaks,
        tailBag,
      });
    }
  }

  return {
    mmrRoot: suffixBags[0]!.toString("hex"),
    proofs,
  };
};

/**
 * Builds an `EventBlockProof` proving that `leaves[leafIndex]` is committed
 * inside `computeMmrRoot(leaves)` in a single pass.
 */
export const buildEventBlockProof = (
  leaves: readonly MmrLeafInput[],
  leafIndex: number,
): EventBlockProof =>
  buildEventBlockProofs(leaves, [leafIndex]).proofs.get(leafIndex)!;

/**
 * Exact TypeScript mirror of `midgard/common/mmr.mmr_verify_leaf`.
 */
export const mmrVerifyEventBlockProof = (
  expectedMmrRoot: string,
  proof: EventBlockProof,
): boolean => {
  if (
    !HEX_32_BYTES_REGEX.test(expectedMmrRoot) ||
    !HEX_32_BYTES_REGEX.test(proof.withdrawalsRoot) ||
    !HEX_32_BYTES_REGEX.test(proof.forcedTransactionsRoot) ||
    !HEX_32_BYTES_REGEX.test(proof.tailBag) ||
    proof.pathBits < 0n
  ) {
    return false;
  }
  let node = leafHashBytes(
    Buffer.from(proof.withdrawalsRoot, "hex"),
    Buffer.from(proof.forcedTransactionsRoot, "hex"),
  );
  let bits = proof.pathBits;
  for (const sibling of proof.siblings) {
    if (!HEX_32_BYTES_REGEX.test(sibling)) return false;
    const siblingBytes = Buffer.from(sibling, "hex");
    node =
      bits % 2n === 0n
        ? nodeHashBytes(node, siblingBytes)
        : nodeHashBytes(siblingBytes, node);
    bits /= 2n;
  }
  if (bits !== 0n) return false;
  let bag = bagStepBytes(node, Buffer.from(proof.tailBag, "hex"));
  for (let i = proof.prefixPeaks.length - 1; i >= 0; i -= 1) {
    const peak = proof.prefixPeaks[i]!;
    if (!HEX_32_BYTES_REGEX.test(peak)) return false;
    bag = bagStepBytes(Buffer.from(peak, "hex"), bag);
  }
  return bag.equals(Buffer.from(expectedMmrRoot, "hex"));
};

export {
  type EventBlockProofJson,
  eventBlockProofToJson,
  parseEventBlockProofJson,
} from "./mmr-json.js";
