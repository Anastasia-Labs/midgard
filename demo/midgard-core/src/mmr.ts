import { midgardBlake2b256 } from "./codec/blake2b.js";

/**
 * Empty Merkle Patricia Forestry root (`blake2b_256(#"")`), matching Aiken
 * `env.empty_merkle_tree_root`.
 */
export const EMPTY_MERKLE_TREE_ROOT =
  "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8";

/**
 * Empty bagged MMR root (32 zero bytes), matching `midgard/common/mmr.mmr_empty_root`.
 */
export const MMR_EMPTY_ROOT = "00".repeat(32);

const MMR_EMPTY_ROOT_BYTES = Buffer.alloc(32, 0);
const LEAF_DOMAIN_TAG = Buffer.from([0x00]);
const NODE_DOMAIN_TAG = Buffer.from([0x01]);
const BAG_DOMAIN_TAG = Buffer.from([0x02]);
const HEX_32_BYTES_REGEX = /^[0-9a-f]{64}$/u;

const requireHash32Bytes = (value: string, fieldName: string): Buffer => {
  if (!HEX_32_BYTES_REGEX.test(value)) {
    throw new Error(
      `${fieldName} must be 32 lowercase hex bytes (got length ${value.length})`,
    );
  }
  return Buffer.from(value, "hex");
};

const leafHashBytes = (
  withdrawalsRoot: Buffer,
  forcedTransactionsRoot: Buffer,
): Buffer =>
  midgardBlake2b256([LEAF_DOMAIN_TAG, withdrawalsRoot, forcedTransactionsRoot]);

const nodeHashBytes = (left: Buffer, right: Buffer): Buffer =>
  midgardBlake2b256([NODE_DOMAIN_TAG, left, right]);

const bagStepBytes = (peak: Buffer, tailBag: Buffer): Buffer =>
  midgardBlake2b256([BAG_DOMAIN_TAG, peak, tailBag]);

const bagPeaksBytes = (
  peaksLsbFirst: readonly Buffer[],
  initialAcc: Buffer = MMR_EMPTY_ROOT_BYTES,
): Buffer => {
  let acc = initialAcc;
  for (let i = peaksLsbFirst.length - 1; i >= 0; i -= 1) {
    acc = bagStepBytes(peaksLsbFirst[i]!, acc);
  }
  return acc;
};

const leafInputToBytes = (leaf: MmrLeafInput): Buffer =>
  leafHashBytes(
    requireHash32Bytes(leaf.withdrawalsRoot, "withdrawalsRoot"),
    requireHash32Bytes(leaf.forcedTransactionsRoot, "forcedTransactionsRoot"),
  );

const trailingOnes = (count: number): number => {
  let n = count;
  let ones = 0;
  while ((n & 1) === 1) {
    ones += 1;
    n = Math.floor(n / 2);
  }
  return ones;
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

const computePeaksBytes = (leaves: readonly MmrLeafInput[]): Buffer[] => {
  const ranges = decomposePeakRangesLsbFirst(leaves.length);
  return ranges.map((range) => computePeakRootBytes(leaves, range));
};

export type MmrLeafInput = {
  readonly withdrawalsRoot: string;
  readonly forcedTransactionsRoot: string;
};

export type MmrAppendWitness = {
  /** LSB-first peaks corresponding to the `trailing_ones(old_count)` lowest 1-bits. */
  readonly carryPeaks: readonly string[];
  /** Bagged hash of all higher unchanged peaks (`oldMmrRoot` when `oldCount` is even). */
  readonly tailBag: string;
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

/** Computes the fixed 32-byte bagged `mmr_root` over `leaves`. */
export const computeMmrRoot = (leaves: readonly MmrLeafInput[]): string =>
  bagPeaksBytes(computePeaksBytes(leaves)).toString("hex");

/**
 * Builds the `MmrAppendWitness` and current bagged `mmr_root` in a single pass
 * over `existingLeaves`.
 */
export const buildMmrAppendWitnessWithRoot = (
  existingLeaves: readonly MmrLeafInput[],
): { readonly witness: MmrAppendWitness; readonly currentRoot: string } => {
  const peaks = computePeaksBytes(existingLeaves);
  const carries = trailingOnes(existingLeaves.length);
  const carryPeakBytes = peaks.slice(0, carries);
  const tailBagBytes = bagPeaksBytes(peaks.slice(carries));
  const currentRootBytes = bagPeaksBytes(carryPeakBytes, tailBagBytes);
  return {
    witness: {
      carryPeaks: carryPeakBytes.map((peak) => peak.toString("hex")),
      tailBag: tailBagBytes.toString("hex"),
    },
    currentRoot: currentRootBytes.toString("hex"),
  };
};

/**
 * Builds the exact `MmrAppendWitness` required by `state_queue`
 * `MergeToConfirmedStateV1` to append the next event-bearing block onto
 * `existingLeaves`.
 */
export const buildMmrAppendWitness = (
  existingLeaves: readonly MmrLeafInput[],
): MmrAppendWitness => buildMmrAppendWitnessWithRoot(existingLeaves).witness;

const mmrCarryBytes = (
  carryPeaks: readonly Buffer[],
  offset: number,
  count: bigint,
  node: Buffer,
  tailBag: Buffer,
): readonly [Buffer, Buffer] => {
  if (count % 2n === 0n) {
    if (offset !== carryPeaks.length) {
      throw new Error(
        `Unexpected extra carryPeaks: consumed ${offset}, got ${carryPeaks.length}`,
      );
    }
    return [tailBag, node];
  }
  if (offset >= carryPeaks.length) {
    throw new Error(
      `Missing carryPeak at bit offset ${offset} (carryPeaks.length=${carryPeaks.length})`,
    );
  }
  const left = carryPeaks[offset]!;
  const parent = nodeHashBytes(left, node);
  const [restOldBag, finalPeak] = mmrCarryBytes(
    carryPeaks,
    offset + 1,
    count / 2n,
    parent,
    tailBag,
  );
  return [bagStepBytes(left, restOldBag), finalPeak];
};

/**
 * Exact TypeScript mirror of `midgard/common/mmr.mmr_append`.
 * Verifies `(carryPeaks, tailBag)` against `oldMmrRoot` and returns the new root.
 */
export const mmrAppendRoot = (
  oldCount: bigint,
  oldMmrRoot: string,
  withdrawalsRoot: string,
  forcedTransactionsRoot: string,
  witness: MmrAppendWitness,
): string => {
  if (oldCount < 0n) {
    throw new Error(`oldCount must be non-negative (got ${oldCount})`);
  }
  const oldRootBytes = requireHash32Bytes(oldMmrRoot, "oldMmrRoot");
  const tailBagBytes = requireHash32Bytes(witness.tailBag, "witness.tailBag");
  const carryPeakBytes = witness.carryPeaks.map((peak, idx) =>
    requireHash32Bytes(peak, `witness.carryPeaks[${idx}]`),
  );
  const leaf = leafHashBytes(
    requireHash32Bytes(withdrawalsRoot, "withdrawalsRoot"),
    requireHash32Bytes(forcedTransactionsRoot, "forcedTransactionsRoot"),
  );
  const [reconstructedOldRoot, newPeak] = mmrCarryBytes(
    carryPeakBytes,
    0,
    oldCount,
    leaf,
    tailBagBytes,
  );
  if (!reconstructedOldRoot.equals(oldRootBytes)) {
    throw new Error(
      `MMR append witness does not match oldMmrRoot (expected=${oldMmrRoot}, reconstructed=${reconstructedOldRoot.toString("hex")})`,
    );
  }
  return bagStepBytes(newPeak, tailBagBytes).toString("hex");
};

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
