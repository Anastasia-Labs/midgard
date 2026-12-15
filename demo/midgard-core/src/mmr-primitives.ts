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

export const MMR_EMPTY_ROOT_BYTES = Buffer.alloc(32, 0);
const LEAF_DOMAIN_TAG = Buffer.from([0x00]);
const NODE_DOMAIN_TAG = Buffer.from([0x01]);
const BAG_DOMAIN_TAG = Buffer.from([0x02]);
export const HEX_32_BYTES_REGEX = /^[0-9a-f]{64}$/u;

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

export const requireHash32Bytes = (
  value: string,
  fieldName: string,
): Buffer => {
  if (!HEX_32_BYTES_REGEX.test(value)) {
    throw new Error(
      `${fieldName} must be 32 lowercase hex bytes (got length ${value.length})`,
    );
  }
  return Buffer.from(value, "hex");
};

export const leafHashBytes = (
  withdrawalsRoot: Buffer,
  forcedTransactionsRoot: Buffer,
): Buffer =>
  midgardBlake2b256([LEAF_DOMAIN_TAG, withdrawalsRoot, forcedTransactionsRoot]);

export const nodeHashBytes = (left: Buffer, right: Buffer): Buffer =>
  midgardBlake2b256([NODE_DOMAIN_TAG, left, right]);

export const bagStepBytes = (peak: Buffer, tailBag: Buffer): Buffer =>
  midgardBlake2b256([BAG_DOMAIN_TAG, peak, tailBag]);

export const bagPeaksBytes = (
  peaksLsbFirst: readonly Buffer[],
  initialAcc: Buffer = MMR_EMPTY_ROOT_BYTES,
): Buffer => {
  let acc = initialAcc;
  for (let i = peaksLsbFirst.length - 1; i >= 0; i -= 1) {
    acc = bagStepBytes(peaksLsbFirst[i]!, acc);
  }
  return acc;
};

export const leafInputToBytes = (leaf: MmrLeafInput): Buffer =>
  leafHashBytes(
    requireHash32Bytes(leaf.withdrawalsRoot, "withdrawalsRoot"),
    requireHash32Bytes(leaf.forcedTransactionsRoot, "forcedTransactionsRoot"),
  );
