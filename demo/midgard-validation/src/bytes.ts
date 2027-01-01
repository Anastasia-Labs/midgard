/**
 * Byte and integer helpers shared by the CEK, builtin and decode modules.
 */
import { midgardBlake2b } from "@al-ft/midgard-core";

/** `Quantity` bounds: a signed 128-bit integer (Value.hs:157-160). */
export const MIN_QUANTITY = -(1n << 127n);
export const MAX_QUANTITY = (1n << 127n) - 1n;

export const sameBytes = (left: Uint8Array, right: Uint8Array): boolean =>
  left.byteLength === right.byteLength && Buffer.compare(left, right) === 0;

/** Lexicographic byte order: a proper prefix sorts first. */
export const compareBytes = (left: Uint8Array, right: Uint8Array): number => {
  const shared = Math.min(left.length, right.length);
  for (let index = 0; index < shared; index++) {
    if (left[index] !== right[index]) return left[index]! - right[index]!;
  }
  return left.length - right.length;
};

/** Unsigned big-endian integer. */
export const bigEndian = (source: Uint8Array): bigint =>
  source.length === 0 ? 0n : BigInt(`0x${Buffer.from(source).toString("hex")}`);

export const zigzag = (z: bigint): bigint =>
  z % 2n === 0n ? z / 2n : -(z / 2n) - 1n;

type Summary = {
  readonly root: Uint8Array;
  readonly cborLength: bigint;
  readonly memory: bigint;
};

export const sameSummary = (left: Summary, right: Summary): boolean =>
  sameBytes(left.root, right.root) &&
  left.cborLength === right.cborLength &&
  left.memory === right.memory;

export const hash32 = (bytes: Uint8Array): Buffer =>
  Buffer.from(midgardBlake2b(bytes, { dkLen: 32 }));
