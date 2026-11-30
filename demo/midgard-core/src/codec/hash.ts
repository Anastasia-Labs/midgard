import { midgardBlake2b } from "./blake2b.js";
import { MidgardTxCodecError, MidgardTxCodecErrorCodes } from "./errors.js";

export { midgardBlake2b, midgardBlake2bReady } from "./blake2b.js";

/**
 * Canonical 32-byte hash used by the Midgard tx codec.
 */
export type Hash32 = Buffer;

export const HASH32_LENGTH = 32;
export const HASH28_LENGTH = 28;

/**
 * Validates that a byte slice is exactly 32 bytes long before treating it as a
 * Midgard hash.
 */
export const ensureHash32 = (value: Uint8Array, fieldName: string): Buffer => {
  const hash = Buffer.from(value);
  if (hash.length !== HASH32_LENGTH) {
    throw new MidgardTxCodecError(
      MidgardTxCodecErrorCodes.InvalidFieldType,
      `${fieldName} must be 32 bytes`,
      `length=${hash.length}`,
    );
  }
  return hash;
};

const wrapFreshDigest = (digest: Uint8Array): Buffer =>
  Buffer.from(digest.buffer, digest.byteOffset, digest.byteLength);

/**
 * Computes the canonical Blake2b-256 hash for a payload.
 */
export const computeHash32 = (value: Uint8Array): Buffer =>
  wrapFreshDigest(midgardBlake2b(value, { dkLen: HASH32_LENGTH }));

/** Computes the canonical Blake2b-224 hash used by Cardano script/header ids. */
export const computeHash28 = (value: Uint8Array): Buffer =>
  wrapFreshDigest(midgardBlake2b(value, { dkLen: HASH28_LENGTH }));

/**
 * Recomputes the payload hash and fails if it does not match the expected
 * value.
 */
export const ensureHashMatch = (
  expectedHash: Uint8Array,
  payload: Uint8Array,
  fieldName: string,
): void => {
  const expected = ensureHash32(expectedHash, fieldName);
  const actual = computeHash32(payload);

  if (!expected.equals(actual)) {
    throw new MidgardTxCodecError(
      MidgardTxCodecErrorCodes.HashMismatch,
      `${fieldName} does not match payload hash`,
      `expected=${expected.toString("hex")} actual=${actual.toString("hex")}`,
    );
  }
};
