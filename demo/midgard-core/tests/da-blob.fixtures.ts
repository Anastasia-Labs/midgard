import { expect } from "vitest";

import { type DaEntry, DaEntryKind } from "../src/da-blob.entries.js";
import { DaWireError, type DaWireReasonCode } from "../src/da-blob.errors.js";

/** xorshift32, so every generated case is the same on every run. */
export const prng = (seed: number) => {
  let state = seed >>> 0 || 1;
  return () => {
    state ^= state << 13;
    state >>>= 0;
    state ^= state >>> 17;
    state ^= state << 5;
    state >>>= 0;
    return state;
  };
};

export type Prng = ReturnType<typeof prng>;

export const bytes = (length: number, next: () => number): Uint8Array => {
  const out = new Uint8Array(length);
  for (let i = 0; i < length; i++) out[i] = next() & 0xff;
  return out;
};

/** Bytes that zstd cannot shrink. */
export const randomBytes = (next: Prng, length: number): Buffer => {
  const words = Buffer.allocUnsafe(Math.ceil(length / 4) * 4);
  for (let i = 0; i < words.length; i += 4) {
    words.writeUInt32LE(next(), i);
  }
  return words.subarray(0, length);
};

const KINDS = Object.keys(DaEntryKind) as (keyof typeof DaEntryKind)[];

/** A random entry whose fields are at most `maxField` bytes each. */
export const randomEntry = (next: Prng, maxField: number): DaEntry => {
  const kind = KINDS[next() % KINDS.length]!;
  const field = () => randomBytes(next, next() % (maxField + 1));
  if (kind === "transaction") {
    return { kind, tx: field() };
  }
  if (kind === "forcedTransaction") {
    return { kind, key: field(), value: field(), tx: field() };
  }
  return { kind, key: field(), value: field() };
};

const fieldsOf = (entry: DaEntry): readonly (Uint8Array | undefined)[] => [
  "key" in entry ? entry.key : undefined,
  "value" in entry ? entry.value : undefined,
  "tx" in entry ? entry.tx : undefined,
];

/** True when both hold the same bytes. `toEqual` walks a buffer one element
 * at a time, which takes seconds on a blob-sized one. */
export const sameBytes = (a: Uint8Array, b: Uint8Array): boolean =>
  Buffer.compare(a, b) === 0;

/** Asserts two entry lists agree in order, kind and every field's bytes. */
export const expectEntriesEqual = (
  actual: readonly DaEntry[],
  expected: readonly DaEntry[],
): void => {
  expect(actual.length).toBe(expected.length);
  expected.forEach((entry, index) => {
    const got = actual[index]!;
    expect(got.kind).toBe(entry.kind);
    const gotFields = fieldsOf(got);
    fieldsOf(entry).forEach((field, slot) => {
      const gotField = gotFields[slot];
      expect(gotField === undefined).toBe(field === undefined);
      if (field !== undefined && gotField !== undefined) {
        expect(sameBytes(gotField, field)).toBe(true);
      }
    });
  });
};

export const expectWireReason = async (
  operation: Promise<unknown> | (() => unknown),
  reasonCode: DaWireReasonCode,
): Promise<DaWireError> => {
  let thrown: unknown;
  try {
    if (typeof operation === "function") {
      operation();
    } else {
      await operation;
    }
  } catch (error) {
    thrown = error;
  }
  expect(thrown).toBeInstanceOf(DaWireError);
  expect((thrown as DaWireError).reasonCode).toBe(reasonCode);
  return thrown as DaWireError;
};
