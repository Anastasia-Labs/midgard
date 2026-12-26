import {
  encodeCborArrayRaw,
  encodeCborUnsigned,
  readCborArrayHeader,
  readCborBytes,
  readCborUnsigned,
} from "./codec/cbor.js";
import {
  encodeCborArrayHeader,
  encodeCborBytesHeader,
} from "./codec/cbor.skip-cbor-item.js";
import { failDaWire, readDaWire } from "./da-blob.errors.js";

/** Kind code that opens each entry's CBOR array. */
export const DaEntryKind = {
  transaction: 0,
  withdrawal: 1,
  deposit: 2,
  forcedTransaction: 3,
  transitionStep: 4,
  eventToStep: 5,
} as const;

export type DaEntryKind = keyof typeof DaEntryKind;

/** One entry of a blob. Every field is a byte string. */
export type DaEntry =
  | { readonly kind: "transaction"; readonly tx: Uint8Array }
  | {
      readonly kind:
        | "withdrawal"
        | "deposit"
        | "transitionStep"
        | "eventToStep";
      readonly key: Uint8Array;
      readonly value: Uint8Array;
    }
  | {
      readonly kind: "forcedTransaction";
      readonly key: Uint8Array;
      readonly value: Uint8Array;
      readonly tx: Uint8Array;
    };

const KIND_BY_CODE: readonly DaEntryKind[] = [
  "transaction",
  "withdrawal",
  "deposit",
  "forcedTransaction",
  "transitionStep",
  "eventToStep",
];

/** Fields after the kind code, per kind. */
const fieldCount = (kind: DaEntryKind): number =>
  kind === "transaction" ? 1 : kind === "forcedTransaction" ? 3 : 2;

// Each kind fixes both its array length and its first item.
const ENTRY_HEADS = KIND_BY_CODE.map((kind) =>
  Buffer.concat([
    encodeCborArrayHeader(1 + fieldCount(kind)),
    encodeCborUnsigned(BigInt(DaEntryKind[kind])),
  ]),
);

/** Write each field only once into the final canonical [kind, field, ...]. */
export const encodeDaEntry = (entry: DaEntry): Buffer => {
  const parts: Uint8Array[] = [ENTRY_HEADS[DaEntryKind[entry.kind]]!];
  if (entry.kind !== "transaction") {
    parts.push(
      encodeCborBytesHeader(entry.key),
      entry.key,
      encodeCborBytesHeader(entry.value),
      entry.value,
    );
  }
  if (entry.kind === "transaction" || entry.kind === "forcedTransaction") {
    parts.push(encodeCborBytesHeader(entry.tx), entry.tx);
  }
  return Buffer.concat(parts);
};

/** Canonical CBOR list of entries: the inner bytes of a blob. */
export const encodeDaEntryList = (entries: readonly DaEntry[]): Buffer =>
  encodeCborArrayRaw(entries.map(encodeDaEntry));

const readEntry = (
  bytes: Uint8Array,
  offset: number,
): { readonly entry: DaEntry; readonly nextOffset: number } => {
  const head = readCborArrayHeader(bytes, offset, "entry");
  const code = readCborUnsigned(bytes, head.nextOffset, "entry kind");
  // A code past the table, however large, indexes nothing.
  const kind = KIND_BY_CODE[Number(code.value)];
  if (kind === undefined) {
    return failDaWire(
      "unknown_entry_kind",
      `entry kind ${code.value.toString()} at offset ${offset.toString()} is not known`,
    );
  }
  const expected = 1 + fieldCount(kind);
  if (head.length !== expected) {
    return failDaWire(
      "wrong_item_count",
      `${kind} entry at offset ${offset.toString()} has ${head.length.toString()} items, expected ${expected.toString()}`,
    );
  }
  const field = `${kind} field`;
  const first = readCborBytes(bytes, code.nextOffset, field);
  if (kind === "transaction") {
    return { entry: { kind, tx: first.value }, nextOffset: first.nextOffset };
  }
  const second = readCborBytes(bytes, first.nextOffset, field);
  const key = first.value;
  const value = second.value;
  if (kind === "forcedTransaction") {
    const third = readCborBytes(bytes, second.nextOffset, field);
    return {
      entry: { kind, key, value, tx: third.value },
      nextOffset: third.nextOffset,
    };
  }
  return { entry: { kind, key, value }, nextOffset: second.nextOffset };
};

/**
 * Decodes a whole entry list. It refuses any byte the encoder would not have
 * written: a non-minimal head, an indefinite length, an unknown kind, a wrong
 * item count, an item that is not a byte string, and trailing bytes.
 */
export const decodeDaEntryList = (inner: Uint8Array): DaEntry[] =>
  readDaWire(() => {
    const head = readCborArrayHeader(inner, 0, "entry list");
    const entries: DaEntry[] = [];
    let offset = head.nextOffset;
    for (let i = 0; i < head.length; i += 1) {
      const read = readEntry(inner, offset);
      entries.push(read.entry);
      offset = read.nextOffset;
    }
    if (offset !== inner.length) {
      return failDaWire(
        "trailing_bytes",
        `entry list ends at ${offset.toString()} of ${inner.length.toString()} bytes`,
      );
    }
    return entries;
  });
