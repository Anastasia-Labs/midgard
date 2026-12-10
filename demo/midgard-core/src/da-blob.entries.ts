import {
  encodeCborArrayRaw,
  encodeCborBytes,
  encodeCborUnsigned,
  readCborArrayHeader,
  readCborBytes,
  readCborUnsigned,
} from "./codec/cbor.js";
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

const entryFields = (entry: DaEntry): readonly Uint8Array[] =>
  entry.kind === "transaction"
    ? [entry.tx]
    : entry.kind === "forcedTransaction"
      ? [entry.key, entry.value, entry.tx]
      : [entry.key, entry.value];

/** Fields after the kind code, per kind. */
const fieldCount = (kind: DaEntryKind): number =>
  kind === "transaction" ? 1 : kind === "forcedTransaction" ? 3 : 2;

/** Canonical CBOR `[kind, field, ...]` for one entry. */
export const encodeDaEntry = (entry: DaEntry): Buffer =>
  encodeCborArrayRaw([
    encodeCborUnsigned(BigInt(DaEntryKind[entry.kind])),
    ...entryFields(entry).map(encodeCborBytes),
  ]);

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
  if (head.length !== 1 + fieldCount(kind)) {
    return failDaWire(
      "wrong_item_count",
      `${kind} entry at offset ${offset.toString()} has ${head.length.toString()} items, expected ${(1 + fieldCount(kind)).toString()}`,
    );
  }
  const fields: Buffer[] = [];
  let next = code.nextOffset;
  for (let i = 0; i < fieldCount(kind); i += 1) {
    const field = readCborBytes(bytes, next, `${kind} field`);
    fields.push(field.value);
    next = field.nextOffset;
  }
  const [first, second, third] = fields as [Buffer, Buffer, Buffer];
  const entry: DaEntry =
    kind === "transaction"
      ? { kind, tx: first }
      : kind === "forcedTransaction"
        ? { kind, key: first, value: second, tx: third }
        : { kind, key: first, value: second };
  return { entry, nextOffset: next };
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
