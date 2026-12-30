import { CML } from "@lucid-evolution/lucid";

import {
  constrFieldRanges,
  countPlutusDataNodes,
  encodeCborHeader,
  parseCompletePlutusData,
} from "./plutus-data-cbor.parse-array-item-ranges.js";
import {
  type CborNode,
  parseCborNode,
} from "./plutus-data-cbor.parse-cbor-node.js";

const EMPTY_ARRAY = Buffer.from([0x80]);
const PAIR = Buffer.from([0x82]);
const INDEFINITE_BYTES = Buffer.from([0x5f]);
const INDEFINITE_ARRAY = Buffer.from([0x9f]);
const BREAK = Buffer.from([0xff]);

/**
 * Joins the keys and values of the map that ends `parts`, whose keys and
 * values start in turn at `starts`, and puts its entries in encoded-key order.
 */
const sortLastMap = (parts: Buffer[], starts: readonly number[]): void => {
  const join = (index: number) => {
    const pieces = parts.slice(starts[index], starts[index + 1]);
    return pieces.length === 1 ? pieces[0]! : Buffer.concat(pieces);
  };
  const entries: (readonly [Buffer, Buffer])[] = [];
  for (let index = 0; index < starts.length; index += 2)
    entries.push([join(index), join(index + 1)]);
  entries.sort(([left], [right]) => Buffer.compare(left, right));
  parts.length = starts[0]!;
  for (const [key, value] of entries) parts.push(key, value);
};

/**
 * Writes the parts in visit order and joins them once, so a value costs its
 * size however deeply it nests. Only a sorted map joins its entries first.
 */
export const encodeCborNodeWithDefiniteMaps = (
  node: CborNode,
  sortMaps: boolean,
  chunkByteStrings = true,
  normalizeData = false,
): Buffer => {
  const parts: Buffer[] = [];
  // Nodes still to write, and steps to run once the nodes above them are.
  const stack: (CborNode | (() => void))[] = [node];
  const pushItems = (items: readonly CborNode[]) => {
    for (let index = items.length - 1; index >= 0; index -= 1)
      stack.push(items[index]!);
  };
  const writeBreak = () => {
    parts.push(BREAK);
  };
  const writeBytes = (bytes: Buffer) => {
    if (!chunkByteStrings || bytes.length <= 64) {
      parts.push(encodeCborHeader(2, BigInt(bytes.length)), bytes);
      return;
    }
    parts.push(INDEFINITE_BYTES);
    for (let offset = 0; offset < bytes.length; offset += 64) {
      const chunk = bytes.subarray(offset, offset + 64);
      parts.push(encodeCborHeader(2, BigInt(chunk.length)), chunk);
    }
    parts.push(BREAK);
  };

  while (stack.length > 0) {
    const current = stack.pop()!;
    if (typeof current === "function") {
      current();
      continue;
    }
    switch (current.kind) {
      case "uint":
        parts.push(encodeCborHeader(0, current.value));
        break;
      case "nint":
        parts.push(encodeCborHeader(1, current.value));
        break;
      case "bytes":
        writeBytes(current.value);
        break;
      case "array":
        if (current.items.length === 0) {
          parts.push(EMPTY_ARRAY);
          break;
        }
        parts.push(INDEFINITE_ARRAY);
        stack.push(writeBreak);
        pushItems(current.items);
        break;
      case "map": {
        const { entries } = current;
        parts.push(encodeCborHeader(5, BigInt(entries.length)));
        if (!sortMaps || entries.length < 2) {
          for (let index = entries.length - 1; index >= 0; index -= 1)
            pushItems(entries[index]!);
          break;
        }
        const starts: number[] = [];
        const markStart = () => {
          starts.push(parts.length);
        };
        stack.push(() => sortLastMap(parts, starts));
        for (let index = entries.length - 1; index >= 0; index -= 1) {
          const [key, value] = entries[index]!;
          stack.push(value, markStart, key, markStart);
        }
        break;
      }
      case "tag": {
        const { tag, value } = current;
        if (
          normalizeData &&
          (tag === 2n || tag === 3n) &&
          value.kind === "bytes"
        ) {
          let first = 0;
          while (first < value.value.length && value.value[first] === 0)
            first++;
          const magnitude = value.value.subarray(first);
          if (magnitude.length <= 8) {
            parts.push(
              encodeCborHeader(
                tag === 2n ? 0 : 1,
                magnitude.length === 0
                  ? 0n
                  : BigInt(`0x${magnitude.toString("hex")}`),
              ),
            );
          } else {
            parts.push(encodeCborHeader(6, tag));
            writeBytes(magnitude);
          }
          break;
        }
        if (
          tag === 102n &&
          value.kind === "array" &&
          value.items.length === 2
        ) {
          const [index, fields] = value.items;
          if (normalizeData && index!.kind === "uint" && index!.value < 128n) {
            parts.push(
              encodeCborHeader(
                6,
                index!.value < 7n ? 121n + index!.value : 1273n + index!.value,
              ),
            );
            stack.push(fields!);
          } else {
            parts.push(encodeCborHeader(6, tag), PAIR);
            pushItems(value.items);
          }
          break;
        }
        parts.push(encodeCborHeader(6, tag));
        stack.push(value);
        break;
      }
    }
  }

  return Buffer.concat(parts);
};

/**
 * Mirrors `cbor.serialise(builtin.b_data(bytes))`. Plutus Data byte strings
 * longer than 64 bytes use an indefinite byte string containing definite
 * chunks of at most 64 bytes.
 */
export const aikenSerialisedPlutusDataBytes = (bytes: Uint8Array): Buffer =>
  encodeCborNodeWithDefiniteMaps(
    { kind: "bytes", value: Buffer.from(bytes) },
    true,
  );

const aikenSerialisedPlutusDataCborWithMapOrder = (
  cbor: string,
  sortMaps: boolean,
): string => {
  const node = parseCompletePlutusData(cbor);
  countPlutusDataNodes(node);
  return encodeCborNodeWithDefiniteMaps(node, sortMaps, true, true).toString(
    "hex",
  );
};

export const aikenSerialisedPlutusDataCbor = (cbor: string): string =>
  aikenSerialisedPlutusDataCborWithMapOrder(cbor, true);

/**
 * Mirrors `serialiseData` for an already constructed Data value. Unlike
 * typed SDK encoders, a raw Plutus Data map retains its explicit pair order,
 * and that order is observable through both `unMapData` and serialization.
 */
export const aikenSerialisedPlutusDataCborPreservingMapOrder = (
  cbor: string,
): string => aikenSerialisedPlutusDataCborWithMapOrder(cbor, false);

export const plutusConstrFieldCbor = (
  cbor: string,
  fieldPath: readonly number[],
): string => {
  let current = Buffer.from(cbor, "hex");
  for (const index of fieldPath) {
    const fields = constrFieldRanges(current);
    const field = fields.items[index];
    if (field === undefined) {
      throw new Error(`Constructor field ${index.toString()} is missing`);
    }
    current = current.subarray(field.start, field.end);
  }
  return current.toString("hex");
};

export const aikenSerialisedPlutusConstrFieldCbor = (
  cbor: string,
  fieldPath: readonly number[],
): string =>
  aikenSerialisedPlutusDataCbor(plutusConstrFieldCbor(cbor, fieldPath));

/** Replace one constructor field without decoding arbitrary Data through a JS
 * Map. Parent encodings and all other fields stay byte-for-byte unchanged;
 * repeated map keys and pair order in the replacement remain observable. */
export const replacePlutusConstrFieldCbor = (
  cbor: string,
  fieldPath: readonly number[],
  replacementCbor: string,
): string => {
  const checked = (value: string) => {
    if (!/^(?:[0-9a-fA-F]{2})+$/u.test(value))
      throw new Error("Expected complete PlutusData CBOR hex");
    const bytes = Buffer.from(value, "hex");
    if (parseCborNode(bytes, 0).offset !== bytes.length)
      throw new Error("Unexpected trailing bytes in PlutusData CBOR");
    const decoded = CML.PlutusData.from_cbor_hex(value);
    decoded.free();
    return bytes;
  };
  const original = checked(cbor);
  const replacement = checked(replacementCbor);
  let current = original;
  let offset = 0;
  for (const index of fieldPath) {
    if (!Number.isSafeInteger(index) || index < 0)
      throw new Error("Constructor field index must be a safe natural number");
    const field = constrFieldRanges(current).items[index];
    if (field === undefined)
      throw new Error(`Constructor field ${index.toString()} is missing`);
    offset += field.start;
    current = current.subarray(field.start, field.end);
  }
  return Buffer.concat([
    original.subarray(0, offset),
    replacement,
    original.subarray(offset + current.length),
  ]).toString("hex");
};

export const canonicalPlutusDataCbor = (cbor: string): string => {
  const data = CML.PlutusData.from_cbor_hex(cbor);
  try {
    return data.to_canonical_cbor_hex();
  } finally {
    data.free();
  }
};

export const MIDGARD_PLUTUS_DATA_MAX_BYTES_CHUNK = 64;

export const isMidgardPlutusDataConstrTag = (tag: bigint): boolean =>
  (tag >= 121n && tag <= 127n) || (tag >= 1_280n && tag <= 1_400n);

export type MidgardPlutusDataHead = {
  readonly major: number;
  readonly value: bigint | null;
  readonly offset: number;
};
