/**
 * The recursive functions the iterative Plutus Data code replaced, kept here
 * as differential oracles (and nowhere in production source).
 */

import {
  encodeCardanoBytes,
  encodeCardanoInteger,
  encodeSmallCborArgument,
} from "../src/cek-constant.semantic-data.js";
import { isPlutusDataMap } from "../src/plutus-data-narrowing.js";
import {
  type Data,
  DataB,
  DataConstr,
  DataI,
  DataList,
} from "../src/uplc-data.js";

const encodeCardanoList = (items: readonly Buffer[]): Buffer =>
  items.length === 0
    ? Buffer.from([0x80])
    : Buffer.concat([Buffer.from([0x9f]), ...items, Buffer.from([0xff])]);

/** The recursive `encodeMidgardCekPlutusData` before the iterative rewrite. */
export const recursiveEncodeMidgardCekPlutusData = (data: Data): Buffer => {
  if (data instanceof DataI) {
    return encodeCardanoInteger(data.int);
  }
  if (data instanceof DataB) {
    return encodeCardanoBytes(data.bytes);
  }
  if (data instanceof DataList) {
    return encodeCardanoList(
      data.list.map((item) => recursiveEncodeMidgardCekPlutusData(item)),
    );
  }
  if (isPlutusDataMap(data)) {
    return Buffer.concat([
      encodeSmallCborArgument(5, BigInt(data.map.length)),
      ...data.map.flatMap((entry) => [
        recursiveEncodeMidgardCekPlutusData(entry.fst),
        recursiveEncodeMidgardCekPlutusData(entry.snd),
      ]),
    ]);
  }
  if (data instanceof DataConstr) {
    const fields = encodeCardanoList(
      data.fields.map((field) => recursiveEncodeMidgardCekPlutusData(field)),
    );
    if (data.constr <= 6n) {
      return Buffer.concat([
        encodeSmallCborArgument(6, 121n + data.constr),
        fields,
      ]);
    }
    if (data.constr <= 127n) {
      return Buffer.concat([
        encodeSmallCborArgument(6, 1280n + data.constr - 7n),
        fields,
      ]);
    }
    return Buffer.concat([
      encodeSmallCborArgument(6, 102n),
      Buffer.from([0x82]),
      encodeCardanoInteger(data.constr),
      fields,
    ]);
  }
  throw new Error("V1 constant contains unknown Plutus Data");
};

// Cardano's ExMemory sizes, written out independently of production: a byte
// string is its 8-byte words and an integer its 64-bit magnitude words, each
// at least one.
const byteStringWords = (bytes: Uint8Array): bigint =>
  bytes.length === 0 ? 1n : BigInt(Math.floor((bytes.length - 1) / 8) + 1);

const integerWords = (value: bigint): bigint => {
  const magnitude = value < 0n ? -value : value;
  if (magnitude === 0n) return 1n;
  return BigInt(Math.floor((magnitude.toString(2).length - 1) / 64) + 1);
};

/**
 * The recursive `midgardCekDataMemorySize` before the iterative rewrite, with
 * leaf sizes in Cardano's words.
 */
export const recursiveMidgardCekDataMemorySize = (value: Data): bigint => {
  if (value instanceof DataConstr) {
    return (
      4n +
      value.fields.reduce(
        (total, field) => total + recursiveMidgardCekDataMemorySize(field),
        0n,
      )
    );
  }
  if (isPlutusDataMap(value)) {
    return (
      4n +
      value.map.reduce(
        (total, entry) =>
          total +
          recursiveMidgardCekDataMemorySize(entry.fst) +
          recursiveMidgardCekDataMemorySize(entry.snd),
        0n,
      )
    );
  }
  if (value instanceof DataList) {
    return (
      4n +
      value.list.reduce(
        (total, item) => total + recursiveMidgardCekDataMemorySize(item),
        0n,
      )
    );
  }
  if (value instanceof DataI) {
    return 4n + integerWords(value.int);
  }
  if (value instanceof DataB) {
    return 4n + byteStringWords(value.bytes);
  }
  throw new Error("V1 data constant has an unknown node");
};
