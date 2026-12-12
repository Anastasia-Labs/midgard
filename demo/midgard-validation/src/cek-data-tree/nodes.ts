import {
  midgardCekDataBytesCborLength,
  midgardCekDataBytesMemory,
  midgardCekDataConstrCborLength,
  midgardCekDataListCborLength,
  type MidgardCekDataListNode,
  midgardCekDataMapCborLength,
  type MidgardCekDataNode,
  type MidgardCekDataPairNode,
} from "@al-ft/midgard-core";

import { encodeMidgardCekPlutusData } from "../plutus-data-iterative.encode.js";
import { midgardCekIntegerMemorySize } from "../plutus-data-iterative.memory.js";
import { DataI } from "../uplc-data.js";

export type DataSummary = {
  readonly root: Uint8Array;
  readonly cborLength: bigint;
  readonly memory: bigint;
};

export type ListSummary = {
  readonly root: Uint8Array;
  readonly length: bigint;
  readonly payloadCborLength: bigint;
  readonly memory: bigint;
};

/** Cardano CBOR of an integer leaf or large constructor index. */
export const encodeMidgardCekDataTreeInteger = (value: bigint): Buffer =>
  encodeMidgardCekPlutusData(new DataI(value));

/** Commits leaf or constructor-index bytes as a blob and returns its root. */
export type MidgardCekDataBlobSink = (bytes: Uint8Array) => Uint8Array;

/** The summary a parent node records for one child Data node. */
export type MidgardCekDataNodeSummary = DataSummary;

/** The summary a parent node records for its list or map entry sequence. */
export type MidgardCekDataLinkSummary = ListSummary;

/** List link `head :: tail`. */
export const buildMidgardCekDataListLink = (
  head: DataSummary,
  tail: ListSummary,
): MidgardCekDataListNode => ({
  head: head.root,
  headCborLength: head.cborLength,
  headMemory: head.memory,
  tail: tail.root,
  length: tail.length + 1n,
  payloadCborLength: head.cborLength + tail.payloadCborLength,
  memory: head.memory + tail.memory,
});

/** Map entry link `(key, value) :: tail`. */
export const buildMidgardCekDataPairLink = (
  key: DataSummary,
  value: DataSummary,
  tail: ListSummary,
): MidgardCekDataPairNode => ({
  key: key.root,
  keyCborLength: key.cborLength,
  keyMemory: key.memory,
  value: value.root,
  valueCborLength: value.cborLength,
  valueMemory: value.memory,
  tail: tail.root,
  length: tail.length + 1n,
  payloadCborLength: key.cborLength + value.cborLength + tail.payloadCborLength,
  memory: key.memory + value.memory + tail.memory,
});

/** The sequence summary a list or pair link stands for. */
export const midgardCekDataSequenceSummary = (
  root: Uint8Array,
  link: MidgardCekDataListNode | MidgardCekDataPairNode,
): ListSummary => ({
  root,
  length: link.length,
  payloadCborLength: link.payloadCborLength,
  memory: link.memory,
});

/** Constructor node over an already committed fields sequence. */
export const buildMidgardCekDataConstrNode = (
  constructor: bigint,
  fields: ListSummary,
  addBlob: MidgardCekDataBlobSink,
): MidgardCekDataNode => {
  const cborLength = midgardCekDataConstrCborLength(
    constructor,
    fields.length,
    fields.payloadCborLength,
  );
  const memory = 4n + fields.memory;
  if (constructor <= 127n) {
    return {
      kind: "constrSmall",
      constructor,
      fieldsCount: fields.length,
      fieldsRoot: fields.root,
      cborLength,
      memory,
    };
  }
  const constructorCbor = encodeMidgardCekDataTreeInteger(constructor);
  return {
    kind: "constrLarge",
    constructorCborRoot: addBlob(constructorCbor),
    constructorCborLength: BigInt(constructorCbor.length),
    constructorMemory: 4n + midgardCekIntegerMemorySize(constructor),
    fieldsCount: fields.length,
    fieldsRoot: fields.root,
    cborLength,
    memory,
  };
};

/** Map node over an already committed entry sequence. */
export const buildMidgardCekDataMapNode = (
  entries: ListSummary,
): MidgardCekDataNode => ({
  kind: "map",
  entriesCount: entries.length,
  entriesRoot: entries.root,
  cborLength: midgardCekDataMapCborLength(
    entries.length,
    entries.payloadCborLength,
  ),
  memory: 4n + entries.memory,
});

/** List node over an already committed item sequence. */
export const buildMidgardCekDataListNode = (
  items: ListSummary,
): MidgardCekDataNode => ({
  kind: "list",
  itemsCount: items.length,
  itemsRoot: items.root,
  cborLength: midgardCekDataListCborLength(
    items.length,
    items.payloadCborLength,
  ),
  memory: 4n + items.memory,
});

export const buildMidgardCekDataIntegerNode = (
  value: bigint,
  addBlob: MidgardCekDataBlobSink,
): MidgardCekDataNode => {
  const cbor = encodeMidgardCekDataTreeInteger(value);
  return {
    kind: "integer",
    cborRoot: addBlob(cbor),
    cborLength: BigInt(cbor.length),
    memory: 4n + midgardCekIntegerMemorySize(value),
  };
};

export const buildMidgardCekDataBytesNode = (
  bytes: Uint8Array,
  addBlob: MidgardCekDataBlobSink,
): MidgardCekDataNode => ({
  kind: "bytes",
  bytesRoot: addBlob(bytes),
  bytesLength: BigInt(bytes.length),
  cborLength: midgardCekDataBytesCborLength(BigInt(bytes.length)),
  memory: midgardCekDataBytesMemory(BigInt(bytes.length)),
});
