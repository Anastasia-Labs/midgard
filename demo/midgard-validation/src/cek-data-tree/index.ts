import {
  commitMidgardCekBlob,
  encodeMidgardCekDataListNode,
  encodeMidgardCekDataNode,
  encodeMidgardCekDataPairNode,
  hashMidgardCekBlobChunk,
  hashMidgardCekDataListNodePreimage,
  hashMidgardCekDataNodePreimage,
  hashMidgardCekDataPairNodePreimage,
  MIDGARD_CEK_BLOB_CHUNK_BYTES,
  MIDGARD_CEK_EMPTY_DATA_LIST_ROOT,
  MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT,
  type MidgardCekDataListNode,
  type MidgardCekDataNode,
  type MidgardCekDataPairNode,
} from "@al-ft/midgard-core";

import { isPlutusDataMap } from "../plutus-data-narrowing.js";
import { type Data, DataB, DataConstr, DataI, DataList } from "../uplc-data.js";
import {
  buildMidgardCekDataBytesNode,
  buildMidgardCekDataConstrNode,
  buildMidgardCekDataIntegerNode,
  buildMidgardCekDataListLink,
  buildMidgardCekDataListNode,
  buildMidgardCekDataMapNode,
  buildMidgardCekDataPairLink,
  type DataSummary,
  type ListSummary,
  type MidgardCekDataNodeSummary,
  midgardCekDataSequenceSummary,
} from "./nodes.js";

export {
  buildMidgardCekDataBytesNode,
  buildMidgardCekDataConstrNode,
  buildMidgardCekDataIntegerNode,
  buildMidgardCekDataListLink,
  buildMidgardCekDataListNode,
  buildMidgardCekDataMapNode,
  buildMidgardCekDataPairLink,
  encodeMidgardCekDataTreeInteger,
  type MidgardCekDataBlobSink,
  type MidgardCekDataLinkSummary,
  type MidgardCekDataNodeSummary,
  midgardCekDataSequenceSummary,
} from "./nodes.js";

type HashedMaterial<Node> = {
  readonly node: Node;
  readonly preimage: Buffer;
};

type BlobMaterial = {
  readonly kind: "chunk" | "branch";
  readonly preimage: Buffer;
};

export type MidgardCekDataTreeCommitment = {
  readonly root: Uint8Array;
  readonly cborLength: bigint;
  readonly memory: bigint;
  readonly dataNodes: ReadonlyMap<string, HashedMaterial<MidgardCekDataNode>>;
  readonly listNodes: ReadonlyMap<
    string,
    HashedMaterial<MidgardCekDataListNode>
  >;
  readonly pairNodes: ReadonlyMap<
    string,
    HashedMaterial<MidgardCekDataPairNode>
  >;
  readonly blobNodes: ReadonlyMap<string, BlobMaterial>;
};

/**
 * Per-value summaries keyed by `Data` object identity. Passing the same memo
 * to repeated commitments of values that share subtrees makes each later
 * commitment cost only its new nodes.
 */
export type MidgardCekDataSummaryMemo = Map<Data, DataSummary>;

type ListWork = {
  summary: ListSummary;
};

type DataWork =
  | { readonly kind: "visit"; readonly data: Data }
  | {
      readonly kind: "finishData";
      readonly data: Data;
      readonly children: ListWork;
    }
  | {
      readonly kind: "finishListItem";
      readonly item: Data;
      readonly list: ListWork;
    }
  | {
      readonly kind: "finishPairItem";
      readonly key: Data;
      readonly value: Data;
      readonly list: ListWork;
    };

const rootKey = (root: Uint8Array): string => Buffer.from(root).toString("hex");

const addExact = <Node>(
  entries: Map<string, HashedMaterial<Node>>,
  root: Uint8Array,
  material: HashedMaterial<Node>,
): void => {
  const key = rootKey(root);
  const existing = entries.get(key);
  if (existing !== undefined && !existing.preimage.equals(material.preimage)) {
    throw new Error("CEK semantic material hash collision");
  }
  entries.set(key, material);
};

/** The node preimages a material-retaining fold records, by root. */
type TreeMaterial = {
  readonly dataNodes: Map<string, HashedMaterial<MidgardCekDataNode>>;
  readonly listNodes: Map<string, HashedMaterial<MidgardCekDataListNode>>;
  readonly pairNodes: Map<string, HashedMaterial<MidgardCekDataPairNode>>;
  readonly blobNodes: Map<string, BlobMaterial>;
};

/** The root `commitMidgardCekBlob` gives `bytes`, without its node map. */
const blobRoot = (bytes: Uint8Array): Uint8Array =>
  bytes.length <= MIDGARD_CEK_BLOB_CHUNK_BYTES
    ? hashMidgardCekBlobChunk(bytes)
    : commitMidgardCekBlob(bytes).root;

const emptyListWork = (root: Uint8Array): ListWork => ({
  summary: {
    root,
    length: 0n,
    payloadCborLength: 0n,
    memory: 0n,
  },
});

const prependList = (
  head: DataSummary,
  tail: ListSummary,
  material?: TreeMaterial,
): ListSummary => {
  const node = buildMidgardCekDataListLink(head, tail);
  const preimage = encodeMidgardCekDataListNode(node);
  const root = hashMidgardCekDataListNodePreimage(preimage);
  if (material !== undefined)
    addExact(material.listNodes, root, { node, preimage });
  return midgardCekDataSequenceSummary(root, node);
};

/**
 * The one post-order fold behind both entry points: each node is encoded
 * once and hashed from that preimage. With `material` it also records every
 * node preimage by root; without it it keeps only `summaries`.
 */
const foldMidgardCekDataTree = (
  value: Data,
  summaries: MidgardCekDataSummaryMemo,
  material: TreeMaterial | undefined,
): DataSummary => {
  const addBlob = (bytes: Uint8Array): Uint8Array => {
    if (material === undefined) return blobRoot(bytes);
    const committed = commitMidgardCekBlob(bytes);
    for (const [key, node] of committed.nodes) {
      const existing = material.blobNodes.get(key);
      if (
        existing !== undefined &&
        (existing.kind !== node.kind ||
          !existing.preimage.equals(node.preimage))
      ) {
        throw new Error("CEK semantic blob material hash collision");
      }
      material.blobNodes.set(key, node);
    }
    return committed.root;
  };

  const operations: DataWork[] = [{ kind: "visit", data: value }];

  const finishListItem = (item: Data, list: ListWork): void => {
    const head = summaries.get(item);
    if (head === undefined) {
      throw new Error("V1 semantic tree lost a list child summary");
    }
    const tail = list.summary;
    if (
      material === undefined &&
      item instanceof DataConstr &&
      item.fields.length === 0
    ) {
      if (item.constr === 1n && tail.length === 0n) {
        list.summary = absentTail;
        return;
      }
      if (item.constr === 0n && tail === absentTail) {
        list.summary = noDatumOrScript;
        return;
      }
    }
    list.summary = prependList(head, tail, material);
  };

  const finishPairItem = (
    keyData: Data,
    valueData: Data,
    list: ListWork,
  ): void => {
    const key = summaries.get(keyData);
    const mapped = summaries.get(valueData);
    if (key === undefined || mapped === undefined) {
      throw new Error("V1 semantic tree lost a pair child summary");
    }
    const node = buildMidgardCekDataPairLink(key, mapped, list.summary);
    const preimage = encodeMidgardCekDataPairNode(node);
    const root = hashMidgardCekDataPairNodePreimage(preimage);
    if (material !== undefined)
      addExact(material.pairNodes, root, { node, preimage });
    list.summary = midgardCekDataSequenceSummary(root, node);
  };

  const finishNode = (data: Data, node: MidgardCekDataNode): void => {
    const preimage = encodeMidgardCekDataNode(node);
    const root = hashMidgardCekDataNodePreimage(preimage);
    if (material !== undefined)
      addExact(material.dataNodes, root, { node, preimage });
    summaries.set(data, {
      root,
      cborLength: node.cborLength,
      memory: node.memory,
    });
  };

  const finishData = (data: Data, children: ListWork): void => {
    const sequence = children.summary;
    if (data instanceof DataConstr) {
      finishNode(
        data,
        buildMidgardCekDataConstrNode(data.constr, sequence, addBlob),
      );
    } else if (isPlutusDataMap(data)) {
      finishNode(data, buildMidgardCekDataMapNode(sequence));
    } else if (data instanceof DataList) {
      finishNode(data, buildMidgardCekDataListNode(sequence));
    } else {
      throw new Error("V1 semantic tree contains unknown Plutus Data");
    }
  };

  while (operations.length > 0) {
    const operation = operations.pop()!;
    if (operation.kind === "visit") {
      if (summaries.has(operation.data)) {
        continue;
      }
      if (material === undefined) {
        const fixed = fixedLeafSummary(operation.data);
        if (fixed !== undefined) {
          // The caller owns both the memo and the returned root.
          summaries.set(operation.data, {
            ...fixed,
            root: Buffer.from(fixed.root),
          });
          continue;
        }
      }
      if (operation.data instanceof DataConstr) {
        if (operation.data.constr < 0n) {
          throw new Error("Plutus Data constructor must be non-negative");
        }
        const children = emptyListWork(MIDGARD_CEK_EMPTY_DATA_LIST_ROOT);
        operations.push({
          kind: "finishData",
          data: operation.data,
          children,
        });
        // Push in reverse execution order to preserve the recursive fold:
        // each right-to-left child is finalized before its list node.
        for (let index = 0; index < operation.data.fields.length; index += 1) {
          const item = operation.data.fields[index]!;
          operations.push({
            kind: "finishListItem",
            item,
            list: children,
          });
          operations.push({ kind: "visit", data: item });
        }
        continue;
      }
      if (isPlutusDataMap(operation.data)) {
        const children = emptyListWork(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT);
        operations.push({
          kind: "finishData",
          data: operation.data,
          children,
        });
        // Keys, values, and pair nodes retain the original right-to-left order.
        for (let index = 0; index < operation.data.map.length; index += 1) {
          const item = operation.data.map[index]!;
          operations.push({
            kind: "finishPairItem",
            key: item.fst,
            value: item.snd,
            list: children,
          });
          operations.push({ kind: "visit", data: item.snd });
          operations.push({ kind: "visit", data: item.fst });
        }
        continue;
      }
      if (operation.data instanceof DataList) {
        const children = emptyListWork(MIDGARD_CEK_EMPTY_DATA_LIST_ROOT);
        operations.push({
          kind: "finishData",
          data: operation.data,
          children,
        });
        for (let index = 0; index < operation.data.list.length; index += 1) {
          const item = operation.data.list[index]!;
          operations.push({
            kind: "finishListItem",
            item,
            list: children,
          });
          operations.push({ kind: "visit", data: item });
        }
        continue;
      }

      if (operation.data instanceof DataI) {
        finishNode(
          operation.data,
          buildMidgardCekDataIntegerNode(operation.data.int, addBlob),
        );
      } else if (operation.data instanceof DataB) {
        finishNode(
          operation.data,
          buildMidgardCekDataBytesNode(operation.data.bytes, addBlob),
        );
      } else {
        throw new Error("V1 semantic tree contains unknown Plutus Data");
      }
      continue;
    }
    if (operation.kind === "finishListItem") {
      finishListItem(operation.item, operation.list);
      continue;
    }
    if (operation.kind === "finishPairItem") {
      finishPairItem(operation.key, operation.value, operation.list);
      continue;
    }
    finishData(operation.data, operation.children);
  }

  const committed = summaries.get(value);
  if (committed === undefined) {
    throw new Error("V1 semantic tree lost its root summary");
  }
  return committed;
};

/**
 * Builds the semantic commitment consumed by the incremental script-context
 * and CEK builtin proofs. No complete-value proof bound is imposed: leaf
 * bytes and large integer encodings use the canonical 4,095-byte CEK blob
 * chunks, while every structural node remains a small fixed preimage.
 */
export const commitMidgardCekDataTree = (
  value: Data,
  summaries: MidgardCekDataSummaryMemo = new Map(),
): MidgardCekDataTreeCommitment => {
  const material: TreeMaterial = {
    dataNodes: new Map(),
    listNodes: new Map(),
    pairNodes: new Map(),
    blobNodes: new Map(),
  };
  return Object.freeze({
    ...foldMidgardCekDataTree(value, summaries, material),
    ...material,
  });
};

/**
 * The root, CBOR length and memory `commitMidgardCekDataTree` gives `value`,
 * without retaining any node material.
 */
export const summarizeMidgardCekDataTree = (
  value: Data,
  summaries: MidgardCekDataSummaryMemo,
): MidgardCekDataNodeSummary =>
  summaries.get(value) ?? foldMidgardCekDataTree(value, summaries, undefined);

/** The variable parts of an output never enter this table. Derive these
 * three leaves once with the ordinary material-retaining commitment. */
const fixedLeaf = (data: Data): DataSummary => {
  const { root, cborLength, memory } = commitMidgardCekDataTree(data);
  return { root, cborLength, memory };
};

const emptyBytes = fixedLeaf(new DataB(""));
const emptyDatum = fixedLeaf(new DataConstr(0, []));
const absent = fixedLeaf(new DataConstr(1, []));
// A credential without a stake address and a TxOut without a reference
// script end in None. A TxOut without a datum ends in NoOutputDatum, None.
const absentTail = prependList(
  absent,
  emptyListWork(MIDGARD_CEK_EMPTY_DATA_LIST_ROOT).summary,
);
const noDatumOrScript = prependList(emptyDatum, absentTail);

const fixedLeafSummary = (data: Data): DataSummary | undefined => {
  if (data instanceof DataB && data.bytes.length === 0) return emptyBytes;
  if (data instanceof DataConstr && data.fields.length === 0) {
    if (data.constr === 0n) return emptyDatum;
    if (data.constr === 1n) return absent;
  }
  return undefined;
};
