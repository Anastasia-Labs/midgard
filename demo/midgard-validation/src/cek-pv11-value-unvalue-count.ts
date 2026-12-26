/**
 * Canonicality checker & `MidgardCekValCountV1` node-count worklist helpers
 * for `unValueData` (99) in `cek_core_staged_pv11_value_map_loop`.
 */
import { type MidgardCekDataNode } from "@al-ft/midgard-core";
import { Constr, type Data } from "@lucid-evolution/lucid";

import type { Bytes } from "./cek-builtin.argument-kinds.js";
import {
  dataListNodeData,
  dataNodeData,
  dataPairNodeData,
} from "./cek-data.data-node-data.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import {
  compareBytesLex,
  hex,
  inQtyBound,
  listCursorData,
  MAX_VALUE_KEY_BYTES,
  NONE,
  type PairCursor,
  pairCursorData,
  peelListCursor,
  peelPairCursor,
  pushValCountFrame,
  some,
} from "./cek-pv11-value-shared.js";

export const topChildrenOpts = (
  store: MidgardCekSemanticStore,
  node: MidgardCekDataNode,
): { readonly listOpt: Data; readonly pairOpt: Data } => {
  if (node.kind === "constrSmall" || node.kind === "constrLarge") {
    return {
      listOpt:
        node.fieldsCount > 0n
          ? some(dataListNodeData(store.link(node.fieldsRoot)) as Data)
          : NONE,
      pairOpt: NONE,
    };
  }
  if (node.kind === "list") {
    return {
      listOpt:
        node.itemsCount > 0n
          ? some(dataListNodeData(store.link(node.itemsRoot)) as Data)
          : NONE,
      pairOpt: NONE,
    };
  }
  if (node.kind === "map") {
    return {
      listOpt: NONE,
      pairOpt:
        node.entriesCount > 0n
          ? some(dataPairNodeData(store.pairLink(node.entriesRoot)) as Data)
          : NONE,
    };
  }
  return { listOpt: NONE, pairOpt: NONE };
};

export type CountStackItem =
  | {
      readonly kind: "node";
      readonly root: Bytes;
      readonly cborLength: bigint;
      readonly memory: bigint;
      readonly frame: Data;
      readonly tailRoot: Buffer;
    }
  | {
      readonly kind: "pair";
      readonly cursor: PairCursor;
      readonly frame: Data;
      readonly tailRoot: Buffer;
    }
  | {
      readonly kind: "list";
      readonly cursor: PairCursor;
      readonly frame: Data;
      readonly tailRoot: Buffer;
    };

export const pushNodeChildrenToStack = (
  store: MidgardCekSemanticStore,
  node: MidgardCekDataNode,
  stack: CountStackItem[],
  stackRoot: Buffer,
): Buffer => {
  if (node.kind === "constrSmall" || node.kind === "constrLarge") {
    if (node.fieldsCount === 0n) return stackRoot;
    const lnk = store.link(node.fieldsRoot);
    const cursor: PairCursor = {
      root: Buffer.from(node.fieldsRoot),
      len: node.fieldsCount,
      pcl: lnk.payloadCborLength,
      mem: lnk.memory,
    };
    const frame = new Constr(2, [listCursorData(cursor)]);
    stack.push({ kind: "list", cursor, frame, tailRoot: stackRoot });
    return pushValCountFrame(frame, stackRoot);
  }
  if (node.kind === "list") {
    if (node.itemsCount === 0n) return stackRoot;
    const lnk = store.link(node.itemsRoot);
    const cursor: PairCursor = {
      root: Buffer.from(node.itemsRoot),
      len: node.itemsCount,
      pcl: lnk.payloadCborLength,
      mem: lnk.memory,
    };
    const frame = new Constr(2, [listCursorData(cursor)]);
    stack.push({ kind: "list", cursor, frame, tailRoot: stackRoot });
    return pushValCountFrame(frame, stackRoot);
  }
  if (node.kind === "map") {
    if (node.entriesCount === 0n) return stackRoot;
    const pr = store.pairLink(node.entriesRoot);
    const cursor: PairCursor = {
      root: Buffer.from(node.entriesRoot),
      len: node.entriesCount,
      pcl: pr.payloadCborLength,
      mem: pr.memory,
    };
    const frame = new Constr(1, [pairCursorData(cursor)]);
    stack.push({ kind: "pair", cursor, frame, tailRoot: stackRoot });
    return pushValCountFrame(frame, stackRoot);
  }
  return stackRoot;
};

/** Checks whether the Data tree at `root` is a canonical Plutus Value. */
export const isCanonicalValueData = (
  store: MidgardCekSemanticStore,
  root: Bytes,
): boolean => {
  const outer = store.node(root);
  if (outer.kind !== "map") return false;
  let prevPol: Buffer | null = null;
  let pAt: Uint8Array = outer.entriesRoot;
  for (let i = 0n; i < outer.entriesCount; i += 1n) {
    const pLink = store.pairLink(pAt);
    const pKey = store.node(pLink.key);
    const inner = store.node(pLink.value);
    if (pKey.kind !== "bytes" || pKey.bytesLength > BigInt(MAX_VALUE_KEY_BYTES))
      return false;
    const pol = store.blob(pKey.bytesRoot);
    if (prevPol !== null && compareBytesLex(prevPol, pol) >= 0) return false;
    prevPol = pol;
    if (inner.kind !== "map" || inner.entriesCount === 0n) return false;
    let prevTok: Buffer | null = null;
    let tAt: Uint8Array = inner.entriesRoot;
    for (let j = 0n; j < inner.entriesCount; j += 1n) {
      const tLink = store.pairLink(tAt);
      const tKey = store.node(tLink.key);
      const qNode = store.node(tLink.value);
      if (
        tKey.kind !== "bytes" ||
        tKey.bytesLength > BigInt(MAX_VALUE_KEY_BYTES) ||
        qNode.kind !== "integer"
      )
        return false;
      const tok = store.blob(tKey.bytesRoot);
      if (prevTok !== null && compareBytesLex(prevTok, tok) >= 0) return false;
      prevTok = tok;
      const qty = store.integer(tLink.value);
      if (qty === 0n || !inQtyBound(qty)) return false;
      tAt = tLink.tail;
    }
    pAt = pLink.tail;
  }
  return true;
};

/** Drains the `MidgardCekValCountV1` worklist stack to `EMPTY_VAL_COUNT_STACK`. */
export const drainValCountStack = (
  store: MidgardCekSemanticStore,
  stack: CountStackItem[],
  initialStackRoot: Buffer,
  initialNodeCount: bigint,
  mkState: (nodeCount: bigint, stackRoot: Buffer) => Data,
  records: { step: Data; state: Data }[],
): bigint => {
  let stackRoot = initialStackRoot;
  let nodeCount = initialNodeCount;
  while (stack.length > 0) {
    const item = stack.pop()!;
    stackRoot = item.tailRoot;
    if (item.kind === "node") {
      const node = store.node(item.root);
      const opts = topChildrenOpts(store, node);
      nodeCount += 1n;
      stackRoot = pushNodeChildrenToStack(store, node, stack, stackRoot);
      records.push({
        step: new Constr(2, [
          item.frame,
          hex(item.tailRoot),
          dataNodeData(node) as Data,
          opts.listOpt,
          opts.pairOpt,
        ]),
        state: mkState(nodeCount, stackRoot),
      });
    } else if (item.kind === "pair") {
      const { link, next } = peelPairCursor(store, item.cursor);
      if (next.len > 0n) {
        const pf = new Constr(1, [pairCursorData(next)]);
        stack.push({
          kind: "pair",
          cursor: next,
          frame: pf,
          tailRoot: stackRoot,
        });
        stackRoot = pushValCountFrame(pf, stackRoot);
      }
      const vf = new Constr(0, [
        new Constr(0, [
          hex(link.value),
          link.valueCborLength,
          link.valueMemory,
        ]),
      ]);
      stack.push({
        kind: "node",
        root: link.value,
        cborLength: link.valueCborLength,
        memory: link.valueMemory,
        frame: vf,
        tailRoot: stackRoot,
      });
      stackRoot = pushValCountFrame(vf, stackRoot);
      const kf = new Constr(0, [
        new Constr(0, [hex(link.key), link.keyCborLength, link.keyMemory]),
      ]);
      stack.push({
        kind: "node",
        root: link.key,
        cborLength: link.keyCborLength,
        memory: link.keyMemory,
        frame: kf,
        tailRoot: stackRoot,
      });
      stackRoot = pushValCountFrame(kf, stackRoot);
      records.push({
        step: new Constr(2, [
          item.frame,
          hex(item.tailRoot),
          dataPairNodeData(link) as Data,
          NONE,
          NONE,
        ]),
        state: mkState(nodeCount, stackRoot),
      });
    } else {
      const { link, next } = peelListCursor(store, item.cursor);
      if (next.len > 0n) {
        const lf = new Constr(2, [listCursorData(next)]);
        stack.push({
          kind: "list",
          cursor: next,
          frame: lf,
          tailRoot: stackRoot,
        });
        stackRoot = pushValCountFrame(lf, stackRoot);
      }
      const hf = new Constr(0, [
        new Constr(0, [hex(link.head), link.headCborLength, link.headMemory]),
      ]);
      stack.push({
        kind: "node",
        root: link.head,
        cborLength: link.headCborLength,
        memory: link.headMemory,
        frame: hf,
        tailRoot: stackRoot,
      });
      stackRoot = pushValCountFrame(hf, stackRoot);
      records.push({
        step: new Constr(2, [
          item.frame,
          hex(item.tailRoot),
          dataListNodeData(link) as Data,
          NONE,
          NONE,
        ]),
        state: mkState(nodeCount, stackRoot),
      });
    }
  }
  return nodeCount;
};
