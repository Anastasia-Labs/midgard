/**
 * Shared 6c Merkle-stack memory fold engine (`MidgardCekMemStackV1`) used by
 * `cek-semantic-memory-loop.ts` and `cek-pv11-seq-loop.ts`.
 *
 * Mirrors `Midgard.Lib.Cek.Staged.SemanticMemory` (`pdirectNodeMem`,
 * `ptrySummaryMemFromLink`, `pfoldMemSteps`) byte-for-byte.
 */
import {
  type MidgardCekDataListNode,
  type MidgardCekDataNode,
  type MidgardCekDataPairNode,
} from "@al-ft/midgard-core";
import { lucidDataToCborIterative } from "@al-ft/midgard-core/plutus-data-lucid-iterative";
import { Constr, type Data } from "@lucid-evolution/lucid";

import { sameBytes } from "./bytes.js";
import {
  dataListNodeData,
  dataNodeData,
  dataPairNodeData,
} from "./cek-data.data-node-data.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import type { DataSummary } from "./cek-machine.verify-case-select.js";
import { blake2b256 } from "./script-decode.step-data.js";

/** One deterministic hop of a resumable multi-hop CEK core loop (CBOR hex). */
export type MidgardCekPlannedLoopHop = Readonly<{
  end: number;
  stateCbor: string | null;
  hopCbor: string;
}>;

export const plannedLoopHop = (
  end: number,
  hop: Data,
  state: Data | null,
): MidgardCekPlannedLoopHop => ({
  end,
  stateCbor:
    state === null ? null : lucidDataToCborIterative(state).toString("hex"),
  hopCbor: lucidDataToCborIterative(hop).toString("hex"),
});

const MEM_STACK_DOMAIN = Buffer.from("MidgardCekMemStackV1", "ascii");
export const EMPTY_MEM_STACK_ROOT = blake2b256(
  Buffer.concat([MEM_STACK_DOMAIN, Buffer.from([0x80])]),
);
export const MAX_MEM_STEPS_PER_HOP = 16;

const PAIR_DATA_DATA_TC = Buffer.from("9f060808ff", "hex");
const PAIR_INT_LIST_DATA_TC = Buffer.from("9f06000508ff", "hex");
const LIST_PAIR_DATA_DATA_TC = Buffer.from("9f05060808ff", "hex");
const VALUE_TC = Buffer.from("9f0dff", "hex");

const hex = (b: Uint8Array): string => Buffer.from(b).toString("hex");

const cborUint = (n: bigint): Buffer => {
  if (n < 0n) throw new Error("cborUint requires non-negative bigint");
  if (n < 24n) return Buffer.from([Number(n)]);
  if (n <= 0xffn) return Buffer.from([0x18, Number(n)]);
  if (n <= 0xffffn) {
    const out = Buffer.alloc(3);
    out[0] = 0x19;
    out.writeUInt16BE(Number(n), 1);
    return out;
  }
  if (n <= 0xffff_ffffn) {
    const out = Buffer.alloc(5);
    out[0] = 0x1a;
    out.writeUInt32BE(Number(n), 1);
    return out;
  }
  const out = Buffer.alloc(9);
  out[0] = 0x1b;
  out.writeBigUInt64BE(n, 1);
  return out;
};

const cborShortBytes = (bs: Uint8Array): Buffer => {
  if (bs.length > 64) throw new Error("typeCbor exceeds 64 bytes");
  return bs.length < 24
    ? Buffer.concat([Buffer.from([0x40 + bs.length]), bs])
    : Buffer.concat([Buffer.from([0x58, bs.length]), bs]);
};

export const hashMemStackNode = (
  frameKind: 0 | 1 | 2,
  typeCbor: Uint8Array,
  nodeOrSeqRoot: Uint8Array,
  remLen: bigint,
  tailRoot: Uint8Array,
): Buffer =>
  blake2b256(
    Buffer.concat([
      MEM_STACK_DOMAIN,
      Buffer.from([0x85]),
      cborUint(BigInt(frameKind)),
      cborShortBytes(typeCbor),
      Buffer.from([0x58, 0x20]),
      nodeOrSeqRoot,
      cborUint(remLen),
      Buffer.from([0x58, 0x20]),
      tailRoot,
    ]),
  );

export const listElemTypeCbor = (tc: Uint8Array): Buffer =>
  Buffer.concat([Buffer.from([0x9f]), tc.subarray(2)]);

export const pairSplitTypeCbor = (
  tc: Uint8Array,
): readonly [Buffer, Buffer] => {
  let i = 2;
  let need = 1;
  while (need > 0) {
    const b = tc[i]!;
    need = b === 6 ? need + 1 : b === 5 || b === 12 ? need : need - 1;
    i += 1;
  }
  return [
    Buffer.concat([
      Buffer.from([0x9f]),
      tc.subarray(2, i),
      Buffer.from([0xff]),
    ]),
    Buffer.concat([Buffer.from([0x9f]), tc.subarray(i)]),
  ];
};

/** Mirrors `ptrySummaryMemFromLink` (`SemanticMemory.hs:199-224`). */
export const trySummaryMemFromLink = (
  tc: Uint8Array,
  headMem: bigint,
): bigint => {
  switch (tc[1]) {
    case 0:
    case 1:
      return headMem >= 5n ? headMem - 4n : -1n;
    case 3:
    case 4:
      return 1n;
    case 6:
      if (sameBytes(tc, PAIR_DATA_DATA_TC))
        return headMem >= 12n ? headMem - 4n : -1n;
      if (sameBytes(tc, PAIR_INT_LIST_DATA_TC))
        return headMem >= 13n ? headMem - 12n : -1n;
      return -1n;
    case 8:
      return headMem >= 4n ? headMem : -1n;
    case 9:
      return 18n;
    case 10:
      return 36n;
    case 11:
      return 72n;
    default:
      return -1n;
  }
};

/** Mirrors `pdirectNodeMem` (`SemanticMemory.hs:230-321`). */
export const directNodeMem = (
  tc: Uint8Array,
  node: MidgardCekDataNode,
): bigint => {
  switch (tc[1]) {
    case 0:
      return node.kind === "integer" ? node.memory - 4n : -1n;
    case 1:
      return node.kind === "bytes" ? node.memory - 4n : -1n;
    case 2:
      return node.kind === "bytes" ? node.bytesLength / 4n : -1n;
    case 3:
    case 4:
      return node.kind === "constrSmall" ? 1n : -1n;
    case 5: {
      if (node.kind !== "list") return -1n;
      if (node.itemsCount === 0n) return 0n;
      const cnt = node.itemsCount;
      switch (tc[2]) {
        case 0:
        case 1:
          return node.memory - 4n - cnt * 4n;
        case 3:
        case 4:
          return cnt;
        case 6:
          return sameBytes(tc, LIST_PAIR_DATA_DATA_TC)
            ? node.memory - 4n - cnt * 4n
            : -1n;
        case 8:
          return node.memory - 4n;
        case 9:
          return cnt * 18n;
        case 10:
          return cnt * 36n;
        case 11:
          return cnt * 72n;
        default:
          return -1n;
      }
    }
    case 6: {
      if (
        node.kind !== "constrSmall" ||
        node.constructor !== 0n ||
        node.fieldsCount !== 2n
      )
        return -1n;
      if (sameBytes(tc, PAIR_DATA_DATA_TC)) return node.memory - 4n;
      if (sameBytes(tc, PAIR_INT_LIST_DATA_TC)) return node.memory - 12n;
      return -1n;
    }
    case 8:
      return node.memory;
    case 9:
      return node.kind === "bytes" && node.bytesLength === 48n ? 18n : -1n;
    case 10:
      return node.kind === "bytes" && node.bytesLength === 96n ? 36n : -1n;
    case 11:
      return 72n;
    case 12:
      return node.kind === "list" ? node.itemsCount : -1n;
    case 13:
      return node.kind === "map" && node.entriesCount === 0n ? 0n : -1n;
    default:
      return -1n;
  }
};

export type MemStackFrame = Readonly<{
  kind: 0 | 1 | 2;
  typeCbor: Buffer;
  root: Buffer;
  remLen: bigint;
  tailRoot: Buffer;
}>;

const frameData = (f: MemStackFrame): Data =>
  new Constr(0, [
    BigInt(f.kind),
    hex(f.typeCbor),
    hex(f.root),
    f.remLen,
    hex(f.tailRoot),
  ]);

const frameHash = (f: MemStackFrame): Buffer =>
  hashMemStackNode(f.kind, f.typeCbor, f.root, f.remLen, f.tailRoot);

export const summaryData = (s: DataSummary): Data =>
  new Constr(0, [hex(s.root), s.cborLength, s.memory]);

export type MemFoldBatch = Readonly<{
  ops: readonly Data[];
  steps: number;
  stackRoot: Buffer;
  stackDepth: number;
  accMem: bigint;
}>;

/**
 * Plans bounded-work (`1..16` steps/hop) `MemOpV1` batches folding a single
 * `(typeCbor, root)` node down to `stackDepth === 0`, matching `pfoldMemSteps`.
 */
export const planMemFoldBatches = (
  store: MidgardCekSemanticStore,
  typeCbor: Uint8Array,
  nodeRoot: Uint8Array,
  maxSteps = MAX_MEM_STEPS_PER_HOP,
): readonly MemFoldBatch[] => {
  const stack: MemStackFrame[] = [
    {
      kind: 0,
      typeCbor: Buffer.from(typeCbor),
      root: Buffer.from(nodeRoot),
      remLen: 0n,
      tailRoot: EMPTY_MEM_STACK_ROOT,
    },
  ];
  let accMem = 0n;
  const batches: MemFoldBatch[] = [];

  while (stack.length > 0) {
    const ops: Data[] = [];
    let steps = 0;

    while (stack.length > 0 && steps < maxSteps) {
      const top = stack.pop()!;
      const budget = maxSteps - steps;

      if (top.kind === 0) {
        const node = store.node(top.root);
        const dm = directNodeMem(top.typeCbor, node);
        if (dm >= 0n) {
          ops.push(
            new Constr(0, [frameData(top), dataNodeData(node) as Data, []]),
          );
          accMem += dm;
          steps += 1;
        } else if (top.typeCbor[1] === 5 && node.kind === "list") {
          ops.push(
            new Constr(0, [frameData(top), dataNodeData(node) as Data, []]),
          );
          stack.push({
            kind: 1,
            typeCbor: listElemTypeCbor(top.typeCbor),
            root: Buffer.from(node.itemsRoot),
            remLen: node.itemsCount,
            tailRoot: top.tailRoot,
          });
          steps += 1;
        } else if (top.typeCbor[1] === 6 && node.kind === "constrSmall") {
          const link1 = store.link(node.fieldsRoot);
          const link2 = store.link(link1.tail);
          const [tc1, tc2] = pairSplitTypeCbor(top.typeCbor);
          ops.push(
            new Constr(0, [
              frameData(top),
              dataNodeData(node) as Data,
              [
                dataListNodeData(link1) as Data,
                dataListNodeData(link2) as Data,
              ],
            ]),
          );
          const f2: MemStackFrame = {
            kind: 0,
            typeCbor: tc2,
            root: Buffer.from(link2.head),
            remLen: 0n,
            tailRoot: top.tailRoot,
          };
          const f1: MemStackFrame = {
            kind: 0,
            typeCbor: tc1,
            root: Buffer.from(link1.head),
            remLen: 0n,
            tailRoot: frameHash(f2),
          };
          stack.push(f2, f1);
          steps += 1;
        } else if (top.typeCbor[1] === 13 && node.kind === "map") {
          ops.push(
            new Constr(0, [frameData(top), dataNodeData(node) as Data, []]),
          );
          stack.push({
            kind: 2,
            typeCbor: VALUE_TC,
            root: Buffer.from(node.entriesRoot),
            remLen: node.entriesCount,
            tailRoot: top.tailRoot,
          });
          steps += 1;
        } else {
          throw new Error("semanticMemoryLoop: unexpected non-direct node");
        }
      } else if (top.kind === 1) {
        const take = Math.min(budget, Number(top.remLen));
        const firstLink = store.link(top.root);
        const firstHead = store.node(firstLink.head);
        let inlineOk = directNodeMem(top.typeCbor, firstHead) >= 0n;
        const links: MidgardCekDataListNode[] = [];
        const heads: MidgardCekDataNode[] = [];
        let curRoot: Uint8Array = top.root;
        let curRem = top.remLen;
        for (let i = 0; i < take; i += 1) {
          const lnk = store.link(curRoot);
          const hd = store.node(lnk.head);
          const dm = directNodeMem(top.typeCbor, hd);
          if (inlineOk && dm < 0n) {
            if (i > 0) break;
            inlineOk = false;
          }
          links.push(lnk);
          if (inlineOk) {
            heads.push(hd);
            accMem += dm;
          }
          curRoot = lnk.tail;
          curRem -= 1n;
        }
        ops.push(
          new Constr(1, [
            frameData(top),
            links.map((l) => dataListNodeData(l) as Data),
            inlineOk ? heads.map((h) => dataNodeData(h) as Data) : [],
          ]),
        );
        if (curRem > 0n) {
          stack.push({
            kind: 1,
            typeCbor: top.typeCbor,
            root: Buffer.from(curRoot),
            remLen: curRem,
            tailRoot: top.tailRoot,
          });
        }
        if (!inlineOk) {
          let belowRoot = curRem > 0n ? frameHash(stack.at(-1)!) : top.tailRoot;
          for (let i = links.length - 1; i >= 0; i -= 1) {
            const f: MemStackFrame = {
              kind: 0,
              typeCbor: top.typeCbor,
              root: Buffer.from(links[i]!.head),
              remLen: 0n,
              tailRoot: belowRoot,
            };
            stack.push(f);
            belowRoot = frameHash(f);
          }
        }
        steps += links.length;
      } else {
        const take = Math.min(budget, Number(top.remLen));
        const pairLinks: MidgardCekDataPairNode[] = [];
        const innerMaps: MidgardCekDataNode[] = [];
        let curRoot: Uint8Array = top.root;
        let curRem = top.remLen;
        for (let i = 0; i < take; i += 1) {
          const pl = store.pairLink(curRoot);
          const inner = store.node(pl.value);
          if (inner.kind !== "map") {
            throw new Error("semanticMemoryLoop: Value inner entry is not map");
          }
          pairLinks.push(pl);
          innerMaps.push(inner);
          accMem += inner.entriesCount;
          curRoot = pl.tail;
          curRem -= 1n;
        }
        ops.push(
          new Constr(2, [
            frameData(top),
            pairLinks.map((p) => dataPairNodeData(p) as Data),
            innerMaps.map((m) => dataNodeData(m) as Data),
          ]),
        );
        if (curRem > 0n) {
          stack.push({
            kind: 2,
            typeCbor: VALUE_TC,
            root: Buffer.from(curRoot),
            remLen: curRem,
            tailRoot: top.tailRoot,
          });
        }
        steps += pairLinks.length;
      }
    }

    batches.push({
      ops,
      steps,
      stackRoot:
        stack.length === 0 ? EMPTY_MEM_STACK_ROOT : frameHash(stack.at(-1)!),
      stackDepth: stack.length,
      accMem,
    });
  }

  return batches;
};
