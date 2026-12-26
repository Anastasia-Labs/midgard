/**
 * Off-chain planner for `cek_core_staged_pv11_seq_loop` (slot 14 / failure
 * slot 4): `dropList` (88) and `indexArray` (91) over compacted or oversized
 * lists/arrays, including O(1) short-circuits, huge-int left-spine proofs,
 * embedded 6c memory sub-folds for nested element types, and 1-hop O(1)
 * `indexArray` out-of-bounds failures.
 *
 * Mirrors `Midgard.Lib.Cek.Staged.Pv11Seq` byte-for-byte.
 */
import {
  MIDGARD_CEK_EMPTY_DATA_LIST_ROOT,
  type MidgardCekDataListNode,
  type MidgardCekDataNode,
  midgardCekFlatRoot,
} from "@al-ft/midgard-core";
import { Constr, type Data } from "@lucid-evolution/lucid";

import type { Bytes } from "./cek-builtin.argument-kinds.js";
import {
  type MidgardCekDirectValueWitness,
  semanticizeMidgardCekDirectConstant,
} from "./cek-builtin.js";
import { encodeMidgardCekConstantTypeCbor } from "./cek-constant.js";
import {
  computeMidgardCekBuiltinBudget,
  type MidgardCekBuiltinBudget,
} from "./cek-cost.js";
import { dataListNodeData, dataNodeData } from "./cek-data.data-node-data.js";
import {
  buildMidgardCekDataListNode,
  encodeMidgardCekDataTreeInteger,
} from "./cek-data-tree.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import {
  directNodeMem,
  EMPTY_MEM_STACK_ROOT,
  hashMemStackNode,
  listElemTypeCbor,
  type MidgardCekPlannedLoopHop,
  planMemFoldBatches,
  plannedLoopHop,
  summaryData,
  trySummaryMemFromLink,
} from "./cek-semantic-memory-fold.js";

const MAX_LINKS_FAST = 32;
const MAX_LINKS_NODES = 16;
const MAX_SIGNED_64 = 9_223_372_036_854_775_807n;
const MIN_SIGNED_64 = -MAX_SIGNED_64 - 1n;
const INDEX_ARRAY_BUDGET: MidgardCekBuiltinBudget = Object.freeze({
  cpu: 232_010n,
  memory: 32n,
});
const ZERO_BUDGET: MidgardCekBuiltinBudget = Object.freeze({
  cpu: 0n,
  memory: 0n,
});
const NONE: Data = new Constr(1, []);
const some = (d: Data): Data => new Constr(0, [d]);
const hex = (b: Uint8Array): string => Buffer.from(b).toString("hex");
const hashSeedNode = (elemTc: Uint8Array, nodeRoot: Uint8Array): Buffer =>
  hashMemStackNode(0, elemTc, nodeRoot, 0n, EMPTY_MEM_STACK_ROOT);
const literalCostSize = (n: bigint): bigint => {
  const mag = n < 0n ? -n : n;
  return mag > MAX_SIGNED_64 ? MAX_SIGNED_64 : mag;
};

type WalkCursor = {
  root: Uint8Array;
  len: bigint;
  cbor: bigint;
  mem: bigint;
  rem: bigint;
  dropped: bigint;
};

const mkWalkState = (
  w: WalkCursor,
  costSize: bigint,
  elemTc: Uint8Array,
  subOpt: Data,
): Data =>
  new Constr(0, [
    hex(w.root),
    w.len,
    w.cbor,
    w.mem,
    w.rem,
    w.dropped,
    costSize,
    hex(elemTc),
    subOpt,
  ]);

const mkSubMemOpt = (
  targetSumOpt: Data,
  sRoot: Uint8Array,
  sDepth: number,
  sAcc: bigint,
): Data =>
  some(new Constr(0, [targetSumOpt, hex(sRoot), BigInt(sDepth), sAcc]));

const advanceWalk = (w: WalkCursor, lnk: MidgardCekDataListNode): void => {
  w.root = lnk.tail;
  w.len -= 1n;
  w.cbor -= lnk.headCborLength;
  w.mem -= lnk.headMemory;
  w.rem -= 1n;
};

const buildStartData = (
  isDrop: boolean,
  srcNode: MidgardCekDataNode,
  firstLinkOpt: Data,
  intNode: MidgardCekDataNode,
  rawIntCbor: Uint8Array,
): Data => {
  if (isDrop && rawIntCbor.length > 9_215) {
    const chunk0 = rawIntCbor.subarray(0, 4_095);
    const rightSibs: string[] = [];
    for (let w = 4_095; w < rawIntCbor.length; w *= 2) {
      rightSibs.push(
        hex(
          midgardCekFlatRoot(
            rawIntCbor.subarray(w, Math.min(2 * w, rawIntCbor.length)),
          ),
        ),
      );
    }
    return some(
      new Constr(1, [
        dataNodeData(srcNode) as Data,
        firstLinkOpt,
        dataNodeData(intNode) as Data,
        hex(chunk0),
        rightSibs,
      ]),
    );
  }
  return some(
    new Constr(0, [
      dataNodeData(srcNode) as Data,
      firstLinkOpt,
      dataNodeData(intNode) as Data,
      hex(rawIntCbor),
    ]),
  );
};

export type Pv11SeqLoopExecution =
  | {
      readonly kind: "success";
      readonly arguments: readonly MidgardCekDirectValueWitness[];
      readonly result: MidgardCekDirectValueWitness;
      readonly root: Bytes;
      readonly budget: MidgardCekBuiltinBudget;
      readonly hops: readonly MidgardCekPlannedLoopHop[];
    }
  | {
      readonly kind: "failure";
      readonly arguments: readonly MidgardCekDirectValueWitness[];
      readonly budget: MidgardCekBuiltinBudget;
      readonly hops: readonly MidgardCekPlannedLoopHop[];
    };

/** Executes `dropList` (88) or `indexArray` (91) and plans its `stagedPv11SeqLoop` hops. */
export const executeMidgardCekPv11SeqLoop = (
  store: MidgardCekSemanticStore,
  tag: 88n | 91n,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
): Pv11SeqLoopExecution => {
  const isDrop = tag === 88n;
  const srcInfo = store.constant(
    roots[isDrop ? 1 : 0]!,
    arguments_[isDrop ? 1 : 0]!,
  );
  const intInfo = store.constant(
    roots[isDrop ? 0 : 1]!,
    arguments_[isDrop ? 0 : 1]!,
  );
  const srcNode = store.node(srcInfo.dataRoot);
  const intNode = store.node(intInfo.dataRoot);
  if (
    srcNode.kind !== "list" ||
    intNode.kind !== "integer" ||
    (isDrop ? srcInfo.type.kind !== "list" : srcInfo.type.kind !== "array")
  ) {
    throw new Error("Pv11Seq loop requires list/array and integer arguments");
  }
  const n = store.integer(intInfo.dataRoot);
  const itemsCount = srcNode.itemsCount;
  const firstLink = itemsCount > 0n ? store.link(srcNode.itemsRoot) : null;
  const firstLinkOpt =
    firstLink === null ? NONE : some(dataListNodeData(firstLink) as Data);
  const elemTc = listElemTypeCbor(
    encodeMidgardCekConstantTypeCbor(srcInfo.type),
  );

  if (!isDrop && (n < 0n || n >= itemsCount)) {
    const idxArg = arguments_[1]!;
    const charged = n >= MIN_SIGNED_64 && n <= MAX_SIGNED_64;
    const idxNodeOpt =
      idxArg.kind === "constant" ? NONE : some(dataNodeData(intNode) as Data);
    const rawIdxHex =
      idxArg.kind === "constant" || intNode.memory >= 6n
        ? ""
        : hex(encodeMidgardCekDataTreeInteger(n));
    return {
      kind: "failure",
      arguments: [semanticizeMidgardCekDirectConstant(arguments_[0]!), idxArg],
      budget: charged ? INDEX_ARRAY_BUDGET : ZERO_BUDGET,
      hops: [
        plannedLoopHop(
          1,
          new Constr(0, [
            dataNodeData(srcNode) as Data,
            firstLinkOpt,
            idxNodeOpt,
            rawIdxHex,
          ]),
          null,
        ),
      ],
    };
  }

  const compactedArgs = arguments_.map(semanticizeMidgardCekDirectConstant);
  const startData = buildStartData(
    isDrop,
    srcNode,
    firstLinkOpt,
    intNode,
    encodeMidgardCekDataTreeInteger(n),
  );

  if (isDrop && (n <= 0n || n >= itemsCount)) {
    const cs = literalCostSize(n);
    const resultDataRoot =
      n <= 0n
        ? srcInfo.dataRoot
        : store.addDataNode(
            buildMidgardCekDataListNode(
              store.items(MIDGARD_CEK_EMPTY_DATA_LIST_ROOT, 0n),
            ),
          );
    const added = store.addConstant(srcInfo.type, resultDataRoot);
    return {
      kind: "success",
      arguments: compactedArgs,
      result: semanticizeMidgardCekDirectConstant(added.result),
      root: added.root,
      budget: computeMidgardCekBuiltinBudget(88, [cs, 0n]),
      hops: [
        plannedLoopHop(
          1,
          new Constr(0, [startData, new Constr(0, [[], []])]),
          null,
        ),
      ],
    };
  }

  const w: WalkCursor = {
    root: srcNode.itemsRoot,
    len: itemsCount,
    cbor: firstLink!.payloadCborLength,
    mem: firstLink!.memory,
    rem: isDrop ? n : n + 1n,
    dropped: 0n,
  };
  const costSize = isDrop ? literalCostSize(n) : 0n;
  const hops: MidgardCekPlannedLoopHop[] = [];
  let cursor = 0;

  const pushSubFoldHops = (
    targetRoot: Uint8Array,
    targetSumOpt: Data,
  ): bigint => {
    const batches = planMemFoldBatches(store, elemTc, targetRoot);
    for (let i = 0; i < batches.length; i += 1) {
      const b = batches[i]!;
      cursor += b.steps;
      const doneSub = i === batches.length - 1;
      const doneAll = doneSub && (!isDrop || w.rem === 0n);
      const nextW =
        doneSub && isDrop ? { ...w, dropped: w.dropped + b.accMem } : w;
      hops.push(
        plannedLoopHop(
          cursor,
          new Constr(0, [NONE, new Constr(1, [[...b.ops]])]),
          doneAll
            ? null
            : doneSub
              ? mkWalkState(nextW, costSize, elemTc, NONE)
              : mkWalkState(
                  w,
                  costSize,
                  elemTc,
                  mkSubMemOpt(
                    targetSumOpt,
                    b.stackRoot,
                    b.stackDepth,
                    b.accMem,
                  ),
                ),
        ),
      );
    }
    return batches.at(-1)!.accMem;
  };

  if (isDrop) {
    while (w.rem > 0n) {
      const startOpt = hops.length === 0 ? startData : NONE;
      const first = store.link(w.root);
      if (trySummaryMemFromLink(elemTc, first.headMemory) >= 0n) {
        const take = Math.min(MAX_LINKS_FAST, Number(w.rem));
        const links: MidgardCekDataListNode[] = [];
        for (let i = 0; i < take; i += 1) {
          const lnk = store.link(w.root);
          links.push(lnk);
          w.dropped += trySummaryMemFromLink(elemTc, lnk.headMemory);
          advanceWalk(w, lnk);
        }
        cursor += links.length;
        hops.push(
          plannedLoopHop(
            cursor,
            new Constr(0, [
              startOpt,
              new Constr(0, [
                links.map((l) => dataListNodeData(l) as Data),
                [],
              ]),
            ]),
            w.rem === 0n ? null : mkWalkState(w, costSize, elemTc, NONE),
          ),
        );
      } else if (directNodeMem(elemTc, store.node(first.head)) >= 0n) {
        const take = Math.min(MAX_LINKS_NODES, Number(w.rem));
        const links: MidgardCekDataListNode[] = [];
        const heads: MidgardCekDataNode[] = [];
        for (let i = 0; i < take; i += 1) {
          const lnk = store.link(w.root);
          const hd = store.node(lnk.head);
          const dm = directNodeMem(elemTc, hd);
          if (dm < 0n) break;
          links.push(lnk);
          heads.push(hd);
          w.dropped += dm;
          advanceWalk(w, lnk);
        }
        cursor += links.length;
        hops.push(
          plannedLoopHop(
            cursor,
            new Constr(0, [
              startOpt,
              new Constr(0, [
                links.map((l) => dataListNodeData(l) as Data),
                heads.map((h) => dataNodeData(h) as Data),
              ]),
            ]),
            w.rem === 0n ? null : mkWalkState(w, costSize, elemTc, NONE),
          ),
        );
      } else {
        const headRoot = first.head;
        advanceWalk(w, first);
        cursor += 1;
        hops.push(
          plannedLoopHop(
            cursor,
            new Constr(0, [
              startOpt,
              new Constr(0, [[dataListNodeData(first) as Data], []]),
            ]),
            mkWalkState(
              w,
              costSize,
              elemTc,
              mkSubMemOpt(NONE, hashSeedNode(elemTc, headRoot), 1, 0n),
            ),
          ),
        );
        w.dropped += pushSubFoldHops(headRoot, NONE);
      }
    }
    const resRoot = store.addDataNode(
      buildMidgardCekDataListNode(store.items(w.root, w.len)),
    );
    const added = store.addConstant(srcInfo.type, resRoot);
    return {
      kind: "success",
      arguments: compactedArgs,
      result: semanticizeMidgardCekDirectConstant(added.result),
      root: added.root,
      budget: computeMidgardCekBuiltinBudget(88, [costSize, 0n]),
      hops,
    };
  }

  let targetLink!: MidgardCekDataListNode;
  while (w.rem > 0n) {
    const startOpt = hops.length === 0 ? startData : NONE;
    const take = Math.min(MAX_LINKS_FAST, Number(w.rem));
    const links: MidgardCekDataListNode[] = [];
    for (let i = 0; i < take; i += 1) {
      const lnk = store.link(w.root);
      links.push(lnk);
      targetLink = lnk;
      advanceWalk(w, lnk);
    }
    cursor += links.length;
    const linksData = links.map((l) => dataListNodeData(l) as Data);
    if (w.rem > 0n) {
      hops.push(
        plannedLoopHop(
          cursor,
          new Constr(0, [startOpt, new Constr(0, [linksData, []])]),
          mkWalkState(w, 0n, elemTc, NONE),
        ),
      );
    } else if (trySummaryMemFromLink(elemTc, targetLink.headMemory) >= 0n) {
      hops.push(
        plannedLoopHop(
          cursor,
          new Constr(0, [startOpt, new Constr(0, [linksData, []])]),
          null,
        ),
      );
    } else {
      const targetNode = store.node(targetLink.head);
      if (directNodeMem(elemTc, targetNode) >= 0n) {
        hops.push(
          plannedLoopHop(
            cursor,
            new Constr(0, [
              startOpt,
              new Constr(0, [linksData, [dataNodeData(targetNode) as Data]]),
            ]),
            null,
          ),
        );
      } else {
        const elemSum = summaryData({
          root: targetLink.head,
          cborLength: targetLink.headCborLength,
          memory: targetLink.headMemory,
        });
        hops.push(
          plannedLoopHop(
            cursor,
            new Constr(0, [startOpt, new Constr(0, [linksData, []])]),
            mkWalkState(
              w,
              0n,
              elemTc,
              mkSubMemOpt(
                some(elemSum),
                hashSeedNode(elemTc, targetLink.head),
                1,
                0n,
              ),
            ),
          ),
        );
        pushSubFoldHops(targetLink.head, some(elemSum));
      }
    }
  }

  if (srcInfo.type.kind !== "array") {
    throw new Error("indexArray requires array source type");
  }
  const added = store.addConstant(srcInfo.type.element, targetLink.head);
  return {
    kind: "success",
    arguments: compactedArgs,
    result: semanticizeMidgardCekDirectConstant(added.result),
    root: added.root,
    budget: INDEX_ARRAY_BUDGET,
    hops,
  };
};
