/**
 * Off-chain planner for Mode 3 of `cek_core_staged_pv11_value_map_loop`
 * (slot 17 / failure slot 6): `unValueData` (99) — both canonical success walk
 * and non-canonical failure walk with exact `MidgardCekValCountV1` worklist.
 *
 * Mirrors `Midgard.Lib.Cek.Staged.Pv11Value` (`prunUnValueData`) byte-for-byte.
 */
import { Constr, type Data } from "@lucid-evolution/lucid";

import type { Bytes } from "./cek-builtin.argument-kinds.js";
import {
  type MidgardCekDirectValueWitness,
  semanticizeMidgardCekDirectConstant,
} from "./cek-builtin.js";
import { computeMidgardCekBuiltinBudget } from "./cek-cost.js";
import { dataNodeData, dataPairNodeData } from "./cek-data.data-node-data.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import {
  batchValueSteps,
  compareBytesLex,
  EMPTY_PAIR_CURSOR,
  EMPTY_VAL_COUNT_STACK,
  hex,
  inQtyBound,
  MAX_VALUE_KEY_BYTES,
  NONE,
  openMapCursor,
  type PairCursor,
  pairCursorData,
  peelPairCursor,
  type Pv11ValueLoopExecution,
  some,
  VALUE_TYPE,
} from "./cek-pv11-value-shared.js";
import {
  type CountStackItem,
  drainValCountStack,
  isCanonicalValueData,
  pushNodeChildrenToStack,
  topChildrenOpts,
} from "./cek-pv11-value-unvalue-count.js";

/** Executes `unValueData` (99) via `stagedPv11ValueMapLoop`. */
export const executeMidgardCekPv11UnValueLoop = (
  store: MidgardCekSemanticStore,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
): Pv11ValueLoopExecution => {
  const srcInfo = store.constant(roots[0]!, arguments_[0]!);
  const srcNode = store.node(srcInfo.dataRoot);
  const compactedArgs = arguments_.map(semanticizeMidgardCekDirectConstant);

  if (isCanonicalValueData(store, srcInfo.dataRoot)) {
    const { node: mapNode, cursor: initOutCur } = openMapCursor(
      store,
      srcInfo.dataRoot,
    );
    const polCnt = mapNode.entriesCount;
    const startData = new Constr(0, [polCnt, hex(mapNode.entriesRoot)]);
    const records: { step: Data; state: Data }[] = [];
    let outCur = initOutCur;
    let firstPol = 1n;
    let prevPolHex = "";
    let entCnt = 0n;

    while (outCur.len > 0n) {
      const { link: outPair, next: nextOut } = peelPairCursor(store, outCur);
      outCur = nextOut;
      const pKey = store.node(outPair.key);
      if (pKey.kind !== "bytes") throw new Error("expected policy bytes");
      const polHex = hex(store.blob(pKey.bytesRoot));
      const { node: innerNode, cursor: initIn } = openMapCursor(
        store,
        outPair.value,
      );
      let inCur = initIn;
      firstPol = 0n;
      prevPolHex = polHex;
      records.push({
        step: new Constr(0, [
          dataPairNodeData(outPair) as Data,
          polHex,
          innerNode.entriesCount,
          hex(innerNode.entriesRoot),
        ]),
        state: new Constr(0, [
          pairCursorData(outCur),
          firstPol,
          prevPolHex,
          polCnt,
          entCnt,
          some(new Constr(0, [pairCursorData(inCur), 1n, ""])),
        ]),
      });
      while (inCur.len > 0n) {
        const { link: inPair, next: nextIn } = peelPairCursor(store, inCur);
        inCur = nextIn;
        const tKey = store.node(inPair.key);
        if (tKey.kind !== "bytes") throw new Error("expected token bytes");
        const tokHex = hex(store.blob(tKey.bytesRoot));
        const qty = store.integer(inPair.value);
        entCnt += 1n;
        records.push({
          step: new Constr(1, [dataPairNodeData(inPair) as Data, tokHex, qty]),
          state: new Constr(0, [
            pairCursorData(outCur),
            firstPol,
            prevPolHex,
            polCnt,
            entCnt,
            inCur.len === 0n
              ? NONE
              : some(new Constr(0, [pairCursorData(inCur), 0n, tokHex])),
          ]),
        });
      }
    }
    const nodeCount = 1n + 2n * polCnt + 2n * entCnt;
    const budget = computeMidgardCekBuiltinBudget(99, [nodeCount]);
    const added = store.addConstant(VALUE_TYPE, srcInfo.dataRoot);
    return {
      kind: "success",
      arguments: compactedArgs,
      result: semanticizeMidgardCekDirectConstant(added.result),
      root: added.root,
      budget,
      hops: batchValueSteps(startData, records),
    };
  }

  const rootOpts = topChildrenOpts(store, srcNode);
  const startData = new Constr(0, [
    dataNodeData(srcNode) as Data,
    rootOpts.listOpt,
    rootOpts.pairOpt,
  ]);
  const records: { step: Data; state: Data }[] = [];
  const stack: CountStackItem[] = [];
  let stackRoot = EMPTY_VAL_COUNT_STACK;
  let outCur: PairCursor = EMPTY_PAIR_CURSOR;
  let firstPol = 1n;
  let prevPol: Buffer | null = null;
  let prevPolHex = "";
  let nodeCount = 1n;
  let badSeen = 0n;

  if (srcNode.kind === "map") {
    outCur = openMapCursor(store, srcInfo.dataRoot).cursor;
  } else {
    badSeen = 1n;
    stackRoot = pushNodeChildrenToStack(store, srcNode, stack, stackRoot);
  }

  const mkSt = (activeOpt: Data, nc = nodeCount, sr = stackRoot): Data =>
    new Constr(0, [
      pairCursorData(outCur),
      firstPol,
      prevPolHex,
      nc,
      badSeen,
      activeOpt,
      hex(sr),
    ]);

  while (outCur.len > 0n) {
    const { link: outPair, next: nextOut } = peelPairCursor(store, outCur);
    outCur = nextOut;
    const kNode = store.node(outPair.key);
    const vNode = store.node(outPair.value);
    const kOpts = topChildrenOpts(store, kNode);
    const vOpts = topChildrenOpts(store, vNode);
    let kBytesOpt = NONE;
    if (
      kNode.kind === "bytes" &&
      kNode.bytesLength <= BigInt(MAX_VALUE_KEY_BYTES)
    ) {
      const kb = store.blob(kNode.bytesRoot);
      kBytesOpt = some(hex(kb));
      if (
        firstPol === 0n &&
        prevPol !== null &&
        compareBytesLex(prevPol, kb) >= 0
      ) {
        badSeen = 1n;
      }
      firstPol = 0n;
      prevPol = kb;
      prevPolHex = hex(kb);
    } else {
      badSeen = 1n;
      stackRoot = pushNodeChildrenToStack(store, kNode, stack, stackRoot);
    }
    nodeCount += 2n;
    let activeInner: {
      cursor: PairCursor;
      firstTok: bigint;
      prevTok: Buffer | null;
      prevTokHex: string;
    } | null = null;
    if (vNode.kind === "map") {
      if (vNode.entriesCount === 0n) badSeen = 1n;
      else {
        activeInner = {
          cursor: openMapCursor(store, outPair.value).cursor,
          firstTok: 1n,
          prevTok: null,
          prevTokHex: "",
        };
      }
    } else {
      badSeen = 1n;
      stackRoot = pushNodeChildrenToStack(store, vNode, stack, stackRoot);
    }
    records.push({
      step: new Constr(0, [
        dataPairNodeData(outPair) as Data,
        dataNodeData(kNode) as Data,
        kOpts.listOpt,
        kOpts.pairOpt,
        kBytesOpt,
        dataNodeData(vNode) as Data,
        vOpts.listOpt,
        vOpts.pairOpt,
      ]),
      state: mkSt(
        activeInner === null
          ? NONE
          : some(new Constr(0, [pairCursorData(activeInner.cursor), 1n, ""])),
      ),
    });

    while (activeInner !== null && activeInner.cursor.len > 0n) {
      const { link: inPair, next: nextIn } = peelPairCursor(
        store,
        activeInner.cursor,
      );
      activeInner.cursor = nextIn;
      const tkNode = store.node(inPair.key);
      const qNode = store.node(inPair.value);
      const tkOpts = topChildrenOpts(store, tkNode);
      const qOpts = topChildrenOpts(store, qNode);
      let tkBytesOpt = NONE;
      if (
        tkNode.kind === "bytes" &&
        tkNode.bytesLength <= BigInt(MAX_VALUE_KEY_BYTES)
      ) {
        const tb = store.blob(tkNode.bytesRoot);
        tkBytesOpt = some(hex(tb));
        if (
          activeInner.firstTok === 0n &&
          activeInner.prevTok !== null &&
          compareBytesLex(activeInner.prevTok, tb) >= 0
        ) {
          badSeen = 1n;
        }
        activeInner.firstTok = 0n;
        activeInner.prevTok = tb;
        activeInner.prevTokHex = hex(tb);
      } else {
        badSeen = 1n;
        stackRoot = pushNodeChildrenToStack(store, tkNode, stack, stackRoot);
      }
      let qIntOpt = NONE;
      if (qNode.kind === "integer") {
        if (inPair.valueMemory >= 7n) badSeen = 1n;
        else {
          const q = store.integer(inPair.value);
          qIntOpt = some(q);
          if (q === 0n || !inQtyBound(q)) badSeen = 1n;
        }
      } else {
        badSeen = 1n;
        stackRoot = pushNodeChildrenToStack(store, qNode, stack, stackRoot);
      }
      nodeCount += 2n;
      records.push({
        step: new Constr(1, [
          dataPairNodeData(inPair) as Data,
          dataNodeData(tkNode) as Data,
          tkOpts.listOpt,
          tkOpts.pairOpt,
          tkBytesOpt,
          dataNodeData(qNode) as Data,
          qOpts.listOpt,
          qOpts.pairOpt,
          qIntOpt,
        ]),
        state: mkSt(
          activeInner.cursor.len === 0n
            ? NONE
            : some(
                new Constr(0, [
                  pairCursorData(activeInner.cursor),
                  activeInner.firstTok,
                  activeInner.prevTokHex,
                ]),
              ),
        ),
      });
    }
  }

  nodeCount = drainValCountStack(
    store,
    stack,
    stackRoot,
    nodeCount,
    (nc, sr) => mkSt(NONE, nc, sr),
    records,
  );
  return {
    kind: "failure",
    arguments: compactedArgs,
    budget: computeMidgardCekBuiltinBudget(99, [nodeCount]),
    hops: batchValueSteps(startData, records),
  };
};
