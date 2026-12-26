/**
 * Off-chain planner for Mode 2 of `cek_core_staged_pv11_value_map_loop`
 * (slot 17 / failure slot 6): `unionValue` (96) and `valueContains` (97).
 *
 * Mirrors `Midgard.Lib.Cek.Staged.Pv11Value` (`prunMerge` & `pmergeStep`)
 * byte-for-byte.
 */
import { MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT } from "@al-ft/midgard-core";
import { Constr, type Data } from "@lucid-evolution/lucid";

import type { Bytes } from "./cek-builtin.argument-kinds.js";
import {
  type MidgardCekDirectValueWitness,
  semanticizeMidgardCekDirectConstant,
} from "./cek-builtin.js";
import { computeMidgardCekBuiltinBudget } from "./cek-cost.js";
import { dataPairNodeData } from "./cek-data.data-node-data.js";
import { buildMidgardCekDataConstrNode } from "./cek-data-tree.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import {
  computeUnion,
  findNegativeQty,
  planUnionOverflowFailure,
  planValueContainsNegFailure,
} from "./cek-pv11-value-merge-fail.js";
import {
  batchValueSteps,
  BOOLEAN_TYPE,
  compareBytesLex,
  EMPTY_PAIR_CURSOR,
  hex,
  installCanonicalValue,
  NONE,
  openMapCursor,
  type PairCursor,
  pairCursorData,
  peelPairCursor,
  type Pv11ValueLoopExecution,
  readCanonicalValue,
  some,
  VALUE_TYPE,
  valueEntryCountOf,
} from "./cek-pv11-value-shared.js";

const peekCursorHead = (
  store: MidgardCekSemanticStore,
  cur: PairCursor,
): { readonly nodeOpt: Data; readonly keyHex: string } => {
  if (cur.len === 0n) return { nodeOpt: NONE, keyHex: "" };
  const lnk = store.pairLink(cur.root);
  const kNode = store.node(lnk.key);
  if (kNode.kind !== "bytes") throw new Error("expected bytes key");
  return {
    nodeOpt: some(dataPairNodeData(lnk) as Data),
    keyHex: hex(store.blob(kNode.bytesRoot)),
  };
};

const activeTriplet = (a: PairCursor, b: PairCursor, r: PairCursor): Data =>
  a.len === 0n && b.len === 0n
    ? NONE
    : some(
        new Constr(0, [
          pairCursorData(a),
          pairCursorData(b),
          pairCursorData(r),
        ]),
      );

/** Executes `unionValue` (96) or `valueContains` (97) via `stagedPv11ValueMapLoop`. */
export const executeMidgardCekPv11ValueMergeLoop = (
  store: MidgardCekSemanticStore,
  tag: 96n | 97n,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
): Pv11ValueLoopExecution => {
  const isUnion = tag === 96n;
  const infoA = store.constant(roots[0]!, arguments_[0]!);
  const infoB = store.constant(roots[1]!, arguments_[1]!);
  const polsA = readCanonicalValue(store, infoA.dataRoot);
  const polsB = readCanonicalValue(store, infoB.dataRoot);
  const memA = valueEntryCountOf(polsA);
  const memB = valueEntryCountOf(polsB);
  const budget = computeMidgardCekBuiltinBudget(Number(tag), [memA, memB]);
  const compactedArgs = arguments_.map(semanticizeMidgardCekDirectConstant);
  const { node: nodeA, cursor: initOutA } = openMapCursor(
    store,
    infoA.dataRoot,
  );
  const { node: nodeB, cursor: initOutB } = openMapCursor(
    store,
    infoB.dataRoot,
  );
  const failCtx = {
    store,
    compactedArgs,
    budget,
    entriesCountA: nodeA.entriesCount,
    entriesRootA: nodeA.entriesRoot,
    entriesCountB: nodeB.entriesCount,
    entriesRootB: nodeB.entriesRoot,
    initOutA,
    initOutB,
    memA,
    memB,
  };

  if (!isUnion) {
    const neg = findNegativeQty(polsA, polsB);
    if (neg !== null) return planValueContainsNegFailure(failCtx, neg);
  }
  const unionOutcome = isUnion ? computeUnion(polsA, polsB) : null;
  if (unionOutcome !== null && !unionOutcome.ok) {
    return planUnionOverflowFailure(failCtx, unionOutcome);
  }

  const mode = isUnion ? 0n : 2n;
  const resRoot =
    isUnion && unionOutcome?.ok
      ? installCanonicalValue(store, unionOutcome.policies)
      : infoA.dataRoot;
  const { node: nodeR, cursor: initOutR } = isUnion
    ? openMapCursor(store, resRoot)
    : { node: nodeA, cursor: EMPTY_PAIR_CURSOR };
  const memPair = new Constr(0, [memA, memB, mode]);
  const startData = new Constr(0, [
    nodeA.entriesCount,
    hex(nodeA.entriesRoot),
    nodeB.entriesCount,
    hex(nodeB.entriesRoot),
    isUnion ? nodeR.entriesCount : 0n,
    isUnion ? hex(nodeR.entriesRoot) : hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
  ]);
  const records: { step: Data; state: Data }[] = [];
  let outA = initOutA;
  let outB = initOutB;
  let outR = isUnion ? initOutR : EMPTY_PAIR_CURSOR;
  let acc = isUnion ? 0n : 1n;

  const mkSt = (active: Data): Data =>
    new Constr(0, [
      pairCursorData(outA),
      pairCursorData(outB),
      pairCursorData(outR),
      acc,
      0n,
      memPair,
      active,
    ]);

  const drainInner = (
    inA0: PairCursor,
    inB0: PairCursor,
    inR0: PairCursor,
  ): void => {
    let inA = inA0;
    let inB = inB0;
    let inR = inR0;
    while (inA.len > 0n || inB.len > 0n) {
      const pA = inA.len > 0n ? store.pairLink(inA.root) : null;
      const pB = inB.len > 0n ? store.pairLink(inB.root) : null;
      const kA =
        pA === null
          ? null
          : store.blob((store.node(pA.key) as { bytesRoot: Bytes }).bytesRoot);
      const kB =
        pB === null
          ? null
          : store.blob((store.node(pB.key) as { bytesRoot: Bytes }).bytesRoot);
      const cmp = kA === null ? 1 : kB === null ? -1 : compareBytesLex(kA, kB);
      if (cmp < 0) {
        const peekB = peekCursorHead(store, inB);
        const peeled = peelPairCursor(store, inA);
        inA = peeled.next;
        let pairROpt = NONE;
        let qA = 0n;
        if (isUnion) {
          const r = peelPairCursor(store, inR);
          inR = r.next;
          pairROpt = some(dataPairNodeData(r.link) as Data);
          acc += 1n;
        } else qA = store.integer(peeled.link.value);
        records.push({
          step: new Constr(3, [
            dataPairNodeData(peeled.link) as Data,
            peekB.nodeOpt,
            hex(kA!),
            peekB.keyHex,
            qA,
            pairROpt,
          ]),
          state: mkSt(activeTriplet(inA, inB, inR)),
        });
      } else if (cmp > 0) {
        const peekA = peekCursorHead(store, inA);
        const peeled = peelPairCursor(store, inB);
        inB = peeled.next;
        let pairROpt = NONE;
        let qB = 0n;
        if (isUnion) {
          const r = peelPairCursor(store, inR);
          inR = r.next;
          pairROpt = some(dataPairNodeData(r.link) as Data);
          acc += 1n;
        } else {
          qB = store.integer(peeled.link.value);
          acc = 0n;
        }
        records.push({
          step: new Constr(4, [
            dataPairNodeData(peeled.link) as Data,
            peekA.nodeOpt,
            peekA.keyHex,
            hex(kB!),
            qB,
            pairROpt,
          ]),
          state: mkSt(activeTriplet(inA, inB, inR)),
        });
      } else {
        const lA = peelPairCursor(store, inA);
        const lB = peelPairCursor(store, inB);
        inA = lA.next;
        inB = lB.next;
        const qA = store.integer(lA.link.value);
        const qB = store.integer(lB.link.value);
        let pairROpt = NONE;
        if (isUnion) {
          if (qA + qB !== 0n) {
            const r = peelPairCursor(store, inR);
            inR = r.next;
            pairROpt = some(dataPairNodeData(r.link) as Data);
            acc += 1n;
          }
        } else if (qA < qB) acc = 0n;
        records.push({
          step: new Constr(5, [
            dataPairNodeData(lA.link) as Data,
            dataPairNodeData(lB.link) as Data,
            qA,
            qB,
            pairROpt,
          ]),
          state: mkSt(activeTriplet(inA, inB, inR)),
        });
      }
    }
  };

  while (outA.len > 0n || outB.len > 0n) {
    const pA = outA.len > 0n ? store.pairLink(outA.root) : null;
    const pB = outB.len > 0n ? store.pairLink(outB.root) : null;
    const kA =
      pA === null
        ? null
        : store.blob((store.node(pA.key) as { bytesRoot: Bytes }).bytesRoot);
    const kB =
      pB === null
        ? null
        : store.blob((store.node(pB.key) as { bytesRoot: Bytes }).bytesRoot);
    const cmp = kA === null ? 1 : kB === null ? -1 : compareBytesLex(kA, kB);
    if (cmp < 0) {
      const peekB = peekCursorHead(store, outB);
      const lA = peelPairCursor(store, outA);
      outA = lA.next;
      const { node: innerA, cursor: curA } = openMapCursor(
        store,
        lA.link.value,
      );
      if (isUnion) {
        const lR = peelPairCursor(store, outR);
        outR = lR.next;
        acc += innerA.entriesCount;
        records.push({
          step: new Constr(0, [
            dataPairNodeData(lA.link) as Data,
            innerA.entriesCount,
            hex(innerA.entriesRoot),
            peekB.nodeOpt,
            hex(kA!),
            peekB.keyHex,
            some(dataPairNodeData(lR.link) as Data),
          ]),
          state: mkSt(NONE),
        });
      } else {
        records.push({
          step: new Constr(0, [
            dataPairNodeData(lA.link) as Data,
            innerA.entriesCount,
            hex(innerA.entriesRoot),
            peekB.nodeOpt,
            hex(kA!),
            peekB.keyHex,
            NONE,
          ]),
          state: mkSt(
            activeTriplet(curA, EMPTY_PAIR_CURSOR, EMPTY_PAIR_CURSOR),
          ),
        });
        drainInner(curA, EMPTY_PAIR_CURSOR, EMPTY_PAIR_CURSOR);
      }
    } else if (cmp > 0) {
      const peekA = peekCursorHead(store, outA);
      const lB = peelPairCursor(store, outB);
      outB = lB.next;
      const { node: innerB, cursor: curB } = openMapCursor(
        store,
        lB.link.value,
      );
      if (isUnion) {
        const lR = peelPairCursor(store, outR);
        outR = lR.next;
        acc += innerB.entriesCount;
        records.push({
          step: new Constr(1, [
            dataPairNodeData(lB.link) as Data,
            innerB.entriesCount,
            hex(innerB.entriesRoot),
            peekA.nodeOpt,
            peekA.keyHex,
            hex(kB!),
            some(dataPairNodeData(lR.link) as Data),
          ]),
          state: mkSt(NONE),
        });
      } else {
        acc = 0n;
        records.push({
          step: new Constr(1, [
            dataPairNodeData(lB.link) as Data,
            innerB.entriesCount,
            hex(innerB.entriesRoot),
            peekA.nodeOpt,
            peekA.keyHex,
            hex(kB!),
            NONE,
          ]),
          state: mkSt(
            activeTriplet(EMPTY_PAIR_CURSOR, curB, EMPTY_PAIR_CURSOR),
          ),
        });
        drainInner(EMPTY_PAIR_CURSOR, curB, EMPTY_PAIR_CURSOR);
      }
    } else {
      const lA = peelPairCursor(store, outA);
      const lB = peelPairCursor(store, outB);
      outA = lA.next;
      outB = lB.next;
      const { node: innerA, cursor: curA } = openMapCursor(
        store,
        lA.link.value,
      );
      const { node: innerB, cursor: curB } = openMapCursor(
        store,
        lB.link.value,
      );
      let curR = EMPTY_PAIR_CURSOR;
      let pairROpt = NONE;
      let cntR = 0n;
      let rootR: Uint8Array = MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT;
      if (isUnion && outR.len > 0n) {
        const headR = store.pairLink(outR.root);
        const kR = store.blob(
          (store.node(headR.key) as { bytesRoot: Bytes }).bytesRoot,
        );
        if (compareBytesLex(kR, kA!) === 0) {
          const lR = peelPairCursor(store, outR);
          outR = lR.next;
          const openedR = openMapCursor(store, lR.link.value);
          curR = openedR.cursor;
          pairROpt = some(dataPairNodeData(lR.link) as Data);
          cntR = openedR.node.entriesCount;
          rootR = openedR.node.entriesRoot;
        }
      }
      records.push({
        step: new Constr(2, [
          dataPairNodeData(lA.link) as Data,
          innerA.entriesCount,
          hex(innerA.entriesRoot),
          dataPairNodeData(lB.link) as Data,
          innerB.entriesCount,
          hex(innerB.entriesRoot),
          pairROpt,
          cntR,
          hex(rootR),
        ]),
        state: mkSt(activeTriplet(curA, curB, curR)),
      });
      drainInner(curA, curB, curR);
    }
  }

  const added = isUnion
    ? store.addConstant(VALUE_TYPE, resRoot)
    : store.addConstant(
        BOOLEAN_TYPE,
        store.addDataNode(
          buildMidgardCekDataConstrNode(
            acc === 1n ? 1n : 0n,
            store.items(new Uint8Array(0), 0n),
            store.addBlob,
          ),
        ),
      );
  return {
    kind: "success",
    arguments: compactedArgs,
    result: semanticizeMidgardCekDirectConstant(added.result),
    root: added.root,
    budget,
    hops: batchValueSteps(startData, records),
  };
};
