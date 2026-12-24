/**
 * Off-chain planner for `cek_core_staged_pv11_value_coin_loop` (slot 15 /
 * failure slot 5): Mode 1 (`insertCoin` 94, `lookupCoin` 95) and Mode 4
 * (`scaleValue` 100 via `cek-pv11-value-scale-loop.ts`).
 *
 * Mirrors `Midgard.Lib.Cek.Staged.Pv11Value.prunKeyed` byte-for-byte.
 */
import { MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT } from "@al-ft/midgard-core";
import { Constr, type Data } from "@lucid-evolution/lucid";

import type { Bytes } from "./cek-builtin.argument-kinds.js";
import {
  type MidgardCekDirectValueWitness,
  semanticizeMidgardCekDirectConstant,
} from "./cek-builtin.js";
import { encodeCardanoInteger } from "./cek-constant.semantic-data.js";
import { computeMidgardCekBuiltinBudget } from "./cek-cost.js";
import { dataNodeData, dataPairNodeData } from "./cek-data.data-node-data.js";
import { buildMidgardCekDataIntegerNode } from "./cek-data-tree.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import { executeMidgardCekPv11ValueScaleLoop } from "./cek-pv11-value-scale-loop.js";
import {
  applyInsertCoin,
  batchValueSteps,
  compareBytesLex,
  EMPTY_PAIR_CURSOR,
  hex,
  inQtyBound,
  installCanonicalValue,
  INTEGER_TYPE,
  MAX_VALUE_KEY_BYTES,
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
  valueMaxDepthOf,
} from "./cek-pv11-value-shared.js";

/** Scans all outer policies for `maxTok` (used by keyed failure & long-key no-op). */
const scanOuterForMaxTok = (
  store: MidgardCekSemanticStore,
  initInOuter: PairCursor,
  inPol: bigint,
  tgtParams: Data,
): { step: Data; state: Data }[] => {
  const records: { step: Data; state: Data }[] = [];
  let inCur = initInOuter;
  let maxTok = 0n;
  while (inCur.len > 0n) {
    const { link, next } = peelPairCursor(store, inCur);
    const inner = store.node(link.value);
    if (inner.kind !== "map") throw new Error("expected map");
    if (inner.entriesCount > maxTok) maxTok = inner.entriesCount;
    inCur = next;
    records.push({
      step: new Constr(0, [
        dataPairNodeData(link) as Data,
        inner.entriesCount,
        hex(inner.entriesRoot),
        "",
        NONE,
        NONE,
      ]),
      state: new Constr(0, [
        pairCursorData(inCur),
        pairCursorData(EMPTY_PAIR_CURSOR),
        inPol,
        maxTok,
        1n,
        0n,
        tgtParams,
        NONE,
      ]),
    });
  }
  return records;
};

const executeKeyedLoop = (
  store: MidgardCekSemanticStore,
  tag: 94n | 95n,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
): Pv11ValueLoopExecution => {
  const isInsert = tag === 94n;
  const currInfo = store.constant(roots[0]!, arguments_[0]!);
  const tokInfo = store.constant(roots[1]!, arguments_[1]!);
  const qtyInfo = isInsert ? store.constant(roots[2]!, arguments_[2]!) : null;
  const valInfo = store.constant(
    roots[isInsert ? 3 : 2]!,
    arguments_[isInsert ? 3 : 2]!,
  );
  const currNode = store.node(currInfo.dataRoot);
  const tokNode = store.node(tokInfo.dataRoot);
  const qtyNode = qtyInfo === null ? null : store.node(qtyInfo.dataRoot);
  if (currNode.kind !== "bytes" || tokNode.kind !== "bytes") {
    throw new Error("insertCoin/lookupCoin requires bytes keys");
  }
  const curr = store.blob(currNode.bytesRoot);
  const tok = store.blob(tokNode.bytesRoot);
  const qty = qtyInfo === null ? 0n : store.integer(qtyInfo.dataRoot);
  const policies = readCanonicalValue(store, valInfo.dataRoot);
  const valMem = valueEntryCountOf(policies);
  const depth = valueMaxDepthOf(policies);
  const budget = computeMidgardCekBuiltinBudget(
    Number(tag),
    isInsert ? [0n, 0n, 0n, depth] : [0n, 0n, depth],
  );
  const compactedArgs = arguments_.map(semanticizeMidgardCekDirectConstant);
  const { node: inMapNode, cursor: initInOuter } = openMapCursor(
    store,
    valInfo.dataRoot,
  );
  const inPol = inMapNode.entriesCount;

  const currLong = curr.length > MAX_VALUE_KEY_BYTES;
  const tokLong = tok.length > MAX_VALUE_KEY_BYTES;
  const qtyOob = isInsert && !inQtyBound(qty);

  if (isInsert && qty !== 0n && (currLong || tokLong || qtyOob)) {
    const badKind = currLong ? 0n : tokLong ? 1n : 2n;
    const badNode =
      badKind === 0n ? currNode : badKind === 1n ? tokNode : qtyNode!;
    const extra = new Constr(2, [
      badKind,
      dataNodeData(badNode) as Data,
      qtyNode!.memory >= 7n ? NONE : some(qty),
    ]);
    const startData = new Constr(0, [
      inPol,
      hex(inMapNode.entriesRoot),
      0n,
      hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
      extra,
    ]);
    const tgtParams = new Constr(0, ["", "", 0n, valMem, 2n]);
    return {
      kind: "failure",
      arguments: compactedArgs,
      budget,
      hops: batchValueSteps(
        startData,
        scanOuterForMaxTok(store, initInOuter, inPol, tgtParams),
      ),
    };
  }

  if (currLong || tokLong) {
    const mode = isInsert ? 1n : 4n;
    const extra = new Constr(1, [
      currLong ? some(dataNodeData(currNode) as Data) : NONE,
      tokLong ? some(dataNodeData(tokNode) as Data) : NONE,
    ]);
    const startData = new Constr(0, [
      inPol,
      hex(inMapNode.entriesRoot),
      0n,
      hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
      extra,
    ]);
    const tgtParams = new Constr(0, ["", "", 0n, valMem, mode]);
    const added = isInsert
      ? store.addConstant(VALUE_TYPE, valInfo.dataRoot)
      : store.addConstant(
          INTEGER_TYPE,
          store.addDataNode(buildMidgardCekDataIntegerNode(0n, store.addBlob)),
          () => encodeCardanoInteger(0n),
        );
    return {
      kind: "success",
      arguments: compactedArgs,
      result: semanticizeMidgardCekDirectConstant(added.result),
      root: added.root,
      budget,
      hops: batchValueSteps(
        startData,
        scanOuterForMaxTok(store, initInOuter, inPol, tgtParams),
      ),
    };
  }

  const mode = isInsert ? 0n : 3n;
  const outPolicies = isInsert ? applyInsertCoin(policies, curr, tok, qty) : [];
  const outRoot = isInsert
    ? installCanonicalValue(store, outPolicies)
    : valInfo.dataRoot;
  const { node: outMapNode, cursor: initOutOuter } = isInsert
    ? openMapCursor(store, outRoot)
    : { node: inMapNode, cursor: EMPTY_PAIR_CURSOR };
  const startData = new Constr(0, [
    inPol,
    hex(inMapNode.entriesRoot),
    isInsert ? outMapNode.entriesCount : 0n,
    isInsert
      ? hex(outMapNode.entriesRoot)
      : hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
    new Constr(0, [hex(curr), hex(tok), qty]),
  ]);
  const tgtParams = new Constr(0, [hex(curr), hex(tok), qty, valMem, mode]);
  const records: { step: Data; state: Data }[] = [];
  let inOuter: PairCursor = initInOuter;
  let outOuter: PairCursor = isInsert ? initOutOuter : EMPTY_PAIR_CURSOR;
  let maxTok = 0n;
  let doneTgt = 0n;
  let aux = 0n;

  const mkState = (activeOpt: Data): Data =>
    new Constr(0, [
      pairCursorData(inOuter),
      pairCursorData(outOuter),
      inPol,
      maxTok,
      doneTgt,
      aux,
      tgtParams,
      activeOpt,
    ]);

  while (inOuter.len > 0n) {
    const { link: inPair, next: nextInOuter } = peelPairCursor(store, inOuter);
    const pKeyNode = store.node(inPair.key);
    const inInnerNode = store.node(inPair.value);
    if (pKeyNode.kind !== "bytes" || inInnerNode.kind !== "map") {
      throw new Error("expected policy map");
    }
    const pol = store.blob(pKeyNode.bytesRoot);
    const tokCnt = inInnerNode.entriesCount;
    if (tokCnt > maxTok) maxTok = tokCnt;
    const cmp = compareBytesLex(pol, curr);
    inOuter = nextInOuter;

    if (cmp !== 0) {
      if (!isInsert) {
        if (cmp > 0) doneTgt = 1n;
        records.push({
          step: new Constr(0, [
            dataPairNodeData(inPair) as Data,
            tokCnt,
            hex(inInnerNode.entriesRoot),
            hex(pol),
            NONE,
            NONE,
          ]),
          state: mkState(NONE),
        });
      } else {
        let insPairOpt = NONE;
        if (doneTgt === 0n && cmp > 0) {
          if (qty !== 0n) {
            const ins = peelPairCursor(store, outOuter);
            outOuter = ins.next;
            insPairOpt = some(dataPairNodeData(ins.link) as Data);
            aux = 1n;
          }
          doneTgt = 1n;
        }
        const outP = peelPairCursor(store, outOuter);
        outOuter = outP.next;
        records.push({
          step: new Constr(0, [
            dataPairNodeData(inPair) as Data,
            tokCnt,
            hex(inInnerNode.entriesRoot),
            hex(pol),
            some(dataPairNodeData(outP.link) as Data),
            insPairOpt,
          ]),
          state: mkState(NONE),
        });
      }
      continue;
    }

    let { cursor: inInner } = openMapCursor(store, inPair.value);
    if (!isInsert) {
      records.push({
        step: new Constr(1, [
          dataPairNodeData(inPair) as Data,
          tokCnt,
          hex(inInnerNode.entriesRoot),
          NONE,
          0n,
          hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
          NONE,
        ]),
        state: mkState(
          some(
            new Constr(0, [
              pairCursorData(inInner),
              pairCursorData(EMPTY_PAIR_CURSOR),
              0n,
            ]),
          ),
        ),
      });
      let doneTok = 0n;
      while (inInner.len > 0n) {
        const { link: tkPair, next: nextInInner } = peelPairCursor(
          store,
          inInner,
        );
        const tkNode = store.node(tkPair.key);
        if (tkNode.kind !== "bytes") throw new Error("expected token bytes");
        const tk = store.blob(tkNode.bytesRoot);
        const qv = store.integer(tkPair.value);
        const tCmp = compareBytesLex(tk, tok);
        if (tCmp === 0) aux = qv;
        if (tCmp >= 0) doneTok = 1n;
        inInner = nextInInner;
        if (inInner.len === 0n) doneTgt = 1n;
        records.push({
          step: new Constr(2, [
            dataPairNodeData(tkPair) as Data,
            hex(tk),
            tCmp === 0 ? qv : 0n,
            NONE,
            NONE,
          ]),
          state: mkState(
            inInner.len === 0n
              ? NONE
              : some(
                  new Constr(0, [
                    pairCursorData(inInner),
                    pairCursorData(EMPTY_PAIR_CURSOR),
                    doneTok,
                  ]),
                ),
          ),
        });
      }
      continue;
    }

    const soleTok =
      qty === 0n && tokCnt === 1n ? peelPairCursor(store, inInner) : null;
    const soleDeletesPol =
      soleTok !== null &&
      compareBytesLex(
        store.blob(
          (store.node(soleTok.link.key) as { bytesRoot: Bytes }).bytesRoot,
        ),
        tok,
      ) === 0;
    if (soleDeletesPol) {
      doneTgt = 1n;
      aux = -1n;
      records.push({
        step: new Constr(1, [
          dataPairNodeData(inPair) as Data,
          tokCnt,
          hex(inInnerNode.entriesRoot),
          NONE,
          0n,
          hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
          some(dataPairNodeData(soleTok!.link) as Data),
        ]),
        state: mkState(NONE),
      });
      continue;
    }

    const outPolP = peelPairCursor(store, outOuter);
    outOuter = outPolP.next;
    const { node: outInnerNode, cursor: initOutInner } = openMapCursor(
      store,
      outPolP.link.value,
    );
    let outInner = initOutInner;
    let doneTok = 0n;
    records.push({
      step: new Constr(1, [
        dataPairNodeData(inPair) as Data,
        tokCnt,
        hex(inInnerNode.entriesRoot),
        some(dataPairNodeData(outPolP.link) as Data),
        outInnerNode.entriesCount,
        hex(outInnerNode.entriesRoot),
        NONE,
      ]),
      state: mkState(
        some(
          new Constr(0, [
            pairCursorData(inInner),
            pairCursorData(outInner),
            0n,
          ]),
        ),
      ),
    });
    while (inInner.len > 0n) {
      const { link: tkPair, next: nextInInner } = peelPairCursor(
        store,
        inInner,
      );
      const tkNode = store.node(tkPair.key);
      if (tkNode.kind !== "bytes") throw new Error("expected token bytes");
      const tk = store.blob(tkNode.bytesRoot);
      const tCmp = compareBytesLex(tk, tok);
      inInner = nextInInner;
      let outTokOpt = NONE;
      let insTokOpt = NONE;
      if (tCmp < 0) {
        const op = peelPairCursor(store, outInner);
        outInner = op.next;
        outTokOpt = some(dataPairNodeData(op.link) as Data);
      } else if (tCmp === 0) {
        doneTok = 1n;
        if (qty === 0n) aux = -1n;
        else {
          const op = peelPairCursor(store, outInner);
          outInner = op.next;
          outTokOpt = some(dataPairNodeData(op.link) as Data);
          aux = 0n;
        }
      } else {
        if (doneTok === 0n && qty !== 0n) {
          const ins = peelPairCursor(store, outInner);
          outInner = ins.next;
          insTokOpt = some(dataPairNodeData(ins.link) as Data);
          aux = 1n;
        }
        doneTok = 1n;
        const op = peelPairCursor(store, outInner);
        outInner = op.next;
        outTokOpt = some(dataPairNodeData(op.link) as Data);
      }
      if (inInner.len === 0n && doneTok === 0n && qty !== 0n) {
        const ins = peelPairCursor(store, outInner);
        outInner = ins.next;
        insTokOpt = some(dataPairNodeData(ins.link) as Data);
        aux = 1n;
      }
      if (inInner.len === 0n) doneTgt = 1n;
      records.push({
        step: new Constr(2, [
          dataPairNodeData(tkPair) as Data,
          hex(tk),
          0n,
          outTokOpt,
          insTokOpt,
        ]),
        state: mkState(
          inInner.len === 0n
            ? NONE
            : some(
                new Constr(0, [
                  pairCursorData(inInner),
                  pairCursorData(outInner),
                  doneTok,
                ]),
              ),
        ),
      });
    }
  }

  let finalOpt = NONE;
  if (isInsert && doneTgt === 0n && qty !== 0n) {
    finalOpt = some(
      dataPairNodeData(peelPairCursor(store, outOuter).link) as Data,
    );
  }
  const added = isInsert
    ? store.addConstant(VALUE_TYPE, outRoot)
    : store.addConstant(
        INTEGER_TYPE,
        store.addDataNode(buildMidgardCekDataIntegerNode(aux, store.addBlob)),
        () => encodeCardanoInteger(aux),
      );
  return {
    kind: "success",
    arguments: compactedArgs,
    result: semanticizeMidgardCekDirectConstant(added.result),
    root: added.root,
    budget,
    hops: batchValueSteps(startData, records, finalOpt),
  };
};

/** Executes `insertCoin` (94), `lookupCoin` (95), or `scaleValue` (100) via `stagedPv11ValueCoinLoop`. */
export const executeMidgardCekPv11ValueCoinLoop = (
  store: MidgardCekSemanticStore,
  tag: 94n | 95n | 100n,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
): Pv11ValueLoopExecution =>
  tag === 100n
    ? executeMidgardCekPv11ValueScaleLoop(store, arguments_, roots)
    : executeKeyedLoop(store, tag, arguments_, roots);
