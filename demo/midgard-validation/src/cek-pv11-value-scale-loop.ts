/**
 * `scaleValue` (100) planner for `cek_core_staged_pv11_value_coin_loop`
 * (slot 15 / failure slot 5).
 *
 * Mirrors `Midgard.Lib.Cek.Staged.Pv11Value.prunScale` byte-for-byte.
 */
import { MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT } from "@al-ft/midgard-core";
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
  type CanonicalPolicyEntry,
  EMPTY_PAIR_CURSOR,
  hex,
  inQtyBound,
  installCanonicalValue,
  NONE,
  openMapCursor,
  pairCursorData,
  peelPairCursor,
  type Pv11ValueLoopExecution,
  readCanonicalValue,
  some,
  VALUE_TYPE,
  valueEntryCountOf,
} from "./cek-pv11-value-shared.js";

/** Executes `scaleValue` (100) via `stagedPv11ValueCoinLoop`. */
export const executeMidgardCekPv11ValueScaleLoop = (
  store: MidgardCekSemanticStore,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
): Pv11ValueLoopExecution => {
  const scInfo = store.constant(roots[0]!, arguments_[0]!);
  const valInfo = store.constant(roots[1]!, arguments_[1]!);
  const scNode = store.node(scInfo.dataRoot);
  if (scNode.kind !== "integer") throw new Error("scaleValue requires integer");
  const scalar = store.integer(scInfo.dataRoot);
  const policies = readCanonicalValue(store, valInfo.dataRoot);
  const valMem = valueEntryCountOf(policies);
  const budget = computeMidgardCekBuiltinBudget(100, [0n, valMem]);
  const compactedArgs = arguments_.map(semanticizeMidgardCekDirectConstant);

  if (valMem === 0n || scalar === 0n) {
    const emptyRoot = installCanonicalValue(store, []);
    const added = store.addConstant(VALUE_TYPE, emptyRoot);
    return {
      kind: "success",
      arguments: compactedArgs,
      result: semanticizeMidgardCekDirectConstant(added.result),
      root: added.root,
      budget,
      hops: batchValueSteps(new Constr(0, []), []),
    };
  }

  let overflowAt: { polIdx: number; tokIdx: number } | null = null;
  for (let pi = 0; pi < policies.length && overflowAt === null; pi += 1) {
    const p = policies[pi]!;
    for (let ti = 0; ti < p.tokens.length; ti += 1) {
      if (!inQtyBound(scalar * p.tokens[ti]!.qty)) {
        overflowAt = { polIdx: pi, tokIdx: ti };
        break;
      }
    }
  }

  const { node: inMapNode, cursor: initOutIn } = openMapCursor(
    store,
    valInfo.dataRoot,
  );
  if (overflowAt !== null) {
    const huge = scNode.memory >= 7n;
    const scState = huge ? 0n : scalar;
    const startData = new Constr(2, [
      huge ? NONE : some(scalar),
      huge ? some(dataNodeData(scNode) as Data) : NONE,
      inMapNode.entriesCount,
      hex(inMapNode.entriesRoot),
    ]);
    const records: { step: Data; state: Data }[] = [];
    let outIn = initOutIn;
    for (let pi = 0; pi <= overflowAt.polIdx; pi += 1) {
      const { link: pLink, next: nextOutIn } = peelPairCursor(store, outIn);
      outIn = nextOutIn;
      const isTarget = pi === overflowAt.polIdx;
      if (!isTarget) {
        records.push({
          step: new Constr(0, [
            dataPairNodeData(pLink) as Data,
            0n,
            hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
            NONE,
            hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
          ]),
          state: new Constr(0, [
            pairCursorData(outIn),
            pairCursorData(EMPTY_PAIR_CURSOR),
            scState,
            valMem,
            1n,
            0n,
            NONE,
          ]),
        });
      } else {
        const { node: innerNode, cursor: initInCur } = openMapCursor(
          store,
          pLink.value,
        );
        let inCur = initInCur;
        records.push({
          step: new Constr(0, [
            dataPairNodeData(pLink) as Data,
            innerNode.entriesCount,
            hex(innerNode.entriesRoot),
            NONE,
            hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
          ]),
          state: new Constr(0, [
            pairCursorData(outIn),
            pairCursorData(EMPTY_PAIR_CURSOR),
            scState,
            valMem,
            1n,
            0n,
            some(
              new Constr(0, [
                pairCursorData(inCur),
                pairCursorData(EMPTY_PAIR_CURSOR),
              ]),
            ),
          ]),
        });
        for (let ti = 0; ti <= overflowAt.tokIdx; ti += 1) {
          const { link: tLink, next: nextInCur } = peelPairCursor(store, inCur);
          inCur = nextInCur;
          const isBad = ti === overflowAt.tokIdx;
          const q = store.integer(tLink.value);
          records.push({
            step: new Constr(1, [
              dataPairNodeData(tLink) as Data,
              isBad ? q : 0n,
              isBad ? NONE : some(0n),
            ]),
            state: new Constr(0, [
              pairCursorData(outIn),
              pairCursorData(EMPTY_PAIR_CURSOR),
              scState,
              valMem,
              1n,
              isBad ? 1n : 0n,
              isBad || inCur.len === 0n
                ? NONE
                : some(
                    new Constr(0, [
                      pairCursorData(inCur),
                      pairCursorData(EMPTY_PAIR_CURSOR),
                    ]),
                  ),
            ]),
          });
        }
      }
    }
    return {
      kind: "failure",
      arguments: compactedArgs,
      budget,
      hops: batchValueSteps(startData, records),
    };
  }

  const scaledPolicies: CanonicalPolicyEntry[] = policies.map((p) => ({
    policy: p.policy,
    tokens: p.tokens.map((t) => ({ token: t.token, qty: scalar * t.qty })),
  }));
  const resRoot = installCanonicalValue(store, scaledPolicies);
  const { node: resMapNode, cursor: initOutRes } = openMapCursor(
    store,
    resRoot,
  );
  const startData = new Constr(1, [
    scalar,
    inMapNode.entriesCount,
    hex(inMapNode.entriesRoot),
    hex(resMapNode.entriesRoot),
  ]);
  const records: { step: Data; state: Data }[] = [];
  let outIn = initOutIn;
  let outRes = initOutRes;
  while (outIn.len > 0n) {
    const { link: inP, next: nextOutIn } = peelPairCursor(store, outIn);
    const { link: resP, next: nextOutRes } = peelPairCursor(store, outRes);
    outIn = nextOutIn;
    outRes = nextOutRes;
    const { node: inInnerNode, cursor: initInCur } = openMapCursor(
      store,
      inP.value,
    );
    const { node: resInnerNode, cursor: initResCur } = openMapCursor(
      store,
      resP.value,
    );
    let inCur = initInCur;
    let resCur = initResCur;
    records.push({
      step: new Constr(0, [
        dataPairNodeData(inP) as Data,
        inInnerNode.entriesCount,
        hex(inInnerNode.entriesRoot),
        some(dataPairNodeData(resP) as Data),
        hex(resInnerNode.entriesRoot),
      ]),
      state: new Constr(0, [
        pairCursorData(outIn),
        pairCursorData(outRes),
        scalar,
        valMem,
        0n,
        0n,
        some(new Constr(0, [pairCursorData(inCur), pairCursorData(resCur)])),
      ]),
    });
    while (inCur.len > 0n) {
      const { link: inT, next: nextInCur } = peelPairCursor(store, inCur);
      const { link: resT, next: nextResCur } = peelPairCursor(store, resCur);
      const q = store.integer(inT.value);
      inCur = nextInCur;
      resCur = nextResCur;
      records.push({
        step: new Constr(1, [
          dataPairNodeData(inT) as Data,
          q,
          some(dataPairNodeData(resT) as Data),
        ]),
        state: new Constr(0, [
          pairCursorData(outIn),
          pairCursorData(outRes),
          scalar,
          valMem,
          0n,
          0n,
          inCur.len === 0n
            ? NONE
            : some(
                new Constr(0, [pairCursorData(inCur), pairCursorData(resCur)]),
              ),
        ]),
      });
    }
  }
  const added = store.addConstant(VALUE_TYPE, resRoot);
  return {
    kind: "success",
    arguments: compactedArgs,
    result: semanticizeMidgardCekDirectConstant(added.result),
    root: added.root,
    budget,
    hops: batchValueSteps(startData, records),
  };
};
