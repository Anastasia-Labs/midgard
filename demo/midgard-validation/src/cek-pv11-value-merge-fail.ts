/**
 * Failure-path planners for `unionValue` (96) overflow and `valueContains` (97)
 * negative quantities in `cek_core_staged_pv11_value_map_loop` (failure slot 6).
 */
import { MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT } from "@al-ft/midgard-core";
import { Constr, type Data } from "@lucid-evolution/lucid";

import type { MidgardCekDirectValueWitness } from "./cek-builtin.js";
import type { MidgardCekBuiltinBudget } from "./cek-cost.js";
import { dataPairNodeData } from "./cek-data.data-node-data.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import {
  batchValueSteps,
  type CanonicalPolicyEntry,
  type CanonicalTokenEntry,
  compareBytesLex,
  EMPTY_PAIR_CURSOR,
  hex,
  inQtyBound,
  NONE,
  openMapCursor,
  type PairCursor,
  pairCursorData,
  peelPairCursor,
  type Pv11ValueLoopExecution,
  some,
} from "./cek-pv11-value-shared.js";

export type UnionOutcome =
  | { readonly ok: true; readonly policies: CanonicalPolicyEntry[] }
  | {
      readonly ok: false;
      readonly polAIdx: number;
      readonly polBIdx: number;
      readonly tokAIdx: number;
      readonly tokBIdx: number;
    };

export const computeUnion = (
  a: readonly CanonicalPolicyEntry[],
  b: readonly CanonicalPolicyEntry[],
): UnionOutcome => {
  const out: CanonicalPolicyEntry[] = [];
  let i = 0;
  let j = 0;
  while (i < a.length && j < b.length) {
    const cmp = compareBytesLex(a[i]!.policy, b[j]!.policy);
    if (cmp < 0) {
      out.push(a[i++]!);
    } else if (cmp > 0) {
      out.push(b[j++]!);
    } else {
      const ta = a[i]!.tokens;
      const tb = b[j]!.tokens;
      const merged: CanonicalTokenEntry[] = [];
      let ti = 0;
      let tj = 0;
      while (ti < ta.length && tj < tb.length) {
        const tc = compareBytesLex(ta[ti]!.token, tb[tj]!.token);
        if (tc < 0) merged.push(ta[ti++]!);
        else if (tc > 0) merged.push(tb[tj++]!);
        else {
          const sum = ta[ti]!.qty + tb[tj]!.qty;
          if (!inQtyBound(sum)) {
            return {
              ok: false,
              polAIdx: i,
              polBIdx: j,
              tokAIdx: ti,
              tokBIdx: tj,
            };
          }
          if (sum !== 0n) merged.push({ token: ta[ti]!.token, qty: sum });
          ti += 1;
          tj += 1;
        }
      }
      while (ti < ta.length) merged.push(ta[ti++]!);
      while (tj < tb.length) merged.push(tb[tj++]!);
      if (merged.length > 0) out.push({ policy: a[i]!.policy, tokens: merged });
      i += 1;
      j += 1;
    }
  }
  while (i < a.length) out.push(a[i++]!);
  while (j < b.length) out.push(b[j++]!);
  return { ok: true, policies: out };
};

export const findNegativeQty = (
  a: readonly CanonicalPolicyEntry[],
  b: readonly CanonicalPolicyEntry[],
): {
  readonly isRight: boolean;
  readonly polIdx: number;
  readonly tokIdx: number;
} | null => {
  for (let pi = 0; pi < a.length; pi += 1) {
    for (let ti = 0; ti < a[pi]!.tokens.length; ti += 1) {
      if (a[pi]!.tokens[ti]!.qty < 0n)
        return { isRight: false, polIdx: pi, tokIdx: ti };
    }
  }
  for (let pi = 0; pi < b.length; pi += 1) {
    for (let ti = 0; ti < b[pi]!.tokens.length; ti += 1) {
      if (b[pi]!.tokens[ti]!.qty < 0n)
        return { isRight: true, polIdx: pi, tokIdx: ti };
    }
  }
  return null;
};

type MergeFailCtx = Readonly<{
  store: MidgardCekSemanticStore;
  compactedArgs: readonly MidgardCekDirectValueWitness[];
  budget: MidgardCekBuiltinBudget;
  entriesCountA: bigint;
  entriesRootA: Uint8Array;
  entriesCountB: bigint;
  entriesRootB: Uint8Array;
  initOutA: PairCursor;
  initOutB: PairCursor;
  memA: bigint;
  memB: bigint;
}>;

const skipOuterStep = (ctor: 0 | 1, linkData: Data): Data =>
  new Constr(ctor, [
    linkData,
    0n,
    hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
    NONE,
    "",
    "",
    NONE,
  ]);

export const planValueContainsNegFailure = (
  ctx: MergeFailCtx,
  neg: {
    readonly isRight: boolean;
    readonly polIdx: number;
    readonly tokIdx: number;
  },
): Pv11ValueLoopExecution => {
  const { store } = ctx;
  const memPair = new Constr(0, [ctx.memA, ctx.memB, 3n]);
  const startData = new Constr(0, [
    ctx.entriesCountA,
    hex(ctx.entriesRootA),
    ctx.entriesCountB,
    hex(ctx.entriesRootB),
    0n,
    hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
  ]);
  const records: { step: Data; state: Data }[] = [];
  let outA = ctx.initOutA;
  let outB = ctx.initOutB;
  const mkSt = (halted: bigint, active: Data): Data =>
    new Constr(0, [
      pairCursorData(outA),
      pairCursorData(outB),
      pairCursorData(EMPTY_PAIR_CURSOR),
      0n,
      halted,
      memPair,
      active,
    ]);
  for (let skip = 0; skip < neg.polIdx; skip += 1) {
    const p = peelPairCursor(store, neg.isRight ? outB : outA);
    if (neg.isRight) outB = p.next;
    else outA = p.next;
    records.push({
      step: skipOuterStep(
        neg.isRight ? 1 : 0,
        dataPairNodeData(p.link) as Data,
      ),
      state: mkSt(0n, NONE),
    });
  }
  const offending = peelPairCursor(store, neg.isRight ? outB : outA);
  if (neg.isRight) outB = offending.next;
  else outA = offending.next;
  const { node: offInnerNode, cursor: initInCur } = openMapCursor(
    store,
    offending.link.value,
  );
  let inCur = initInCur;
  const innerActive = (cur: PairCursor): Data =>
    some(
      new Constr(0, [
        pairCursorData(cur),
        pairCursorData(EMPTY_PAIR_CURSOR),
        pairCursorData(EMPTY_PAIR_CURSOR),
      ]),
    );
  records.push({
    step: new Constr(6, [
      neg.isRight ? 1n : 0n,
      dataPairNodeData(offending.link) as Data,
      offInnerNode.entriesCount,
      hex(offInnerNode.entriesRoot),
    ]),
    state: mkSt(0n, innerActive(inCur)),
  });
  for (let ti = 0; ti <= neg.tokIdx; ti += 1) {
    const tk = peelPairCursor(store, inCur);
    inCur = tk.next;
    const isBad = ti === neg.tokIdx;
    const q = store.integer(tk.link.value);
    records.push({
      step: new Constr(3, [
        dataPairNodeData(tk.link) as Data,
        NONE,
        "",
        "",
        isBad ? q : 0n,
        NONE,
      ]),
      state: mkSt(
        isBad ? 1n : 0n,
        isBad || inCur.len === 0n ? NONE : innerActive(inCur),
      ),
    });
  }
  return {
    kind: "failure",
    arguments: ctx.compactedArgs,
    budget: ctx.budget,
    hops: batchValueSteps(startData, records),
  };
};

export const planUnionOverflowFailure = (
  ctx: MergeFailCtx,
  fail: Extract<UnionOutcome, { readonly ok: false }>,
): Pv11ValueLoopExecution => {
  const { store } = ctx;
  const memPair = new Constr(0, [ctx.memA, ctx.memB, 1n]);
  const startData = new Constr(0, [
    ctx.entriesCountA,
    hex(ctx.entriesRootA),
    ctx.entriesCountB,
    hex(ctx.entriesRootB),
    0n,
    hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
  ]);
  const records: { step: Data; state: Data }[] = [];
  let outA = ctx.initOutA;
  let outB = ctx.initOutB;
  const mkSt = (halted: bigint, active: Data): Data =>
    new Constr(0, [
      pairCursorData(outA),
      pairCursorData(outB),
      pairCursorData(EMPTY_PAIR_CURSOR),
      0n,
      halted,
      memPair,
      active,
    ]);
  for (let s = 0; s < fail.polAIdx; s += 1) {
    const p = peelPairCursor(store, outA);
    outA = p.next;
    records.push({
      step: skipOuterStep(0, dataPairNodeData(p.link) as Data),
      state: mkSt(0n, NONE),
    });
  }
  for (let s = 0; s < fail.polBIdx; s += 1) {
    const p = peelPairCursor(store, outB);
    outB = p.next;
    records.push({
      step: skipOuterStep(1, dataPairNodeData(p.link) as Data),
      state: mkSt(0n, NONE),
    });
  }
  const pA = peelPairCursor(store, outA);
  const pB = peelPairCursor(store, outB);
  outA = pA.next;
  outB = pB.next;
  const { node: inNodeA, cursor: initInA } = openMapCursor(
    store,
    pA.link.value,
  );
  const { node: inNodeB, cursor: initInB } = openMapCursor(
    store,
    pB.link.value,
  );
  let inA = initInA;
  let inB = initInB;
  const pairActive = (): Data =>
    some(
      new Constr(0, [
        pairCursorData(inA),
        pairCursorData(inB),
        pairCursorData(EMPTY_PAIR_CURSOR),
      ]),
    );
  records.push({
    step: new Constr(2, [
      dataPairNodeData(pA.link) as Data,
      inNodeA.entriesCount,
      hex(inNodeA.entriesRoot),
      dataPairNodeData(pB.link) as Data,
      inNodeB.entriesCount,
      hex(inNodeB.entriesRoot),
      NONE,
      0n,
      hex(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
    ]),
    state: mkSt(0n, pairActive()),
  });
  for (let s = 0; s < fail.tokAIdx; s += 1) {
    const t = peelPairCursor(store, inA);
    inA = t.next;
    records.push({
      step: new Constr(3, [
        dataPairNodeData(t.link) as Data,
        NONE,
        "",
        "",
        0n,
        NONE,
      ]),
      state: mkSt(0n, pairActive()),
    });
  }
  for (let s = 0; s < fail.tokBIdx; s += 1) {
    const t = peelPairCursor(store, inB);
    inB = t.next;
    records.push({
      step: new Constr(4, [
        dataPairNodeData(t.link) as Data,
        NONE,
        "",
        "",
        0n,
        NONE,
      ]),
      state: mkSt(0n, pairActive()),
    });
  }
  const tA = peelPairCursor(store, inA);
  const tB = peelPairCursor(store, inB);
  records.push({
    step: new Constr(5, [
      dataPairNodeData(tA.link) as Data,
      dataPairNodeData(tB.link) as Data,
      store.integer(tA.link.value),
      store.integer(tB.link.value),
      NONE,
    ]),
    state: mkSt(1n, NONE),
  });
  return {
    kind: "failure",
    arguments: ctx.compactedArgs,
    budget: ctx.budget,
    hops: batchValueSteps(startData, records),
  };
};
