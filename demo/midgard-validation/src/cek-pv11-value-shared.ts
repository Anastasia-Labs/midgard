/**
 * Shared cursor, Value-map, and hop-batching helpers for the two PV11 Value
 * loop planners (`cek-pv11-value-coin-loop.ts` and `cek-pv11-value-map-loop.ts`).
 *
 * Mirrors `Midgard.Lib.Cek.Staged.Pv11Value` cursor & summary conventions.
 */
import {
  MIDGARD_CEK_EMPTY_DATA_LIST_ROOT,
  MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT,
  type MidgardCekDataListNode,
  type MidgardCekDataNode,
  type MidgardCekDataPairNode,
} from "@al-ft/midgard-core";
import { lucidDataToCborIterative } from "@al-ft/midgard-core/plutus-data-lucid-iterative";
import { Constr, type Data as LucidData } from "@lucid-evolution/lucid";

import type { Bytes } from "./cek-builtin.argument-kinds.js";
import type { MidgardCekDirectValueWitness } from "./cek-builtin.js";
import type { MidgardCekBuiltinBudget } from "./cek-cost.js";
import {
  buildMidgardCekDataBytesNode,
  buildMidgardCekDataIntegerNode,
  buildMidgardCekDataMapNode,
  buildMidgardCekDataPairLink,
  midgardCekDataSequenceSummary,
} from "./cek-data-tree.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import {
  type MidgardCekPlannedLoopHop,
  plannedLoopHop,
} from "./cek-semantic-memory-fold.js";
import { blake2b256 } from "./script-decode.step-data.js";

export const MAX_VALUE_KEY_BYTES = 32;
export const MIN_VALUE_QTY = -(1n << 127n);
export const MAX_VALUE_QTY = (1n << 127n) - 1n;
export const VALUE_STEPS_PER_HOP = 10;

export const VALUE_TYPE = Object.freeze({ kind: "value" as const });
export const BOOLEAN_TYPE = Object.freeze({ kind: "boolean" as const });
export const INTEGER_TYPE = Object.freeze({ kind: "integer" as const });

export const NONE: LucidData = new Constr(1, []);
export const some = (d: LucidData): LucidData => new Constr(0, [d]);
export const hex = (b: Uint8Array): string => Buffer.from(b).toString("hex");

export const EMPTY_VAL_COUNT_STACK = blake2b256(
  Buffer.concat([
    Buffer.from("MidgardCekValCountV1", "ascii"),
    Buffer.from([0x80]),
  ]),
);

export const pushValCountFrame = (
  frame: LucidData,
  tailRoot: Uint8Array,
): Buffer =>
  blake2b256(
    Buffer.concat([
      Buffer.from("MidgardCekValCountV1", "ascii"),
      lucidDataToCborIterative(frame),
      tailRoot,
    ]),
  );

export const inQtyBound = (q: bigint): boolean =>
  q >= MIN_VALUE_QTY && q <= MAX_VALUE_QTY;

export const compareBytesLex = (a: Uint8Array, b: Uint8Array): number => {
  const n = Math.min(a.length, b.length);
  for (let i = 0; i < n; i += 1) {
    if (a[i]! !== b[i]!) return a[i]! < b[i]! ? -1 : 1;
  }
  return a.length === b.length ? 0 : a.length < b.length ? -1 : 1;
};

export type PairCursor = Readonly<{
  root: Buffer;
  len: bigint;
  pcl: bigint;
  mem: bigint;
}>;

export const EMPTY_PAIR_CURSOR: PairCursor = Object.freeze({
  root: Buffer.from(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT),
  len: 0n,
  pcl: 0n,
  mem: 0n,
});

export const pairCursorData = (c: PairCursor): LucidData =>
  new Constr(0, [hex(c.root), c.len, c.pcl, c.mem]);

export const listCursorData = (c: PairCursor): LucidData =>
  new Constr(0, [hex(c.root), c.len, c.pcl, c.mem]);

export const openMapCursor = (
  store: MidgardCekSemanticStore,
  mapRoot: Bytes,
): {
  readonly node: Extract<MidgardCekDataNode, { kind: "map" }>;
  readonly cursor: PairCursor;
} => {
  const node = store.node(mapRoot);
  if (node.kind !== "map") throw new Error("Value map node is not map");
  if (node.entriesCount === 0n) {
    return { node, cursor: EMPTY_PAIR_CURSOR };
  }
  const first = store.pairLink(node.entriesRoot);
  return {
    node,
    cursor: {
      root: Buffer.from(node.entriesRoot),
      len: node.entriesCount,
      pcl: first.payloadCborLength,
      mem: first.memory,
    },
  };
};

export const peelPairCursor = (
  store: MidgardCekSemanticStore,
  cur: PairCursor,
): { readonly link: MidgardCekDataPairNode; readonly next: PairCursor } => {
  const link = store.pairLink(cur.root);
  const nLen = cur.len - 1n;
  const nPcl = cur.pcl - link.keyCborLength - link.valueCborLength;
  const nMem = cur.mem - link.keyMemory - link.valueMemory;
  return {
    link,
    next:
      nLen === 0n
        ? EMPTY_PAIR_CURSOR
        : { root: Buffer.from(link.tail), len: nLen, pcl: nPcl, mem: nMem },
  };
};

export const peelListCursor = (
  store: MidgardCekSemanticStore,
  cur: PairCursor,
): { readonly link: MidgardCekDataListNode; readonly next: PairCursor } => {
  const link = store.link(cur.root);
  const nLen = cur.len - 1n;
  const nPcl = cur.pcl - link.headCborLength;
  const nMem = cur.mem - link.headMemory;
  return {
    link,
    next:
      nLen === 0n
        ? {
            root: Buffer.from(MIDGARD_CEK_EMPTY_DATA_LIST_ROOT),
            len: 0n,
            pcl: 0n,
            mem: 0n,
          }
        : { root: Buffer.from(link.tail), len: nLen, pcl: nPcl, mem: nMem },
  };
};

export type CanonicalTokenEntry = Readonly<{
  token: Buffer;
  qty: bigint;
}>;

export type CanonicalPolicyEntry = Readonly<{
  policy: Buffer;
  tokens: readonly CanonicalTokenEntry[];
}>;

/** Reads a canonical Value's map from the semantic store. */
export const readCanonicalValue = (
  store: MidgardCekSemanticStore,
  root: Bytes,
): CanonicalPolicyEntry[] => {
  const outer = store.node(root);
  if (outer.kind !== "map") throw new Error("Value root is not MapData");
  const policies: CanonicalPolicyEntry[] = [];
  let pAt: Uint8Array = outer.entriesRoot;
  for (let i = 0n; i < outer.entriesCount; i += 1n) {
    const pLink = store.pairLink(pAt);
    const pKeyNode = store.node(pLink.key);
    const inner = store.node(pLink.value);
    if (pKeyNode.kind !== "bytes" || inner.kind !== "map") {
      throw new Error("Non-canonical Value policy entry");
    }
    const tokens: CanonicalTokenEntry[] = [];
    let tAt: Uint8Array = inner.entriesRoot;
    for (let j = 0n; j < inner.entriesCount; j += 1n) {
      const tLink = store.pairLink(tAt);
      const tKeyNode = store.node(tLink.key);
      if (tKeyNode.kind !== "bytes") {
        throw new Error("Non-canonical Value token key");
      }
      tokens.push({
        token: store.blob(tKeyNode.bytesRoot),
        qty: store.integer(tLink.value),
      });
      tAt = tLink.tail;
    }
    policies.push({ policy: store.blob(pKeyNode.bytesRoot), tokens });
    pAt = pLink.tail;
  }
  return policies;
};

/** Installs a canonical Value directly into `store` and returns its map data root. */
export const installCanonicalValue = (
  store: MidgardCekSemanticStore,
  policies: readonly CanonicalPolicyEntry[],
): Bytes => {
  let outerSeq = store.entries(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT, 0n);
  for (let i = policies.length - 1; i >= 0; i -= 1) {
    const { policy, tokens } = policies[i]!;
    if (tokens.length === 0) continue;
    let innerSeq = store.entries(MIDGARD_CEK_EMPTY_DATA_PAIR_ROOT, 0n);
    for (let j = tokens.length - 1; j >= 0; j -= 1) {
      const { token, qty } = tokens[j]!;
      const tNode = buildMidgardCekDataBytesNode(token, store.addBlob);
      const tRoot = store.addDataNode(tNode);
      const qNode = buildMidgardCekDataIntegerNode(qty, store.addBlob);
      const qRoot = store.addDataNode(qNode);
      const tLink = buildMidgardCekDataPairLink(
        { root: tRoot, cborLength: tNode.cborLength, memory: tNode.memory },
        { root: qRoot, cborLength: qNode.cborLength, memory: qNode.memory },
        innerSeq,
      );
      innerSeq = midgardCekDataSequenceSummary(store.addPairLink(tLink), tLink);
    }
    const innerNode = buildMidgardCekDataMapNode(innerSeq);
    const innerRoot = store.addDataNode(innerNode);
    const pNode = buildMidgardCekDataBytesNode(policy, store.addBlob);
    const pRoot = store.addDataNode(pNode);
    const pLink = buildMidgardCekDataPairLink(
      { root: pRoot, cborLength: pNode.cborLength, memory: pNode.memory },
      {
        root: innerRoot,
        cborLength: innerNode.cborLength,
        memory: innerNode.memory,
      },
      outerSeq,
    );
    outerSeq = midgardCekDataSequenceSummary(store.addPairLink(pLink), pLink);
  }
  return store.addDataNode(buildMidgardCekDataMapNode(outerSeq));
};

export const bitLengthBigInt = (n: bigint): bigint =>
  n <= 0n ? 0n : BigInt(n.toString(2).length);

export const valueMaxDepthOf = (
  policies: readonly CanonicalPolicyEntry[],
): bigint => {
  let maxTok = 0;
  for (const p of policies) maxTok = Math.max(maxTok, p.tokens.length);
  return (
    bitLengthBigInt(BigInt(policies.length)) + bitLengthBigInt(BigInt(maxTok))
  );
};

export const valueEntryCountOf = (
  policies: readonly CanonicalPolicyEntry[],
): bigint => {
  let total = 0n;
  for (const p of policies) total += BigInt(p.tokens.length);
  return total;
};

export type Pv11ValueLoopExecution =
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

export const applyInsertCoin = (
  policies: readonly CanonicalPolicyEntry[],
  curr: Buffer,
  tok: Buffer,
  qty: bigint,
): CanonicalPolicyEntry[] => {
  const out: CanonicalPolicyEntry[] = [];
  let insertedPol = false;
  for (const p of policies) {
    const cmp = compareBytesLex(p.policy, curr);
    if (cmp < 0) {
      out.push(p);
    } else if (cmp === 0) {
      insertedPol = true;
      const nextToks: CanonicalTokenEntry[] = [];
      let insertedTok = false;
      for (const t of p.tokens) {
        const tc = compareBytesLex(t.token, tok);
        if (tc < 0) nextToks.push(t);
        else if (tc === 0) {
          insertedTok = true;
          if (qty !== 0n) nextToks.push({ token: tok, qty });
        } else {
          if (!insertedTok && qty !== 0n) {
            nextToks.push({ token: tok, qty });
            insertedTok = true;
          }
          nextToks.push(t);
        }
      }
      if (!insertedTok && qty !== 0n) nextToks.push({ token: tok, qty });
      if (nextToks.length > 0) out.push({ policy: curr, tokens: nextToks });
    } else {
      if (!insertedPol && qty !== 0n) {
        out.push({ policy: curr, tokens: [{ token: tok, qty }] });
        insertedPol = true;
      }
      out.push(p);
    }
  }
  if (!insertedPol && qty !== 0n) {
    out.push({ policy: curr, tokens: [{ token: tok, qty }] });
  }
  return out;
};

/** Batches `(stepData, stateAfterStep)` records into `Pv11ValueHop`s of up to
 * `VALUE_STEPS_PER_HOP` steps, following `pfinishOrContinue` cursor rules. */
export const batchValueSteps = (
  startData: LucidData,
  records: readonly { readonly step: LucidData; readonly state: LucidData }[],
  finalOpt: LucidData = NONE,
): MidgardCekPlannedLoopHop[] => {
  if (records.length === 0) {
    return [
      plannedLoopHop(1, new Constr(0, [some(startData), [], finalOpt]), null),
    ];
  }
  const hops: MidgardCekPlannedLoopHop[] = [];
  for (let i = 0; i < records.length; i += VALUE_STEPS_PER_HOP) {
    const slice = records.slice(i, i + VALUE_STEPS_PER_HOP);
    const isFirst = i === 0;
    const isLast = i + slice.length === records.length;
    hops.push(
      plannedLoopHop(
        i + slice.length,
        new Constr(0, [
          isFirst ? some(startData) : NONE,
          slice.map((r) => r.step),
          isLast ? finalOpt : NONE,
        ]),
        isLast ? null : slice.at(-1)!.state,
      ),
    );
  }
  return hops;
};
