/**
 * Off-chain planner & verifier for `cek_core_staged_msm_loop` (slot 13 /
 * failure slot 3) covering `bls12_381_G1_multiScalarMul` (92) and
 * `bls12_381_G2_multiScalarMul` (93), including Trigger B heavy equal-length
 * MSM routing even when arguments fit inside 9,215 B.
 *
 * Mirrors `Midgard.Lib.Cek.Staged.Pv11Msm` byte-for-byte.
 */
import {
  emptyMidgardCekDataListSummary,
  hashMidgardCekDataNode,
  type MidgardCekDataListNode,
  type MidgardCekDataSequenceSummary,
  type MidgardCekDataSummary,
  midgardCekFlatRoot,
  prependMidgardCekDataListSummary,
} from "@al-ft/midgard-core";
import { Constr, type Data } from "@lucid-evolution/lucid";
import { bls12_381 } from "@noble/curves/bls12-381.js";

import type { Bytes } from "./cek-builtin.argument-kinds.js";
import {
  type MidgardCekDirectValueWitness,
  semanticizeMidgardCekDirectConstant,
} from "./cek-builtin.js";
import {
  decodeMidgardCekConstantWitness,
  type MidgardCekConstantType,
} from "./cek-constant.js";
import { encodeCardanoBytes } from "./cek-constant.semantic-data.js";
import {
  computeMidgardCekBuiltinBudget,
  type MidgardCekBuiltinBudget,
} from "./cek-cost.js";
import { dataListNodeData, dataNodeData } from "./cek-data.data-node-data.js";
import {
  buildMidgardCekDataBytesNode,
  buildMidgardCekDataIntegerNode,
  encodeMidgardCekDataTreeInteger,
} from "./cek-data-tree.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import {
  BLS_SCALAR_BOUND,
  outsideSignedBound,
} from "./cek-machine.verify-semantic-failures.js";
import {
  type MidgardCekPlannedLoopHop,
  plannedLoopHop,
} from "./cek-semantic-memory-fold.js";
import { DataList } from "./uplc-data.js";

const BLS_R = bls12_381.G1.Point.Fn.ORDER;
const G1_INFINITY = Buffer.concat([Buffer.from([0xc0]), Buffer.alloc(47)]);
const G2_INFINITY = Buffer.concat([Buffer.from([0xc0]), Buffer.alloc(95)]);

/** Conservative Trigger-B thresholds so inline direct MSM stays well under L1 ExUnits. */
export const MIDGARD_CEK_DIRECT_MSM_G1_MAX_PAIRS = 20;
export const MIDGARD_CEK_DIRECT_MSM_G2_MAX_PAIRS = 10;
export const MIDGARD_CEK_DIRECT_MSM_MAX_SCALARS = 32;

const G1_BATCH_SIZE = 8;
const G2_BATCH_SIZE = 4;
const FAILURE_SKIP_BATCH = 32;

const NONE: Data = new Constr(1, []);
const some = (d: Data): Data => new Constr(0, [d]);
const hex = (b: Uint8Array): string => Buffer.from(b).toString("hex");

const seqSummaryData = (s: MidgardCekDataSequenceSummary): Data =>
  new Constr(0, [hex(s.root), s.length, s.payloadCborLength, s.memory]);

/** Whether an MSM call (tag 92/93) should route to `stagedMsmLoop` (compacted,
 * oversized, or Trigger-B heavy equal-length list). */
export const midgardCekMsmTakesLoop = (
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
  directFits: boolean,
): boolean => {
  if (tag !== 92n && tag !== 93n) return false;
  if (!directFits || arguments_.some((a) => a.kind !== "constant")) return true;
  const sc = decodeMidgardCekConstantWitness(
    (
      arguments_[0] as Extract<
        MidgardCekDirectValueWitness,
        { kind: "constant" }
      >
    ).witness,
  ).payload;
  const pt = decodeMidgardCekConstantWitness(
    (
      arguments_[1] as Extract<
        MidgardCekDirectValueWitness,
        { kind: "constant" }
      >
    ).witness,
  ).payload;
  if (!(sc instanceof DataList) || !(pt instanceof DataList)) return false;
  const pairs = Math.min(sc.list.length, pt.list.length);
  const maxPairs =
    tag === 92n
      ? MIDGARD_CEK_DIRECT_MSM_G1_MAX_PAIRS
      : MIDGARD_CEK_DIRECT_MSM_G2_MAX_PAIRS;
  return (
    pairs > maxPairs || sc.list.length > MIDGARD_CEK_DIRECT_MSM_MAX_SCALARS
  );
};

const modR = (s: bigint): bigint => ((s % BLS_R) + BLS_R) % BLS_R;

const accMsmBatch = (
  isG1: boolean,
  accBytes: Buffer,
  scalars: readonly bigint[],
  points: readonly Buffer[],
): Buffer => {
  if (points.length === 0) return accBytes;
  if (isG1) {
    let acc = bls12_381.G1.Point.fromBytes(accBytes);
    for (let i = 0; i < points.length; i += 1) {
      const s = modR(scalars[i]!);
      if (s === 0n) continue;
      const pt = bls12_381.G1.Point.fromBytes(points[i]!);
      if (!pt.is0()) acc = acc.add(pt.multiply(s));
    }
    return Buffer.from(acc.toBytes(true));
  }
  let acc = bls12_381.G2.Point.fromBytes(accBytes);
  for (let i = 0; i < points.length; i += 1) {
    const s = modR(scalars[i]!);
    if (s === 0n) continue;
    const pt = bls12_381.G2.Point.fromBytes(points[i]!);
    if (!pt.is0()) acc = acc.add(pt.multiply(s));
  }
  return Buffer.from(acc.toBytes(true));
};

const buildSuffixes = (
  summaries: readonly MidgardCekDataSummary[],
): MidgardCekDataSequenceSummary[] => {
  const out: MidgardCekDataSequenceSummary[] = [
    emptyMidgardCekDataListSummary(),
  ];
  for (let i = summaries.length - 1; i >= 0; i -= 1) {
    out.push(prependMidgardCekDataListSummary(summaries[i]!, out.at(-1)!));
  }
  return out.reverse();
};

export type MsmLoopExecution =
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

/** Executes `bls12_381_G1/G2_multiScalarMul` (92/93) and plans its `stagedMsmLoop` hops. */
export const executeMidgardCekMsmLoop = (
  store: MidgardCekSemanticStore,
  tag: 92n | 93n,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
): MsmLoopExecution => {
  const isG1 = tag === 92n;
  const scInfo = store.constant(roots[0]!, arguments_[0]!);
  const ptInfo = store.constant(roots[1]!, arguments_[1]!);
  const scNode = store.node(scInfo.dataRoot);
  const ptNode = store.node(ptInfo.dataRoot);
  if (scNode.kind !== "list" || ptNode.kind !== "list") {
    throw new Error("MSM loop requires list arguments");
  }
  const compactedArgs = arguments_.map(semanticizeMidgardCekDirectConstant);
  const totalScalars = scNode.itemsCount;
  const budget = computeMidgardCekBuiltinBudget(Number(tag), [
    totalScalars,
    0n,
  ]);

  const scLinks: MidgardCekDataListNode[] = [];
  const scalars: bigint[] = [];
  let at: Uint8Array = scNode.itemsRoot;
  for (let i = 0n; i < scNode.itemsCount; i += 1n) {
    const lnk = store.link(at);
    scLinks.push(lnk);
    scalars.push(store.integer(lnk.head));
    at = lnk.tail;
  }

  const badIndex = scalars.findIndex((s) =>
    outsideSignedBound(s, BLS_SCALAR_BOUND),
  );
  if (badIndex >= 0) {
    const hops: MidgardCekPlannedLoopHop[] = [];
    let cursor = 0;
    while (cursor <= badIndex) {
      const startOpt =
        cursor === 0
          ? some(new Constr(0, [totalScalars, hex(scNode.itemsRoot)]))
          : NONE;
      const dist = badIndex - cursor;
      if (dist <= FAILURE_SKIP_BATCH) {
        const skipLinks = scLinks
          .slice(cursor, badIndex)
          .map((l) => dataListNodeData(l) as Data);
        const targetLink = scLinks[badIndex]!;
        const targetNode = store.node(targetLink.head);
        const rawOpt =
          targetNode.memory >= 69n
            ? NONE
            : some(hex(encodeMidgardCekDataTreeInteger(scalars[badIndex]!)));
        const target = some(
          new Constr(0, [
            dataListNodeData(targetLink) as Data,
            dataNodeData(targetNode) as Data,
            rawOpt,
          ]),
        );
        hops.push(
          plannedLoopHop(
            badIndex + 1,
            new Constr(0, [startOpt, skipLinks, target]),
            null,
          ),
        );
        break;
      }
      const nextCursor = cursor + FAILURE_SKIP_BATCH;
      const skipLinks = scLinks
        .slice(cursor, nextCursor)
        .map((l) => dataListNodeData(l) as Data);
      const nextRoot = scLinks[nextCursor - 1]!.tail;
      const nextRem = totalScalars - BigInt(nextCursor);
      hops.push(
        plannedLoopHop(
          nextCursor,
          new Constr(0, [startOpt, skipLinks, NONE]),
          new Constr(0, [hex(nextRoot), nextRem, totalScalars]),
        ),
      );
      cursor = nextCursor;
    }
    return { kind: "failure", arguments: compactedArgs, budget, hops };
  }

  // Success path: collect compressed points and list suffixes.
  const ptBytes: Buffer[] = [];
  const ptSummaries: MidgardCekDataSummary[] = [];
  let ptAt: Uint8Array = ptNode.itemsRoot;
  for (let i = 0n; i < ptNode.itemsCount; i += 1n) {
    const lnk = store.link(ptAt);
    const node = store.node(lnk.head);
    if (node.kind !== "bytes") throw new Error("MSM point is not bytes");
    ptBytes.push(store.blob(node.bytesRoot));
    ptSummaries.push({
      root: lnk.head,
      cborLength: lnk.headCborLength,
      memory: lnk.headMemory,
    });
    ptAt = lnk.tail;
  }
  const scSummaries: MidgardCekDataSummary[] = scalars.map((val) => {
    const node = buildMidgardCekDataIntegerNode(val, midgardCekFlatRoot);
    return {
      root: hashMidgardCekDataNode(node),
      cborLength: node.cborLength,
      memory: node.memory,
    };
  });
  const scSuffixes = buildSuffixes(scSummaries);
  const ptSuffixes = buildSuffixes(ptSummaries);

  const batchSize = isG1 ? G1_BATCH_SIZE : G2_BATCH_SIZE;
  let acc = isG1 ? G1_INFINITY : G2_INFINITY;
  const hops: MidgardCekPlannedLoopHop[] = [];

  if (scalars.length === 0) {
    const startOpt = some(
      new Constr(0, [
        0n,
        hex(scNode.itemsRoot),
        ptNode.itemsCount,
        hex(ptNode.itemsRoot),
      ]),
    );
    hops.push(
      plannedLoopHop(
        0,
        new Constr(0, [
          startOpt,
          [],
          seqSummaryData(scSuffixes[0]!),
          [],
          seqSummaryData(ptSuffixes[0]!),
        ]),
        null,
      ),
    );
  } else {
    let cursor = 0;
    let ptCursor = 0;
    while (cursor < scalars.length) {
      const startOpt =
        cursor === 0
          ? some(
              new Constr(0, [
                totalScalars,
                hex(scNode.itemsRoot),
                ptNode.itemsCount,
                hex(ptNode.itemsRoot),
              ]),
            )
          : NONE;
      const takeSc = Math.min(batchSize, scalars.length - cursor);
      const takePt = Math.min(takeSc, ptBytes.length - ptCursor);
      const scBatch = scalars.slice(cursor, cursor + takeSc);
      const ptBatch = ptBytes.slice(ptCursor, ptCursor + takePt);
      acc = accMsmBatch(isG1, acc, scBatch, ptBatch);
      const nextCursor = cursor + takeSc;
      const nextPtCursor = ptCursor + takePt;
      const scTail = scSuffixes[nextCursor]!;
      const ptTail = ptSuffixes[nextPtCursor]!;
      const isLast = nextCursor === scalars.length;
      hops.push(
        plannedLoopHop(
          nextCursor,
          new Constr(0, [
            startOpt,
            scBatch,
            seqSummaryData(scTail),
            ptBatch.map((b) => hex(b)),
            seqSummaryData(ptTail),
          ]),
          isLast
            ? null
            : new Constr(0, [
                hex(scTail.root),
                BigInt(scalars.length - nextCursor),
                hex(ptTail.root),
                BigInt(ptBytes.length - nextPtCursor),
                hex(acc),
                totalScalars,
              ]),
        ),
      );
      cursor = nextCursor;
      ptCursor = nextPtCursor;
    }
  }

  const resType: MidgardCekConstantType = Object.freeze({
    kind: isG1 ? "blsG1" : "blsG2",
  });
  const added = store.addConstant(
    resType,
    store.addDataNode(buildMidgardCekDataBytesNode(acc, store.addBlob)),
    () => encodeCardanoBytes(acc),
  );
  const result = semanticizeMidgardCekDirectConstant(added.result);
  return {
    kind: "success",
    arguments: compactedArgs,
    result,
    root: added.root,
    budget,
    hops,
  };
};
