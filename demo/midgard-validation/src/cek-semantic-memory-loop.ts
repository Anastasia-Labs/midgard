/**
 * Off-chain planner & verifier for `cek_core_semantic_memory_loop` (slot 18
 * for nested `fstPair`/`sndPair`/`headList`/`tailList`, core group 15 for
 * nested PV11 `ReturnCaseConstant`).
 *
 * Mirrors `Midgard.Lib.Cek.Staged.SemanticMemory.padvanceSemanticMemory`.
 */
import {
  hashMidgardCekContinuationFrame,
  hashMidgardCekSequenceNode,
  MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
  MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
  type MidgardCekDataListNode,
  type MidgardCekDataNode,
  type MidgardCekMachineState,
} from "@al-ft/midgard-core";
import { Constr, type Data } from "@lucid-evolution/lucid";

import { sameBytes } from "./bytes.js";
import type { Bytes } from "./cek-builtin.argument-kinds.js";
import {
  hashMidgardCekDirectValueWitness,
  midgardCekDirectBuiltinBudget,
} from "./cek-builtin.js";
import { dataListNodeData, dataNodeData } from "./cek-data.data-node-data.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import {
  exactState,
  sameState,
} from "./cek-machine.midgard-cek-builtin-argument-count.js";
import type { MidgardCekCoreStepWitness } from "./cek-machine.midgard-cek-core-step-witness.js";
import {
  builtinRootMatches,
  constantParts,
  type DataSummary,
} from "./cek-machine.verify-case-select.js";
import { listDataSummary } from "./cek-machine.verify-semantic-builtin-control.js";
import {
  listElemTypeCbor,
  type MidgardCekPlannedLoopHop,
  pairSplitTypeCbor,
  planMemFoldBatches,
  plannedLoopHop,
  summaryData,
} from "./cek-semantic-memory-fold.js";

export {
  directNodeMem,
  EMPTY_MEM_STACK_ROOT,
  hashMemStackNode,
  listElemTypeCbor,
  MAX_MEM_STEPS_PER_HOP,
  type MemFoldBatch,
  type MidgardCekPlannedLoopHop,
  pairSplitTypeCbor,
  planMemFoldBatches,
  plannedLoopHop,
  summaryData,
  trySummaryMemFromLink,
} from "./cek-semantic-memory-fold.js";

const NONE: Data = new Constr(1, []);
const some = (d: Data): Data => new Constr(0, [d]);
const hex = (b: Uint8Array): string => Buffer.from(b).toString("hex");

const startLinksFor = (
  store: MidgardCekSemanticStore,
  srcRoot: Bytes,
  isPair: boolean,
): {
  readonly srcNode: MidgardCekDataNode;
  readonly links: readonly MidgardCekDataListNode[];
} => {
  const srcNode = store.node(srcRoot);
  if (isPair) {
    if (srcNode.kind !== "constrSmall" || srcNode.fieldsCount !== 2n) {
      throw new Error("semanticMemoryLoop: expected canonical pair node");
    }
    const link1 = store.link(srcNode.fieldsRoot);
    const link2 = store.link(link1.tail);
    return { srcNode, links: [link1, link2] };
  }
  if (srcNode.kind !== "list" || srcNode.itemsCount === 0n) {
    throw new Error("semanticMemoryLoop: expected non-empty list node");
  }
  return { srcNode, links: [store.link(srcNode.itemsRoot)] };
};

/** Plans Mode A (arm 31 slot 18) hops for nested `29/30/33/34`. */
export const planSemanticMemoryBuiltinHops = (
  store: MidgardCekSemanticStore,
  tag: 29n | 30n | 33n | 34n,
  srcRoot: Bytes,
  srcTypeCbor: Uint8Array,
): {
  readonly hops: readonly MidgardCekPlannedLoopHop[];
  readonly foldedMem: bigint;
} => {
  const isPair = tag === 29n || tag === 30n;
  const { srcNode, links } = startLinksFor(store, srcRoot, isPair);
  let targetTc: Buffer;
  let targetSummary: DataSummary;
  if (isPair) {
    const [tc1, tc2] = pairSplitTypeCbor(srcTypeCbor);
    const lnk = tag === 29n ? links[0]! : links[1]!;
    targetTc = tag === 29n ? tc1 : tc2;
    targetSummary = {
      root: lnk.head,
      cborLength: lnk.headCborLength,
      memory: lnk.headMemory,
    };
  } else {
    const lnk = links[0]!;
    targetTc = listElemTypeCbor(srcTypeCbor);
    targetSummary = {
      root: lnk.head,
      cborLength: lnk.headCborLength,
      memory: lnk.headMemory,
    };
  }
  const batches = planMemFoldBatches(store, targetTc, targetSummary.root);
  const startData = some(
    new Constr(0, [
      dataNodeData(srcNode) as Data,
      links.map((l) => dataListNodeData(l) as Data),
    ]),
  );
  let cursor = 0;
  const hops = batches.map((batch, index): MidgardCekPlannedLoopHop => {
    cursor += batch.steps;
    const isLast = index === batches.length - 1;
    return plannedLoopHop(
      cursor,
      new Constr(0, [index === 0 ? startData : NONE, [...batch.ops]]),
      isLast
        ? null
        : new Constr(0, [
            hex(targetTc),
            summaryData(targetSummary),
            hex(batch.stackRoot),
            BigInt(batch.stackDepth),
            batch.accMem,
          ]),
    );
  });
  return { hops, foldedMem: batches.at(-1)!.accMem };
};

/** Plans Mode B (arm 41 group 15) hops for nested `ReturnCaseConstant`. */
export const planCaseConstantMemoryHops = (
  store: MidgardCekSemanticStore,
  srcRoot: Bytes,
  srcTypeCbor: Uint8Array,
): {
  readonly hops: readonly MidgardCekPlannedLoopHop[];
  readonly firstMem: bigint;
} => {
  const isPair = srcTypeCbor[1] === 6;
  const { srcNode, links } = startLinksFor(store, srcRoot, isPair);
  let tc1: Buffer;
  let sum1: DataSummary;
  let tc2: Buffer;
  let sum2: DataSummary;
  if (isPair) {
    [tc1, tc2] = pairSplitTypeCbor(srcTypeCbor);
    const [l1, l2] = links as [MidgardCekDataListNode, MidgardCekDataListNode];
    sum1 = {
      root: l1.head,
      cborLength: l1.headCborLength,
      memory: l1.headMemory,
    };
    sum2 = {
      root: l2.head,
      cborLength: l2.headCborLength,
      memory: l2.headMemory,
    };
  } else {
    const l1 = links[0]!;
    tc1 = listElemTypeCbor(srcTypeCbor);
    sum1 = {
      root: l1.head,
      cborLength: l1.headCborLength,
      memory: l1.headMemory,
    };
    tc2 = Buffer.from(srcTypeCbor);
    sum2 = listDataSummary({
      root: l1.tail,
      length: l1.length - 1n,
      payloadCborLength: l1.payloadCborLength - l1.headCborLength,
      memory: l1.memory - l1.headMemory,
    });
  }
  const batches = planMemFoldBatches(store, tc1, sum1.root);
  const startData = some(
    new Constr(0, [
      dataNodeData(srcNode) as Data,
      links.map((l) => dataListNodeData(l) as Data),
    ]),
  );
  let cursor = 0;
  const hops = batches.map((batch, index): MidgardCekPlannedLoopHop => {
    cursor += batch.steps;
    const isLast = index === batches.length - 1;
    return plannedLoopHop(
      cursor,
      new Constr(0, [index === 0 ? startData : NONE, [...batch.ops]]),
      isLast
        ? null
        : new Constr(1, [
            hex(tc1),
            summaryData(sum1),
            hex(batch.stackRoot),
            BigInt(batch.stackDepth),
            batch.accMem,
            hex(tc2),
            summaryData(sum2),
          ]),
    );
  });
  return { hops, firstMem: batches.at(-1)!.accMem };
};

/** Verifies an arm-31 slot-18 `executeBuiltinSemanticMemory` step. */
export const verifySemanticMemoryBuiltinStep = (
  pre: MidgardCekMachineState,
  post: MidgardCekMachineState,
  witness: Extract<
    MidgardCekCoreStepWitness,
    { readonly kind: "executeBuiltinSemanticMemory" }
  >,
): boolean => {
  if (
    witness.hops.length === 0 ||
    witness.hops.at(-1)!.stateCbor !== null ||
    !builtinRootMatches(pre, witness.tag, witness.arguments)
  ) {
    return false;
  }
  const budget = midgardCekDirectBuiltinBudget(witness.tag, witness.arguments);
  return sameState(
    post,
    exactState(pre, {
      mode: "return",
      focusRoot: hashMidgardCekDirectValueWitness(witness.result),
      environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
      continuationRoot: pre.continuationRoot,
      auxiliary: 0n,
      cpuDelta: budget.cpu,
      memoryDelta: budget.memory,
    }),
  );
};

/** Verifies a Mode-B arm-41 group-15 `returnCaseConstant` step (`Constr 1 []`). */
export const verifyCaseConstantMemoryLoopStep = (
  pre: MidgardCekMachineState,
  post: MidgardCekMachineState,
  witness: Extract<
    MidgardCekCoreStepWitness,
    { readonly kind: "returnCaseConstant" }
  >,
): boolean => {
  if (
    witness.scrutinee.kind !== "semanticConstant" ||
    witness.loopHops === undefined ||
    witness.loopHops.length === 0 ||
    witness.loopHops.at(-1)!.stateCbor !== null ||
    witness.loopValues === undefined
  ) {
    return false;
  }
  const srcParts = constantParts(witness.scrutinee);
  if (srcParts === null) return false;
  const [firstRoot, secondRoot] = witness.loopValues;
  const valuesRoot = hashMidgardCekSequenceNode({
    head: secondRoot,
    tail: hashMidgardCekSequenceNode({
      head: firstRoot,
      tail: MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
      length: 1n,
    }),
    length: 2n,
  });
  return (
    sameBytes(
      pre.focusRoot,
      hashMidgardCekDirectValueWitness(witness.scrutinee),
    ) &&
    sameBytes(
      pre.continuationRoot,
      hashMidgardCekContinuationFrame({
        kind: "case",
        branchesCount: witness.branchesCount,
        branchesRoot: witness.branchesRoot,
        environment: witness.capturedEnvironment,
        tail: witness.tail,
      }),
    ) &&
    sameState(
      post,
      exactState(pre, {
        mode: "caseSelect",
        focusRoot: witness.branchesRoot,
        environmentRoot: valuesRoot,
        continuationRoot: hashMidgardCekContinuationFrame({
          kind: "caseSelect",
          environment: witness.capturedEnvironment,
          tail: witness.tail,
          valuesCount: 2n,
        }),
        auxiliary: 0n,
      }),
    )
  );
};
