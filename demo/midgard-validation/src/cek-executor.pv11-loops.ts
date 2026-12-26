/**
 * Dispatch helpers for Wave-5 PV11 multi-hop loops, Mode-A `semanticMemoryLoop`
 * (slot 18), and Group-16 `stagedBlsFinalLoop` (tag 70), plus step-level
 * verification of PV11 loop witnesses.
 */
import {
  MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
  type MidgardCekMachineState,
} from "@al-ft/midgard-core";

import {
  blsFinalExceedsDirectCap,
  evaluateAndPlanBlsFinalStaged,
} from "./cek-bls-final-loop.js";
import type { Bytes } from "./cek-builtin.argument-kinds.js";
import {
  evaluateMidgardCekBlsFinal,
  hashMidgardCekDirectValueWitness,
  type MidgardCekBlsExpressionWitness,
  midgardCekDirectBuiltinBudget,
  type MidgardCekDirectValueWitness,
  semanticizeMidgardCekDirectConstant,
} from "./cek-builtin.js";
import type { MidgardCekBuiltinBudget } from "./cek-cost.js";
import { buildMidgardCekDataListNode } from "./cek-data-tree.js";
import { rootHex } from "./cek-executor.build-midgard-cek-execution-graph.js";
import { interceptCompactBlsOrExpMod } from "./cek-executor.semantic-failures.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import {
  constantMemoryFromPayloadNode,
  listMemoryIsReadFromNode,
} from "./cek-machine.data-node-topology-matches.js";
import {
  errorSuccessor,
  exactState,
  sameState,
} from "./cek-machine.midgard-cek-builtin-argument-count.js";
import {
  type MidgardCekCoreStepWitness,
  MidgardCekErrorCodes,
} from "./cek-machine.midgard-cek-core-step-witness.js";
import { builtinRootMatches } from "./cek-machine.verify-case-select.js";
import {
  executeMidgardCekMsmLoop,
  midgardCekMsmTakesLoop,
} from "./cek-pv11-msm-loop.js";
import { executeMidgardCekPv11SeqLoop } from "./cek-pv11-seq-loop.js";
import { executeMidgardCekPv11ValueCoinLoop } from "./cek-pv11-value-coin-loop.js";
import { executeMidgardCekPv11ValueMergeLoop } from "./cek-pv11-value-merge-loop.js";
import { executeMidgardCekPv11UnValueLoop } from "./cek-pv11-value-unvalue-loop.js";
import type { MidgardCekPlannedLoopHop } from "./cek-semantic-memory-fold.js";
import { planSemanticMemoryBuiltinHops } from "./cek-semantic-memory-loop.js";

export type Pv11LoopDispatchOutcome =
  | {
      readonly kind: "success";
      readonly witness: Extract<
        MidgardCekCoreStepWitness,
        { readonly kind: "executeBuiltinPv11Loop" }
      >;
      readonly resultRoot: Bytes;
      readonly budget: MidgardCekBuiltinBudget;
    }
  | {
      readonly kind: "failure";
      readonly witness: Extract<
        MidgardCekCoreStepWitness,
        { readonly kind: "executeBuiltinPv11LoopFailure" }
      >;
      readonly budget: MidgardCekBuiltinBudget;
    };

/** Routes Wave-5 PV11 multi-hop builtins (`88, 91..97, 99, 100`) to their loop
 * planners whenever arguments are compacted, exceed direct bounds, or hit
 * Trigger B (heavy equal-length MSM). Returns `null` to fall through to direct. */
export const executeMidgardCekPv11LoopStep = (
  store: MidgardCekSemanticStore,
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
  directFits: boolean,
): Pv11LoopDispatchOutcome | null => {
  const needsLoop =
    !directFits || arguments_.some((arg) => arg.kind !== "constant");
  let exec:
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
      }
    | null = null;
  let loopTag:
    | 88n
    | 91n
    | 92n
    | 93n
    | 94n
    | 95n
    | 96n
    | 97n
    | 99n
    | 100n
    | null = null;

  if (tag === 92n || tag === 93n) {
    if (!midgardCekMsmTakesLoop(tag, arguments_, directFits)) return null;
    loopTag = tag;
    exec = executeMidgardCekMsmLoop(store, tag, arguments_, roots);
  } else if (tag === 88n || tag === 91n) {
    if (!needsLoop) return null;
    loopTag = tag;
    exec = executeMidgardCekPv11SeqLoop(store, tag, arguments_, roots);
  } else if (tag === 94n || tag === 95n || tag === 100n) {
    if (!needsLoop) return null;
    loopTag = tag;
    exec = executeMidgardCekPv11ValueCoinLoop(store, tag, arguments_, roots);
  } else if (tag === 96n || tag === 97n) {
    if (!needsLoop) return null;
    loopTag = tag;
    exec = executeMidgardCekPv11ValueMergeLoop(store, tag, arguments_, roots);
  } else if (tag === 99n) {
    if (!needsLoop) return null;
    loopTag = tag;
    exec = executeMidgardCekPv11UnValueLoop(store, arguments_, roots);
  }
  if (exec === null || loopTag === null) return null;
  if (exec.kind === "failure") {
    if (loopTag === 88n || loopTag === 95n) {
      throw new Error(`builtin ${loopTag.toString()} cannot fail`);
    }
    return {
      kind: "failure",
      budget: exec.budget,
      witness: {
        kind: "executeBuiltinPv11LoopFailure",
        tag: loopTag,
        arguments: exec.arguments,
        hops: exec.hops,
        budget: exec.budget,
      },
    };
  }
  return {
    kind: "success",
    resultRoot: exec.root,
    budget: exec.budget,
    witness: {
      kind: "executeBuiltinPv11Loop",
      tag: loopTag,
      arguments: exec.arguments,
      result: exec.result,
      hops: exec.hops,
      budget: exec.budget,
    },
  };
};

/** Combined Wave-5 PV11 loop + Wave-6b compact BLS/expMod dispatch. */
export const dispatchPv11OrCompactBuiltin = (
  store: MidgardCekSemanticStore,
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
  directFits: () => boolean,
):
  | {
      readonly kind: "handled";
      readonly witness: MidgardCekCoreStepWitness;
      readonly budget: MidgardCekBuiltinBudget;
      readonly resultRoot?: Bytes;
    }
  | {
      readonly kind: "reveal";
      readonly arguments: readonly MidgardCekDirectValueWitness[];
    }
  | null => {
  const isPv11Loop =
    tag === 88n || (tag >= 91n && tag <= 97n) || tag === 99n || tag === 100n;
  const isCompactBlsOrExpMod =
    tag === 56n || tag === 59n || tag === 63n || tag === 66n || tag === 87n;
  if (!isPv11Loop && !isCompactBlsOrExpMod) return null;
  const fits = directFits();
  if (isPv11Loop) {
    const pv11 = executeMidgardCekPv11LoopStep(
      store,
      tag,
      arguments_,
      roots,
      fits,
    );
    if (pv11 !== null) {
      return pv11.kind === "failure"
        ? { kind: "handled", witness: pv11.witness, budget: pv11.budget }
        : {
            kind: "handled",
            witness: pv11.witness,
            budget: pv11.budget,
            resultRoot: pv11.resultRoot,
          };
    }
    return null;
  }
  const intercepted = interceptCompactBlsOrExpMod(
    store,
    tag,
    arguments_,
    roots,
    fits,
  );
  if (intercepted?.kind === "handled") {
    return intercepted.outcome === "failure"
      ? {
          kind: "handled",
          witness: intercepted.witness,
          budget: intercepted.budget,
        }
      : {
          kind: "handled",
          witness: intercepted.witness,
          budget: intercepted.budget,
          resultRoot: intercepted.resultRoot,
        };
  }
  return intercepted;
};

/** Records authenticated BLS Miller loop / multiplication DAG expressions. */
export const recordBlsDirectExpression = (
  tag: bigint,
  directArguments: readonly MidgardCekDirectValueWitness[],
  result: MidgardCekDirectValueWitness,
  blsExpressions: Map<string, MidgardCekBlsExpressionWitness>,
): void => {
  if (tag === 68n) {
    const [left, right] = directArguments;
    if (
      result.kind !== "blsMillerLoop" ||
      left?.kind !== "constant" ||
      right?.kind !== "constant"
    ) {
      throw new Error("CEK millerLoop returned an invalid expression value");
    }
    blsExpressions.set(
      rootHex(result.expressionRoot),
      Object.freeze({
        kind: "millerLoop",
        g1: left.witness,
        g2: right.witness,
      }),
    );
  } else if (tag === 69n) {
    const [left, right] = directArguments;
    if (
      result.kind !== "blsMillerLoop" ||
      left?.kind !== "blsMillerLoop" ||
      right?.kind !== "blsMillerLoop"
    ) {
      throw new Error("CEK mulMlResult returned an invalid expression value");
    }
    const leftExpression = blsExpressions.get(rootHex(left.expressionRoot));
    const rightExpression = blsExpressions.get(rootHex(right.expressionRoot));
    if (leftExpression === undefined || rightExpression === undefined) {
      throw new Error(
        "CEK mulMlResult is missing an authenticated child expression",
      );
    }
    blsExpressions.set(
      rootHex(result.expressionRoot),
      Object.freeze({
        kind: "multiply",
        left: leftExpression,
        right: rightExpression,
      }),
    );
  }
};

/** Handles Mode-A `semanticMemoryLoop` (arm 31 slot 18, `Constr 1 []`) when a
 * compacted `fstPair`/`sndPair`/`headList`/`tailList` operates on a nested type
 * whose head/component memory cannot be read in O(1) from its payload node. */
export const tryExecuteSemanticMemoryBuiltin = (
  store: MidgardCekSemanticStore,
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
): {
  readonly witness: Extract<
    MidgardCekCoreStepWitness,
    { readonly kind: "executeBuiltinSemanticMemory" }
  >;
  readonly resultRoot: Bytes;
  readonly budget: MidgardCekBuiltinBudget;
} | null => {
  if (tag !== 29n && tag !== 30n && tag !== 33n && tag !== 34n) return null;
  const srcArg = arguments_[0];
  if (srcArg?.kind !== "semanticConstant") return null;
  const srcInfo = store.constant(roots[0]!, srcArg);
  const srcNode = store.node(srcInfo.dataRoot);

  if (tag === 33n || tag === 34n) {
    if (
      srcInfo.type.kind !== "list" ||
      srcNode.kind !== "list" ||
      srcNode.itemsCount === 0n ||
      listMemoryIsReadFromNode(srcInfo.type.element)
    ) {
      return null;
    }
    const firstLink = store.link(srcNode.itemsRoot);
    const { hops } = planSemanticMemoryBuiltinHops(
      store,
      tag,
      srcInfo.dataRoot,
      srcArg.witness.typeCbor,
    );
    const added =
      tag === 33n
        ? store.addConstant(srcInfo.type.element, firstLink.head)
        : store.addConstant(
            srcInfo.type,
            store.addDataNode(
              buildMidgardCekDataListNode(
                store.items(firstLink.tail, srcNode.itemsCount - 1n),
              ),
            ),
          );
    const result = semanticizeMidgardCekDirectConstant(added.result);
    return {
      witness: {
        kind: "executeBuiltinSemanticMemory",
        tag,
        arguments: [srcArg],
        result,
        hops,
      },
      resultRoot: added.root,
      budget: midgardCekDirectBuiltinBudget(tag, [srcArg]),
    };
  }

  if (
    srcInfo.type.kind !== "pair" ||
    srcNode.kind !== "constrSmall" ||
    srcNode.constructor !== 0n ||
    srcNode.fieldsCount !== 2n
  ) {
    return null;
  }
  const link1 = store.link(srcNode.fieldsRoot);
  const link2 = store.link(link1.tail);
  const firstNode = store.node(link1.head);
  const secondNode = store.node(link2.head);
  if (
    constantMemoryFromPayloadNode(srcInfo.type.first, firstNode) !== null &&
    constantMemoryFromPayloadNode(srcInfo.type.second, secondNode) !== null
  ) {
    return null;
  }
  const { hops } = planSemanticMemoryBuiltinHops(
    store,
    tag,
    srcInfo.dataRoot,
    srcArg.witness.typeCbor,
  );
  const added = store.addConstant(
    tag === 29n ? srcInfo.type.first : srcInfo.type.second,
    tag === 29n ? link1.head : link2.head,
  );
  const result = semanticizeMidgardCekDirectConstant(added.result);
  return {
    witness: {
      kind: "executeBuiltinSemanticMemory",
      tag,
      arguments: [srcArg],
      result,
      hops,
    },
    resultRoot: added.root,
    budget: midgardCekDirectBuiltinBudget(tag, [srcArg]),
  };
};

/** Executes `bls12_381_finalVerify` (70), choosing direct (<= 20 leaves &
 * <= 20 depth) or Group-16 `stagedBlsFinalLoop` when over cap. */
export const executeBlsFinalStep = (
  directArguments: readonly MidgardCekDirectValueWitness[],
  blsExpressions: ReadonlyMap<string, MidgardCekBlsExpressionWitness>,
  addDirectResult: (result: MidgardCekDirectValueWitness) => Bytes,
): {
  readonly witness: Extract<
    MidgardCekCoreStepWitness,
    { readonly kind: "executeBuiltinBlsFinal" | "executeBuiltinBlsFinalStaged" }
  >;
  readonly resultRoot: Bytes;
  readonly budget: MidgardCekBuiltinBudget;
} => {
  const left = directArguments[0];
  const right = directArguments[1];
  if (left?.kind !== "blsMillerLoop" || right?.kind !== "blsMillerLoop") {
    throw new Error(
      "CEK BLS finalVerify requires two authenticated expression values",
    );
  }
  const leftExpression = blsExpressions.get(rootHex(left.expressionRoot));
  const rightExpression = blsExpressions.get(rootHex(right.expressionRoot));
  if (leftExpression === undefined || rightExpression === undefined) {
    throw new Error(
      "CEK BLS finalVerify is missing an authenticated expression witness",
    );
  }
  if (blsFinalExceedsDirectCap(leftExpression, rightExpression)) {
    const staged = evaluateAndPlanBlsFinalStaged(
      left.expressionRoot,
      right.expressionRoot,
      leftExpression,
      rightExpression,
    );
    return {
      witness: {
        kind: "executeBuiltinBlsFinalStaged",
        leftRoot: left.expressionRoot,
        rightRoot: right.expressionRoot,
        result: staged.result,
        hops: staged.hops,
      },
      resultRoot: addDirectResult(staged.result),
      budget: staged.budget,
    };
  }
  const evaluated = evaluateMidgardCekBlsFinal(
    left.expressionRoot,
    right.expressionRoot,
    leftExpression,
    rightExpression,
  );
  return {
    witness: {
      kind: "executeBuiltinBlsFinal",
      leftRoot: left.expressionRoot,
      rightRoot: right.expressionRoot,
      leftExpression,
      rightExpression,
      result: evaluated.result,
    },
    resultRoot: addDirectResult(evaluated.result),
    budget: evaluated.budget,
  };
};

/** Verifies a Wave-5 PV11 multi-hop loop step (success or failure). */
export const verifyPv11LoopStep = (
  pre: MidgardCekMachineState,
  post: MidgardCekMachineState,
  witness: Extract<
    MidgardCekCoreStepWitness,
    {
      readonly kind: "executeBuiltinPv11Loop" | "executeBuiltinPv11LoopFailure";
    }
  >,
): boolean => {
  if (
    witness.hops.length === 0 ||
    witness.hops.at(-1)!.stateCbor !== null ||
    !builtinRootMatches(pre, witness.tag, witness.arguments)
  ) {
    return false;
  }
  if (witness.kind === "executeBuiltinPv11LoopFailure") {
    return sameState(
      post,
      errorSuccessor(pre, MidgardCekErrorCodes.BuiltinFailure, witness.budget),
    );
  }
  return sameState(
    post,
    exactState(pre, {
      mode: "return",
      focusRoot: hashMidgardCekDirectValueWitness(witness.result),
      environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
      continuationRoot: pre.continuationRoot,
      auxiliary: 0n,
      cpuDelta: witness.budget.cpu,
      memoryDelta: witness.budget.memory,
    }),
  );
};
