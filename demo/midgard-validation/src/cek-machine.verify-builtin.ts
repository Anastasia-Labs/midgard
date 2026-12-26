import {
  hashMidgardCekMachineState,
  MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
  type MidgardCekMachineState,
} from "@al-ft/midgard-core";

import { verifyBlsFinalStagedStep } from "./cek-bls-final-loop.js";
import {
  evaluateMidgardCekBlsFinal,
  evaluateMidgardCekDirectBuiltin,
  hashMidgardCekDirectValueWitness,
  midgardCekDirectBuiltinBudget,
  type MidgardCekDirectValueWitness,
  verifyMidgardCekBlsFinal,
  verifyMidgardCekBuiltinTypeFailure,
  verifyMidgardCekDirectBuiltin,
  verifyMidgardCekDirectBuiltinFailure,
} from "./cek-builtin.js";
import {
  computeMidgardCekBuiltinBudget,
  type MidgardCekBuiltinBudget,
} from "./cek-cost.js";
import { verifyPv11LoopStep } from "./cek-executor.pv11-loops.js";
import { verifySemanticPair } from "./cek-machine.data-node-topology-matches.js";
import {
  errorSuccessor,
  exactState,
  midgardCekBuiltinArgumentCount,
  sameState,
} from "./cek-machine.midgard-cek-builtin-argument-count.js";
import {
  type MidgardCekCoreStepWitness,
  MidgardCekErrorCodes,
  type MidgardCekSemanticBuiltinWitness,
} from "./cek-machine.midgard-cek-core-step-witness.js";
import {
  builtinRootMatches,
  constantParts,
  verifyCaseApply,
  verifyCaseSelect,
} from "./cek-machine.verify-case-select.js";
import { verifyCompute } from "./cek-machine.verify-compute.js";
import { verifyLookup } from "./cek-machine.verify-lookup.js";
import { verifyMapConversionStart } from "./cek-machine.verify-map-conversion-start.js";
import { verifyReturn } from "./cek-machine.verify-return.js";
import { verifySemanticBuiltinControl } from "./cek-machine.verify-semantic-builtin-control.js";
import { verifySemanticData } from "./cek-machine.verify-semantic-data.js";
import {
  verifyExpModSuccess,
  verifySemanticBuiltinFailure,
} from "./cek-machine.verify-semantic-failures.js";
import {
  verifySemanticArraySelect,
  verifySemanticChooseData,
  verifySemanticList,
  verifySemanticTrace,
} from "./cek-machine.verify-semantic-list.js";
import { verifySemanticMemoryBuiltinStep } from "./cek-semantic-memory-loop.js";
import { verifyMidgardCekSerialiseBuiltin } from "./cek-serialise-builtin.js";
import { midgardCekStagedBuiltinBudget } from "./cek-staged-builtin.budget.js";
import { midgardCekStagedBuiltinFailureBudget } from "./cek-staged-builtin.failure.js";
import type { MidgardCekStagedBuiltinMaterial } from "./cek-staged-builtin.material.js";
import {
  midgardCekPlaceholderStaging,
  midgardCekStagedReferenceInputs,
  stageMidgardCekStagedBuiltinMaterial,
} from "./cek-staged-builtin.material.js";
import { verifyMidgardCekStagedBuiltin } from "./cek-staged-builtin.verify.js";
import { verifyMidgardCekWriteBitsStep } from "./cek-write-bits-builtin.js";

const verifySemanticBuiltin = (
  tag: bigint,
  pre: MidgardCekMachineState,
  arguments_: readonly MidgardCekDirectValueWitness[],
  result: MidgardCekDirectValueWitness,
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (!builtinRootMatches(pre, tag, arguments_)) return false;
  if (tag === 28n) return verifySemanticTrace(arguments_, result, material);
  if (tag === 29n || tag === 30n) {
    return verifySemanticPair(tag, arguments_, result, material);
  }
  if (tag >= 31n && tag <= 35n) {
    return verifySemanticList(tag, arguments_, result, material);
  }
  if (tag === 36n) {
    return verifySemanticChooseData(arguments_, result, material);
  }
  if (tag === 87n) return verifyExpModSuccess(arguments_, result, material);
  if (tag === 89n || tag === 90n) {
    return verifySemanticArraySelect(tag, arguments_, result, material);
  }
  return (
    ((tag >= 37n && tag <= 50n && tag !== 38n && tag !== 43n) || tag === 98n) &&
    verifySemanticData(tag, arguments_, result, material)
  );
};

/**
 * A staged step read against the staging outputs its material names, each
 * holding its run of the witness's staged operands. A step not yet staged
 * is read as staged on placeholder outputs.
 */
const stagedMaterial = (witness: {
  readonly material: MidgardCekStagedBuiltinMaterial;
  readonly stagedOperands: readonly Uint8Array[];
}) => {
  const staged =
    witness.material.runs.operands.length === witness.stagedOperands.length
      ? witness.material
      : stageMidgardCekStagedBuiltinMaterial(
          witness.material,
          witness.stagedOperands,
          midgardCekPlaceholderStaging(witness.stagedOperands),
        );
  return {
    staged,
    referenceInputs: midgardCekStagedReferenceInputs(
      staged,
      witness.stagedOperands,
    ),
  };
};

const verifyStagedBuiltin = (
  witness: Extract<
    MidgardCekCoreStepWitness,
    { readonly kind: "executeBuiltinStaged" }
  >,
): boolean => {
  const { staged, referenceInputs } = stagedMaterial(witness);
  return verifyMidgardCekStagedBuiltin(
    witness.tag,
    witness.arguments,
    witness.result,
    staged,
    referenceInputs,
  );
};

const verifyStagedBuiltinFailure = (
  witness: Extract<
    MidgardCekCoreStepWitness,
    { readonly kind: "executeBuiltinStagedFailure" }
  >,
): MidgardCekBuiltinBudget | null => {
  const { staged, referenceInputs } = stagedMaterial(witness);
  return midgardCekStagedBuiltinFailureBudget(
    witness.tag,
    witness.arguments,
    staged,
    referenceInputs,
  );
};

const semanticBuiltinBudget = (
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
  result: MidgardCekDirectValueWitness,
): MidgardCekBuiltinBudget => {
  if (tag === 90n && arguments_[0]?.kind === "semanticConstant") {
    const parts = constantParts(result);
    if (parts === null) throw new Error("listToArray semantic result missing");
    return computeMidgardCekBuiltinBudget(90, [parts.memory]);
  }
  return midgardCekDirectBuiltinBudget(tag, arguments_);
};

const CHARGED_SEMANTIC_FAILURE_TAGS = new Set<bigint>([
  56n,
  60n,
  63n,
  67n,
  87n,
]);

const builtinReturnState = (
  pre: MidgardCekMachineState,
  result: MidgardCekDirectValueWitness,
  budget: MidgardCekBuiltinBudget,
): MidgardCekMachineState =>
  exactState(pre, {
    mode: "return",
    focusRoot: hashMidgardCekDirectValueWitness(result),
    environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
    continuationRoot: pre.continuationRoot,
    auxiliary: 0n,
    cpuDelta: budget.cpu,
    memoryDelta: budget.memory,
  });

const verifyBuiltin = (
  pre: MidgardCekMachineState,
  post: MidgardCekMachineState,
  witness: MidgardCekCoreStepWitness,
): boolean => {
  if (witness.kind === "startBuiltinMapConversion") {
    return verifyMapConversionStart(pre, post, witness);
  }
  if (witness.kind === "executeBuiltinSemantic") {
    if (
      !verifySemanticBuiltin(
        witness.tag,
        pre,
        witness.arguments,
        witness.result,
        witness.material,
      )
    ) {
      return false;
    }
    const budget = semanticBuiltinBudget(
      witness.tag,
      witness.arguments,
      witness.result,
    );
    return sameState(post, builtinReturnState(pre, witness.result, budget));
  }
  if (witness.kind === "executeBuiltinSemanticMemory") {
    return verifySemanticMemoryBuiltinStep(pre, post, witness);
  }
  if (
    witness.kind === "executeBuiltinPv11Loop" ||
    witness.kind === "executeBuiltinPv11LoopFailure"
  ) {
    return verifyPv11LoopStep(pre, post, witness);
  }
  if (witness.kind === "executeBuiltinBlsFinalStaged") {
    return verifyBlsFinalStagedStep(pre, post, witness);
  }
  if (
    witness.kind === "executeBuiltinStaged" ||
    witness.kind === "executeBuiltinSerialise"
  ) {
    const tag = witness.kind === "executeBuiltinStaged" ? witness.tag : 51n;
    if (
      !builtinRootMatches(pre, tag, witness.arguments) ||
      !(witness.kind === "executeBuiltinStaged"
        ? verifyStagedBuiltin(witness)
        : verifyMidgardCekSerialiseBuiltin(witness))
    ) {
      return false;
    }
    const budget = midgardCekStagedBuiltinBudget(
      tag,
      witness.arguments,
      witness.result,
    );
    return sameState(post, builtinReturnState(pre, witness.result, budget));
  }
  if (witness.kind === "executeBuiltinSemanticFailure") {
    if (
      !verifySemanticBuiltinFailure(
        witness.tag,
        pre,
        witness.arguments,
        witness.material,
      )
    ) {
      return false;
    }
    const budget = CHARGED_SEMANTIC_FAILURE_TAGS.has(witness.tag)
      ? midgardCekDirectBuiltinBudget(witness.tag, witness.arguments)
      : undefined;
    return sameState(
      post,
      errorSuccessor(pre, MidgardCekErrorCodes.BuiltinFailure, budget),
    );
  }
  if (
    witness.kind === "executeBuiltinWriteBits" ||
    witness.kind === "executeBuiltinWriteBitsFailure"
  )
    return verifyMidgardCekWriteBitsStep(pre, post, witness);
  if (witness.kind === "executeBuiltinStagedFailure") {
    // The staged failure hop charges a division by zero of a dividend of
    // 4,096 words in the range, and nothing for its other failures.
    if (
      BigInt(witness.arguments.length) !==
        midgardCekBuiltinArgumentCount(witness.tag) ||
      !builtinRootMatches(pre, witness.tag, witness.arguments)
    ) {
      return false;
    }
    const budget = verifyStagedBuiltinFailure(witness);
    return (
      budget !== null &&
      sameState(
        post,
        errorSuccessor(pre, MidgardCekErrorCodes.BuiltinFailure, budget),
      )
    );
  }
  if (witness.kind === "executeBuiltinTypeFailure") {
    return (
      verifyMidgardCekBuiltinTypeFailure(
        witness.tag,
        pre.focusRoot,
        witness.arguments,
      ) &&
      sameState(post, errorSuccessor(pre, MidgardCekErrorCodes.BuiltinFailure))
    );
  }
  if (witness.kind === "executeBuiltinBlsFinal") {
    if (
      !verifyMidgardCekBlsFinal(
        pre.focusRoot,
        witness.leftRoot,
        witness.rightRoot,
        witness.leftExpression,
        witness.rightExpression,
        witness.result,
      )
    ) {
      return false;
    }
    const evaluated = evaluateMidgardCekBlsFinal(
      witness.leftRoot,
      witness.rightRoot,
      witness.leftExpression,
      witness.rightExpression,
    );
    return sameState(
      post,
      builtinReturnState(pre, witness.result, evaluated.budget),
    );
  }
  if (witness.kind === "executeBuiltinDirect") {
    if (
      !verifyMidgardCekDirectBuiltin(
        witness.tag,
        pre.focusRoot,
        witness.arguments,
        witness.result,
      )
    ) {
      return false;
    }
    const budget = semanticBuiltinBudget(
      witness.tag,
      witness.arguments,
      witness.result,
    );
    return sameState(post, builtinReturnState(pre, witness.result, budget));
  }
  if (witness.kind === "executeBuiltinFailure") {
    if (
      !verifyMidgardCekDirectBuiltinFailure(
        witness.tag,
        pre.focusRoot,
        witness.arguments,
      )
    ) {
      return false;
    }
    const evaluated = evaluateMidgardCekDirectBuiltin(
      witness.tag,
      witness.arguments,
    );
    if (evaluated.kind !== "failure") return false;
    return sameState(
      post,
      errorSuccessor(
        pre,
        MidgardCekErrorCodes.BuiltinFailure,
        evaluated.budget,
      ),
    );
  }
  return false;
};

/**
 * Mirrors the on-chain structural CEK one-step verifier. The authenticated
 * zero-cost runtime-type failures and direct semantic success/failure rules
 * are active. BLS final verification retains its dedicated expression
 * witness path and remains separate from the direct evaluator.
 */
export const verifyMidgardCekCoreStep = (
  pre: MidgardCekMachineState,
  post: MidgardCekMachineState,
  witness: MidgardCekCoreStepWitness,
): boolean => {
  try {
    // Hashing validates every state field's exact width and numeric range.
    hashMidgardCekMachineState(pre);
    hashMidgardCekMachineState(post);
    if (pre.executionIndex !== post.executionIndex) return false;
    switch (pre.mode) {
      case "compute":
        return verifyCompute(pre, post, witness);
      case "lookup":
        return verifyLookup(pre, post, witness);
      case "return":
        return verifyReturn(pre, post, witness);
      case "caseSelect":
        return verifyCaseSelect(pre, post, witness);
      case "caseApply":
        return verifyCaseApply(pre, post, witness);
      case "builtin":
        return verifyBuiltin(pre, post, witness);
      case "semanticBuiltin":
        return verifySemanticBuiltinControl(pre, post, witness);
      case "haltSuccess":
      case "haltError":
        return false;
    }
  } catch {
    return false;
  }
};
