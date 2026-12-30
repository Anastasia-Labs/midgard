/** The one-step resolution of a thread of ours, planned from our own trace:
 * the step from the agreed state at `low_index` to our state after it, its
 * one-step argument (the transition and its auxiliary evidence), and the
 * resolver chain that step selects. The runner drives the CEK core steps
 * through their arm chains (one-step-core-chains.ts), a builtin's when the
 * deployment installs the builtin arms, the CEK script selections when the
 * deployment records scripts' decodes, the CEK context steps whose stage
 * verifies them in one hop when the deployment installs the context
 * resolution, and, when the deployment installs their resolution, the
 * canonical-decode steps whose item it carries inline and the steps of the
 * phases one-step-phase.ts names; any other step is reported as one the
 * runner does not drive, and its thread waits under the one-step-required
 * state, which raises the operator's alarm while our deadline runs. */
import { hashMidgardValidationMachineState } from "@al-ft/midgard-core";
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import type * as SDK from "@al-ft/midgard-sdk/da";
import { cekCoreGroup } from "@al-ft/midgard-sdk/fraud-proof";
import type { ValidationTraceSteps } from "@al-ft/midgard-validation/validation-machine";
import {
  buildValidationOneStepArgument,
  CekDecodeRecordRequiredError,
  type CekSelectionDecodeRecordResolver,
  type ValidationMachineFieldCarriageResolver,
} from "@al-ft/midgard-validation/validation-machine-data";
import { Constr, Data } from "@lucid-evolution/lucid";

import { plutusItemScriptDecode } from "../script-decode/item-record.js";
import type { ValidationTraceClaimMaterial } from "./claim-material.js";
import { commonOf, hashOneStepEvidence } from "./one-step-argument.js";
import {
  CANONICAL_DECODE_RESOLVER_INDEX,
  canonicalDecodeFieldCarriage,
  planValidationTraceCanonicalDecodeStep,
} from "./one-step-canonical-decode.js";
import {
  placeholderCarriageResolver,
  type ValidationTraceCarriedField,
} from "./one-step-carriage.js";
import {
  type CekCoreArmHops,
  cekCoreArmHops,
  isCekCoreBuiltinGroup,
  isCekCoreGroup,
} from "./one-step-core-chains.js";
import { isValidationTracePhase } from "./one-step-phase.js";
import {
  cacheOneStepPlan,
  cekStepUsesStaging,
  oneStepPlanBaseKey,
  oneStepPlanStagedKey,
  readCachedOneStepPlan,
  stagedOperandRunsOf,
  type ValidationTraceOneStepDrives,
  type ValidationTraceOneStepPlanning,
  type ValidationTraceSelectionPlan,
} from "./one-step-plan-cache.js";
import {
  planCarriedContextStep,
  planCarriedPhaseStep,
} from "./one-step-plan-carried.js";
import {
  stagedTraceOf,
  type ValidationTraceStagingLookup,
} from "./one-step-staged.js";
import { recordedSelectionOf } from "./selected-scripts.js";

export {
  hashOneStepEvidence,
  hashSerialisedData,
  type ValidationTraceCarriedStep,
  type ValidationTraceOneStepArgument,
} from "./one-step-argument.js";
export type {
  ValidationTraceCanonicalDecodePlan,
  ValidationTraceContextStepPlan,
  ValidationTraceCoreStepPlan,
  ValidationTraceOneStepDrives,
  ValidationTraceOneStepPlan,
  ValidationTraceOneStepPlanning,
  ValidationTracePhasePlan,
  ValidationTraceSelectionPlan,
} from "./one-step-plan-cache.js";

/** `resolver_index(Cek)` (validation-resolution-v1). */
export const CEK_RESOLVER_INDEX = 11;

/** The CEK execution selection's semantic resolver in the CEK group. */
export const CEK_SELECTION_SEMANTIC_RESOLVER_INDEX = 1;

/** The CEK context step's semantic resolver in the CEK group. */
export const CEK_CONTEXT_SEMANTIC_RESOLVER_INDEX = 2;

/** The CEK core step's semantic resolver in the CEK group. */
export const CEK_CORE_SEMANTIC_RESOLVER_INDEX = 3;

const constrOf = (cbor: string): Constr<Data> => {
  const data = Data.from(cbor);
  if (!(data instanceof Constr))
    throw new Error("validation-trace one-step evidence is not a constructor");
  return data;
};

/**
 * The one-step resolution of the step of our trace (in `material`) to our
 * successor hashing to `challengerHighHash`, from the agreed state hashing
 * to `agreedLowHash` when given (the step from `stateIndex` when given, else
 * the step to the state of ours with that hash); or why the runner does not
 * drive it. Throws when our trace holds no such step.
 */
export const planValidationTraceOneStep = async ({
  material,
  stateIndex: given,
  agreedLowHash,
  challengerHighHash,
  decodeRecords = false,
  contexts = false,
  builtins = false,
  canonicalDecode = false,
  phases = [],
  scriptSourcesRedeemers = false,
  staging,
  committedEvidenceHash,
}: ValidationTraceOneStepDrives & {
  readonly material: ValidationTraceClaimMaterial;
  readonly stateIndex?: number;
  readonly agreedLowHash?: string;
  readonly challengerHighHash: string;
  /** Where the driver staged a staged step's operands. */
  readonly staging?: ValidationTraceStagingLookup;
  /** The evidence the thread's PrepareSelected move committed, once it
   * has (read only for a staged step): a staged step is planned over the
   * staging it names. */
  readonly committedEvidenceHash?: () => string;
}): Promise<ValidationTraceOneStepPlanning> => {
  const stateIndex =
    given ?? (material.stateIndexOf(challengerHighHash) ?? 0) - 1;
  const baseKey = oneStepPlanBaseKey({
    stateIndex,
    agreedLowHash,
    challengerHighHash,
    decodeRecords,
    contexts,
    builtins,
    canonicalDecode,
    phases,
    scriptSourcesRedeemers,
  });
  const trace = await material.steps(stateIndex);
  const preState = trace.states[stateIndex];
  const usesStaging =
    builtins &&
    preState?.phase === "cek" &&
    cekStepUsesStaging(trace, stateIndex);
  const earlyHit = usesStaging
    ? undefined
    : readCachedOneStepPlan(material, baseKey);
  if (earlyHit !== undefined) return earlyHit;
  const successor = trace.states[stateIndex + 1];
  if (
    preState === undefined ||
    successor === undefined ||
    (agreedLowHash !== undefined &&
      hashMidgardValidationMachineState(preState).toString("hex") !==
        agreedLowHash) ||
    hashMidgardValidationMachineState(successor).toString("hex") !==
      challengerHighHash
  )
    throw new Error(
      `validation-trace thread's step ${stateIndex.toString()} is not the step of our trace`,
    );
  const unsupported = (
    what: string,
    key = baseKey,
  ): ValidationTraceOneStepPlanning =>
    cacheOneStepPlan(material, key, {
      kind: "unsupported",
      reason: `the step from state ${stateIndex.toString()} is ${what}, whose resolution the runner does not drive`,
    });
  if (preState.phase === "canonicalDecode") {
    if (!canonicalDecode)
      return unsupported(
        "a canonicalDecode step, whose resolution the deployment does not install",
      );
    const argument = buildValidationOneStepArgument({
      trace,
      stateIndex,
      resolveFieldCarriage: canonicalDecodeFieldCarriage,
    });
    const common = commonOf(stateIndex, preState, argument);
    if (argument.resolverIndex !== CANONICAL_DECODE_RESOLVER_INDEX)
      throw new Error(
        "validation-trace canonicalDecode step selects another resolver",
      );
    const step = planValidationTraceCanonicalDecodeStep({
      witness: trace.witnesses[stateIndex]!,
      semanticResolverIndex: argument.semanticResolverIndex,
      transitionCbor: common.transitionCbor,
      auxiliaryCbor: common.auxiliaryCbor,
      evidenceHash: hashOneStepEvidence,
    });
    return cacheOneStepPlan(material, baseKey, {
      kind: "plan",
      plan: Object.freeze({
        ...common,
        kind: "canonicalDecode" as const,
        canonicalDecode: step,
      }),
    });
  }
  if (
    isValidationTracePhase(preState.phase) &&
    phases.includes(preState.phase)
  ) {
    const plan = planCarriedPhaseStep({
      trace,
      stateIndex,
      preState,
      phase: preState.phase,
      redeemerChain: scriptSourcesRedeemers,
      successorWitnessCbor:
        successor.phase === "terminal"
          ? undefined
          : trace.witnesses[stateIndex + 1]?.cbor,
    });
    return "reason" in plan
      ? unsupported(plan.reason)
      : cacheOneStepPlan(material, baseKey, { kind: "plan", plan });
  }
  if (preState.phase !== "cek") return unsupported(`a ${preState.phase} step`);
  // A selection whose successor rests on the selected script's decode record
  // is planned over the record our own decode of the script ends in: the
  // record never enters the evidence, and the move that reads it reads the
  // authenticated one the deployment holds.
  const selection = recordedSelectionOf(trace.witnesses[stateIndex]);
  let script: ValidationTraceSelectionPlan["script"];
  let resolveCekDecodeRecord: CekSelectionDecodeRecordResolver | undefined;
  if (selection !== undefined) {
    if (!decodeRecords) throw new CekDecodeRecordRequiredError();
    const item = material.scriptItem(selection);
    const decoded = plutusItemScriptDecode(item);
    if (decoded?.record.k !== "decoded")
      return unsupported(
        "a CEK script selection of a script whose decode refuses it",
      );
    const { record } = decoded;
    script = Object.freeze({
      scriptHashHex: decoded.scriptHashHex,
      languageTag: selection.languageTag as 3 | 128,
      item,
    });
    resolveCekDecodeRecord = ({ languageTag }) => ({
      scriptHash: record.scriptHash,
      languageTag,
      programVersion: record.programVersion as -1 | 0 | 1,
      termRoot: record.termRoot,
      phase2Class: record.phase2Class,
    });
  }
  const argumentOf = (
    window: ValidationTraceSteps,
    resolveFieldCarriage?: ValidationMachineFieldCarriageResolver,
  ) =>
    buildValidationOneStepArgument({
      trace: window,
      stateIndex,
      ...(resolveCekDecodeRecord === undefined
        ? {}
        : { resolveCekDecodeRecord }),
      ...(resolveFieldCarriage === undefined ? {} : { resolveFieldCarriage }),
    });
  // A staged step's evidence names its staging outputs.
  const { trace: window, staged } = usesStaging
    ? await stagedTraceOf(
        trace,
        stateIndex,
        staging,
        committedEvidenceHash === undefined
          ? undefined
          : (candidate) =>
              commonOf(stateIndex, preState, argumentOf(candidate))
                .evidenceHash === committedEvidenceHash(),
      )
    : { trace, staged: undefined };
  const planKey = usesStaging
    ? oneStepPlanStagedKey(
        baseKey,
        staged,
        stagedOperandRunsOf(window, stateIndex),
      )
    : baseKey;
  const stagedHit = usesStaging
    ? readCachedOneStepPlan(material, planKey)
    : undefined;
  if (stagedHit !== undefined) return stagedHit;
  // A field past §8.4's tier-1 bound is named at placeholder positions,
  // which only a context step's resolution binds to our publications of it.
  const carried: ValidationTraceCarriedField[] = [];
  const argument = argumentOf(window, placeholderCarriageResolver(carried));
  const common = commonOf(stateIndex, preState, argument);
  const { auxiliaryCbor } = common;
  const isContext =
    argument.resolverIndex === CEK_RESOLVER_INDEX &&
    argument.semanticResolverIndex === CEK_CONTEXT_SEMANTIC_RESOLVER_INDEX;
  if (carried.length > 0 && !isContext)
    return unsupported(
      `a CEK step for semantic resolver ${argument.semanticResolverIndex.toString()} reading a field by reference`,
      planKey,
    );
  if (
    argument.resolverIndex === CEK_RESOLVER_INDEX &&
    argument.semanticResolverIndex === CEK_SELECTION_SEMANTIC_RESOLVER_INDEX
  )
    return cacheOneStepPlan(material, planKey, {
      kind: "plan",
      plan: Object.freeze({ ...common, kind: "selection" as const, script }),
    });
  if (isContext) {
    if (!contexts)
      return unsupported(
        "a CEK context step, whose resolution the deployment does not install",
        planKey,
      );
    const plan = planCarriedContextStep({
      build: (resolve) => argumentOf(window, resolve),
      stateIndex,
      preState,
      witnessCbor: trace.witnesses[stateIndex]!.cbor.toString("hex"),
      successorWitnessCbor:
        trace.witnesses[stateIndex + 1]!.cbor.toString("hex"),
    });
    return "reason" in plan
      ? unsupported(plan.reason, planKey)
      : cacheOneStepPlan(material, planKey, { kind: "plan", plan });
  }
  if (
    argument.resolverIndex !== CEK_RESOLVER_INDEX ||
    argument.semanticResolverIndex !== CEK_CORE_SEMANTIC_RESOLVER_INDEX
  )
    return unsupported(
      `a CEK step for semantic resolver ${argument.semanticResolverIndex.toString()}`,
      planKey,
    );
  const stepCbor = plutusConstrFieldCbor(auxiliaryCbor, [0]);
  const preCbor = plutusConstrFieldCbor(stepCbor, [0]);
  const armWitnessCbor = plutusConstrFieldCbor(stepCbor, [2]);
  const witness = constrOf(armWitnessCbor);
  const arm = Number(witness.index);
  const mode = constrOf(preCbor).fields[0];
  const tag = witness.fields[0];
  const materialTag =
    arm === 41 && witness.fields[1] instanceof Constr
      ? Number(witness.fields[1].index)
      : arm === 37 && witness.fields[2] instanceof Constr
        ? Number(witness.fields[2].index)
        : undefined;
  const group = cekCoreGroup(
    typeof mode === "bigint" ? mode : -1n,
    arm,
    typeof tag === "bigint" ? tag : undefined,
    materialTag,
  );
  if (group === undefined || !isCekCoreGroup(group))
    return unsupported(
      `a CEK core step of arm ${arm.toString()}, which no core group takes`,
      planKey,
    );
  if (isCekCoreBuiltinGroup(group) && !builtins)
    return unsupported(
      `a CEK builtin step of arm ${arm.toString()}, whose resolution the deployment does not install`,
      planKey,
    );
  const auxiliary = window.witnesses[stateIndex]?.auxiliary;
  if (auxiliary?.kind !== "cekCoreStep")
    return unsupported(
      `a CEK core step of arm ${arm.toString()} whose witness carries no core step`,
      planKey,
    );
  let hops: CekCoreArmHops;
  try {
    hops = cekCoreArmHops(
      group,
      auxiliary.step.witness,
      auxiliary.step.pre.focusRoot,
      staged?.runs,
    );
  } catch (error) {
    return unsupported(
      `a CEK core step of arm ${arm.toString()} whose arm chain cannot be built (${error instanceof Error ? error.message : String(error)})`,
      planKey,
    );
  }
  return cacheOneStepPlan(material, planKey, {
    kind: "plan",
    plan: Object.freeze({
      ...common,
      kind: "core" as const,
      core: Object.freeze({
        stepCbor,
        preCbor,
        postCbor: plutusConstrFieldCbor(stepCbor, [1]),
        armWitnessCbor,
        arm,
        group,
        hops,
        staged,
      }),
    }),
  });
};

/**
 * The one-step resolution of `thread`, ReadyForOneStep on a trace of ours,
 * planned from our trace in `material`; a step our trace does not hold is
 * reported, never driven.
 */
export const planValidationTraceThread = async (
  material: ValidationTraceClaimMaterial,
  thread: SDK.CaseThread,
  drives: ValidationTraceOneStepDrives = {},
): Promise<ValidationTraceOneStepPlanning> => {
  try {
    return await planValidationTraceOneStep({
      material,
      stateIndex: Number(thread.low_index),
      agreedLowHash: thread.agreed_low_hash,
      challengerHighHash: thread.challenger_high_hash,
      ...drives,
    });
  } catch (cause) {
    return {
      kind: "unsupported",
      reason: cause instanceof Error ? cause.message : String(cause),
    };
  }
};
