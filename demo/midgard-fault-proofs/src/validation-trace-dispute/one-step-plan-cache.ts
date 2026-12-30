/** Shared plan types and memoization helpers for one-step resolution plans so
 * multi-hop loops (such as 839-hop writeBits loops) compute their step
 * argument and loop-hop facts once instead of O(H^2). */
import type { ValidationTraceSteps } from "@al-ft/midgard-validation/validation-machine";

import type { ValidationTraceClaimMaterial } from "./claim-material.js";
import type { ValidationTraceOneStepArgument } from "./one-step-argument.js";
import type { ValidationTraceCanonicalDecodeStep } from "./one-step-canonical-decode.js";
import type { ValidationTraceContextStep } from "./one-step-context.js";
import type { CekCoreArmHops, CekCoreGroup } from "./one-step-core-chains.js";
import { stagedOutRefsKey } from "./one-step-core-loops.js";
import type {
  ValidationTracePhase,
  ValidationTracePhaseStep,
} from "./one-step-phase.js";
import type { ValidationTraceStagedStep } from "./one-step-staged.js";

/** A CEK core step's resolution, as the runner drives it. */
export type ValidationTraceCoreStepPlan = ValidationTraceOneStepArgument &
  Readonly<{
    kind: "core";
    core: Readonly<{
      stepCbor: string;
      preCbor: string;
      postCbor: string;
      armWitnessCbor: string;
      arm: number;
      group: CekCoreGroup;
      hops: CekCoreArmHops;
      staged: ValidationTraceStagedStep | undefined;
    }>;
  }>;

/** A CEK script selection's resolution, as the runner drives it. */
export type ValidationTraceSelectionPlan = ValidationTraceOneStepArgument &
  Readonly<{
    kind: "selection";
    script:
      | Readonly<{ scriptHashHex: string; languageTag: 3 | 128; item: Buffer }>
      | undefined;
  }>;

/** A CEK context step's resolution, as the runner drives it. */
export type ValidationTraceContextStepPlan = ValidationTraceOneStepArgument &
  Readonly<{ kind: "context"; context: ValidationTraceContextStep }>;

/** A canonical-decode step's resolution, as the runner drives it. */
export type ValidationTraceCanonicalDecodePlan =
  ValidationTraceOneStepArgument &
    Readonly<{
      kind: "canonicalDecode";
      canonicalDecode: ValidationTraceCanonicalDecodeStep;
    }>;

/** A phase step's resolution, as the runner drives it. */
export type ValidationTracePhasePlan = ValidationTraceOneStepArgument &
  Readonly<{ kind: "phase"; phase: ValidationTracePhaseStep }>;

/** A step's one-step resolution, as the runner drives it. */
export type ValidationTraceOneStepPlan =
  | ValidationTraceCoreStepPlan
  | ValidationTraceSelectionPlan
  | ValidationTraceContextStepPlan
  | ValidationTraceCanonicalDecodePlan
  | ValidationTracePhasePlan;

/** What the deployment lets the runner drive beyond the CEK core steps. */
export type ValidationTraceOneStepDrives = Readonly<{
  decodeRecords?: boolean;
  contexts?: boolean;
  builtins?: boolean;
  canonicalDecode?: boolean;
  phases?: readonly ValidationTracePhase[];
  scriptSourcesRedeemers?: boolean;
}>;

export type ValidationTraceOneStepPlanning =
  | Readonly<{ kind: "plan"; plan: ValidationTraceOneStepPlan }>
  | Readonly<{ kind: "unsupported"; reason: string }>;

const plannedSteps = new WeakMap<
  ValidationTraceClaimMaterial,
  Map<string, ValidationTraceOneStepPlanning>
>();

export const readCachedOneStepPlan = (
  material: ValidationTraceClaimMaterial,
  key: string,
): ValidationTraceOneStepPlanning | undefined =>
  plannedSteps.get(material)?.get(key);

export const cacheOneStepPlan = (
  material: ValidationTraceClaimMaterial,
  key: string,
  planning: ValidationTraceOneStepPlanning,
): ValidationTraceOneStepPlanning => {
  const frozen = Object.freeze(planning);
  const byKey =
    plannedSteps.get(material) ??
    new Map<string, ValidationTraceOneStepPlanning>();
  plannedSteps.set(material, byKey.set(key, frozen));
  return frozen;
};

export const oneStepPlanBaseKey = ({
  stateIndex,
  agreedLowHash,
  challengerHighHash,
  decodeRecords,
  contexts,
  builtins,
  canonicalDecode,
  phases,
  scriptSourcesRedeemers,
}: Required<ValidationTraceOneStepDrives> & {
  readonly stateIndex: number;
  readonly agreedLowHash: string | undefined;
  readonly challengerHighHash: string;
}): string =>
  `${stateIndex.toString()}:${agreedLowHash ?? ""}:${challengerHighHash}:${decodeRecords ? 1 : 0}${contexts ? 1 : 0}${builtins ? 1 : 0}${canonicalDecode ? 1 : 0}${scriptSourcesRedeemers ? 1 : 0}:${[...phases].sort().join(",")}`;

export const stagedOperandRunsOf = (
  trace: ValidationTraceSteps,
  stateIndex: number,
): readonly (readonly number[])[] | undefined => {
  const auxiliary = trace.witnesses[stateIndex]?.auxiliary;
  if (auxiliary?.kind !== "cekCoreStep") return undefined;
  const { witness } = auxiliary.step;
  return witness.kind === "executeBuiltinStaged" ||
    witness.kind === "executeBuiltinStagedFailure"
    ? witness.material.runs.operands
    : undefined;
};

export const oneStepPlanStagedKey = (
  baseKey: string,
  staged: ValidationTraceStagedStep | undefined,
  operandRuns?: readonly (readonly number[])[],
): string =>
  `${baseKey}:${staged?.refs === undefined ? "unstaged" : stagedOutRefsKey(staged.refs)}|${stagedOutRefsKey(staged?.runs)}|${operandRuns === undefined ? "" : operandRuns.map((indices) => indices.join(",")).join(";")}`;

export const cekStepUsesStaging = (
  trace: ValidationTraceSteps,
  stateIndex: number,
): boolean => {
  const auxiliary = trace.witnesses[stateIndex]?.auxiliary;
  if (auxiliary?.kind !== "cekCoreStep") return false;
  const { witness } = auxiliary.step;
  return (
    witness.kind === "executeBuiltinSerialise" ||
    ((witness.kind === "executeBuiltinStaged" ||
      witness.kind === "executeBuiltinStagedFailure") &&
      witness.stagedOperands.length > 0)
  );
};
