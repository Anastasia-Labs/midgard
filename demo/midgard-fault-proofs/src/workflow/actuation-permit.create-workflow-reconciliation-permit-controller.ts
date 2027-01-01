import type { FraudProofCatalogueCategoryName } from "@al-ft/midgard-sdk/core";

import type { HeaderFaultDecision } from "./header-classifier.authenticated-state-queue-observation-digest.js";
import { requireRunnableHeaderFault } from "./header-classifier.require-runnable-header-fault.js";
import { normalizeWorkflowJson, workflowJsonDigest } from "./identity.js";

export const WORKFLOW_ACTUATION_PERMIT =
  "midgard-production-workflow-actuation-permit-v1" as const;

export type WorkflowActuationCheckpoint =
  | "runner_start"
  | "workflow_resume"
  | "before_observe"
  | "before_preflight"
  | "before_submit"
  | "before_terminal_verify";

/**
 * Opaque, live authority to actuate one classified fault under one rollback
 * generation. Structural lookalikes are rejected by module-private admission.
 */
export interface WorkflowActuationPermit {
  readonly permitVersion: typeof WORKFLOW_ACTUATION_PERMIT;
}

export type WorkflowActuationPermitController = Readonly<{
  permit: WorkflowActuationPermit;
  revoke(reason: string): void;
}>;

type PermitState = {
  readonly decision: HeaderFaultDecision;
  readonly decisionDigest: string;
  executionDecisionDigest: string;
  executionBound: boolean;
  readonly hubOraclePolicyId: string;
  readonly category: FraudProofCatalogueCategoryName;
  readonly headerHash: string;
  readonly rollbackGeneration: string;
  revokedReason: string | undefined;
  readonly reconciliation: boolean;
};

export class WorkflowActuationRevokedError extends Error {
  readonly decisionDigest: string;
  readonly rollbackGeneration: string;
  readonly checkpoint: WorkflowActuationCheckpoint;
  readonly revocationReason: string;

  constructor(input: {
    readonly decisionDigest: string;
    readonly rollbackGeneration: string;
    readonly checkpoint: WorkflowActuationCheckpoint;
    readonly revocationReason: string;
  }) {
    super(
      `production workflow actuation revoked before ${input.checkpoint}: ${input.revocationReason}`,
    );
    this.name = "ProductionWorkflowActuationRevokedErrorV1";
    this.decisionDigest = input.decisionDigest;
    this.rollbackGeneration = input.rollbackGeneration;
    this.checkpoint = input.checkpoint;
    this.revocationReason = input.revocationReason;
  }
}

const CANONICAL_NATURAL = /^(?:0|[1-9][0-9]*)$/u;

export const admittedPermits = new WeakMap<object, PermitState>();

const admittedRevocationErrors = new WeakSet<object>();

export const runPermits = new WeakMap<
  object,
  Readonly<{
    permit: WorkflowActuationPermit;
    decisionDigest: string;
    executionDecisionDigest: string;
    hubOraclePolicyId: string;
    category: FraudProofCatalogueCategoryName;
    headerHash: string;
  }>
>();

const canonicalReason = (reason: string): string => {
  if (reason.length === 0 || reason.trim() !== reason) {
    throw new Error("actuation permit revocation reason must be canonical");
  }
  return reason;
};

/** Supervisor lifecycle fences accept only the exact admitted opaque permit. */
export const revokeWorkflowActuationPermit = (
  permit: WorkflowActuationPermit,
  reason: string,
): void => {
  const state = admittedPermits.get(permit);
  if (state === undefined)
    throw new Error("production workflow actuation permit was not admitted");
  const admittedReason = canonicalReason(reason);
  state.revokedReason ??= admittedReason;
};

const createController = ({
  decision,
  rollbackGeneration,
  reconciliation,
}: {
  readonly decision: HeaderFaultDecision;
  readonly rollbackGeneration: string;
  readonly reconciliation: boolean;
}): WorkflowActuationPermitController => {
  const admitted = reconciliation
    ? decision
    : requireRunnableHeaderFault(decision);
  if (!CANONICAL_NATURAL.test(rollbackGeneration)) {
    throw new Error(
      "actuation permit rollback generation must be a canonical natural",
    );
  }
  const permit: WorkflowActuationPermit = Object.freeze({
    permitVersion: WORKFLOW_ACTUATION_PERMIT,
  });
  const state: PermitState = {
    decision: admitted,
    executionDecisionDigest: admitted.decisionDigest,
    executionBound: false,
    decisionDigest: admitted.decisionDigest,
    hubOraclePolicyId: admitted.hubOraclePolicyId,
    category: admitted.category,
    headerHash: admitted.headerHash,
    rollbackGeneration,
    revokedReason: undefined,
    reconciliation,
  };
  admittedPermits.set(permit, state);
  return Object.freeze({
    permit,
    revoke: (reason: string): void => {
      revokeWorkflowActuationPermit(permit, reason);
    },
  });
};

export const createWorkflowActuationPermitController = (input: {
  readonly decision: HeaderFaultDecision;
  readonly rollbackGeneration: string;
}): WorkflowActuationPermitController =>
  createController({ ...input, reconciliation: false });

/**
 * Authority over a fault that is no longer live: the exact classified fault,
 * without the runnable-classification check, revoked on rollback like any
 * permit. It runs the completion check and the proof-materials sweep.
 */
export const createWorkflowReconciliationPermitController = (input: {
  readonly decision: HeaderFaultDecision;
  readonly hubOraclePolicyId: string;
  readonly rollbackGeneration: string;
}): WorkflowActuationPermitController => {
  const { decisionDigest, ...unsealed } = input.decision;
  if (
    input.decision.decision !== "fault_detected" ||
    workflowJsonDigest(normalizeWorkflowJson(unsealed)) !== decisionDigest ||
    input.decision.hubOraclePolicyId !== input.hubOraclePolicyId
  )
    throw new Error(
      "reconciliation authority requires the exact classified fault",
    );
  return createController({ ...input, reconciliation: true });
};

/** Throws the admitted revocation error for a revoked permit at `checkpoint`. */
export const throwRevoked = (
  state: PermitState,
  checkpoint: WorkflowActuationCheckpoint,
): never => {
  const error = new WorkflowActuationRevokedError({
    decisionDigest: state.decisionDigest,
    rollbackGeneration: state.rollbackGeneration,
    checkpoint,
    revocationReason: state.revokedReason!,
  });
  admittedRevocationErrors.add(error);
  Object.freeze(error);
  throw error;
};

export const assertPermit = ({
  permit,
  decisionDigest,
  hubOraclePolicyId,
  category,
  headerHash,
  checkpoint,
}: {
  readonly permit: WorkflowActuationPermit;
  readonly decisionDigest: string;
  readonly hubOraclePolicyId: string;
  readonly category: FraudProofCatalogueCategoryName;
  readonly headerHash: string;
  readonly checkpoint: WorkflowActuationCheckpoint;
}): PermitState => {
  const state = admittedPermits.get(permit);
  if (state === undefined) {
    throw new Error("production workflow actuation permit was not admitted");
  }
  if (
    state.decisionDigest !== decisionDigest ||
    state.hubOraclePolicyId !== hubOraclePolicyId ||
    state.category !== category ||
    state.headerHash !== headerHash
  ) {
    throw new Error(
      `production workflow actuation permit identity mismatch at ${checkpoint}`,
    );
  }
  if (state.revokedReason !== undefined) throwRevoked(state, checkpoint);
  return state;
};

export const isWorkflowActuationRevokedError = (
  error: unknown,
): error is WorkflowActuationRevokedError =>
  typeof error === "object" &&
  error !== null &&
  admittedRevocationErrors.has(error);
