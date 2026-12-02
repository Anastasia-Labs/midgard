import { type FraudProofCatalogueCategoryName } from "@al-ft/midgard-sdk/core";

import type { WorkflowActuationPermit } from "./actuation-permit.js";
import { WORKFLOW_ADAPTER_RUNNER } from "./runner-admission.js";
import type { WorkflowObjectiveWallet } from "./workflow-run.js";

export const WORKFLOW_ADAPTER_REGISTRY_SCHEMA_VERSION =
  "midgard-production-fraud-proof-workflow-adapters-v1" as const;

export const WORKFLOW_APPLICATION_REGISTRY_SCHEMA_VERSION =
  "midgard-production-fraud-proof-application-registry-v1" as const;

/** Permit-free identity/configuration used only for startup readiness. */
export type WorkflowAdapterReadinessInput = {
  readonly category: FraudProofCatalogueCategoryName;
  readonly hubOraclePolicyId: string;
  readonly headerHash: string;
  /** Versioned infrastructure configuration only; never proof evidence. */
  readonly runtimeConfigPath: string;
};

export type WorkflowAdapterRunnerInput = WorkflowAdapterReadinessInput & {
  /** Exact admitted classifier decision; forms part of the durable run key. */
  readonly decisionDigest: string;
  /** Live, revocable authority for this decision and rollback generation. */
  readonly actuationPermit: WorkflowActuationPermit;
  /** The objective's wallet wiring (`workflow-run.ts`), shared with the
   * restricted wallet the caller installs for it. */
  readonly objectiveWallet: WorkflowObjectiveWallet;
};

export type WorkflowAdapterRunner = {
  readonly runnerVersion: typeof WORKFLOW_ADAPTER_RUNNER;
  readonly runOrResume: (input: WorkflowAdapterRunnerInput) => Promise<unknown>;
};

export type MissingWorkflowAdapterReason = "no_runner_installed";

export type MissingWorkflowAdapterRegistration = {
  readonly category: FraudProofCatalogueCategoryName;
  readonly status: "missing";
  readonly reason: MissingWorkflowAdapterReason;
};

export type ReadyWorkflowAdapterRegistration = {
  readonly category: FraudProofCatalogueCategoryName;
  readonly status: "ready";
  readonly adapterVersion: string;
  readonly runner: WorkflowAdapterRunner;
  readonly guarantees: readonly string[];
};

export type WorkflowAdapterRegistration =
  | ReadyWorkflowAdapterRegistration
  | MissingWorkflowAdapterRegistration;

export type WorkflowApplicationRunnerInstallation = Readonly<{
  readonly category: FraudProofCatalogueCategoryName;
  readonly hubOraclePolicyId: string;
  readonly runner: WorkflowAdapterRunner;
}>;

export type WorkflowApplicationRegistry = Readonly<{
  readonly schemaVersion: typeof WORKFLOW_APPLICATION_REGISTRY_SCHEMA_VERSION;
  readonly hubOraclePolicyId: string;
  readonly installedCategories: readonly FraudProofCatalogueCategoryName[];
  /** Exact full-catalogue overlay; static rows remain unchanged. */
  readonly registrations: readonly WorkflowAdapterRegistration[];
}>;

export const freezeRegistration = (
  registration: WorkflowAdapterRegistration,
): WorkflowAdapterRegistration =>
  Object.freeze(
    registration.status === "ready"
      ? {
          ...registration,
          guarantees: Object.freeze([...registration.guarantees]),
        }
      : { ...registration },
  );
