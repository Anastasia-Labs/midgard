import {
  FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
  type FraudProofCatalogueCategoryName,
} from "@al-ft/midgard-sdk/core";

import {
  missingWorkflowAdapters,
  WORKFLOW_ADAPTER_REGISTRATIONS,
  WORKFLOW_ADAPTER_REGISTRY_SCHEMA_VERSION,
  workflowAdapterRunner,
  type WorkflowAdapterRunnerInput,
  type WorkflowApplicationRegistry,
} from "./adapters.js";

export const workflowReadinessReport = (
  launchScope: readonly FraudProofCatalogueCategoryName[] = FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
  applicationRegistry?: WorkflowApplicationRegistry,
) => {
  const registryRegistrations =
    applicationRegistry?.registrations ?? WORKFLOW_ADAPTER_REGISTRATIONS;
  const registrations = registryRegistrations.filter((registration) =>
    launchScope.includes(registration.category),
  );
  return {
    schemaVersion: WORKFLOW_ADAPTER_REGISTRY_SCHEMA_VERSION,
    hubOraclePolicyId: applicationRegistry?.hubOraclePolicyId ?? null,
    installedCategoryCount:
      applicationRegistry?.installedCategories.length ?? 0,
    registeredCategoryCount: registryRegistrations.length,
    requestedCategoryCount: launchScope.length,
    readyCategoryCount: registrations.filter(
      (registration) => registration.status === "ready",
    ).length,
    missingCategoryCount: missingWorkflowAdapters(
      launchScope,
      applicationRegistry,
    ).length,
    registrations,
  };
};

/**
 * Runs or resumes one admitted category workflow. Only the watcher's
 * application supervisor calls it: it supplies the admitted decision, its
 * actuation permit and the objective wallet. Runtime config names
 * infrastructure and credentials only; production proof evidence still comes
 * exclusively from authenticated L1 and public DA.
 */
export const runOrResumeFraudProofWorkflow = async ({
  applicationRegistry,
  ...input
}: WorkflowAdapterRunnerInput & {
  /** Application-installed only after signed deployment identity admission. */
  readonly applicationRegistry?: WorkflowApplicationRegistry;
}): Promise<unknown> => {
  if (
    applicationRegistry !== undefined &&
    applicationRegistry.hubOraclePolicyId !== input.hubOraclePolicyId
  ) {
    throw new Error(
      "production workflow application registry differs from the invocation hub-oracle policy id",
    );
  }
  if (!/^[0-9a-f]{56}$/u.test(input.headerHash)) {
    throw new Error("workflow header hash must be 28-byte lowercase hex");
  }
  if (input.runtimeConfigPath.trim().length === 0) {
    throw new Error("workflow runtime config path must not be empty");
  }
  return await workflowAdapterRunner(
    input.category,
    applicationRegistry,
  ).runOrResume(input);
};
