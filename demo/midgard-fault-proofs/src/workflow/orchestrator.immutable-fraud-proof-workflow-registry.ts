import {
  FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
  type FraudProofCatalogueCategoryName,
} from "@al-ft/midgard-sdk/core";

import { normalizeHubOraclePolicyId } from "./identity.js";
import {
  type FraudProofFamilyWorkflowAdapter,
  type FraudProofWorkflowRegistry,
} from "./orchestrator.fraud-proof-family-workflow-adapter.js";
import {
  type FraudProofReleaseFinalityAuthority,
  validateVerifiedFraudProofReleaseFinalityPolicy,
  type VerifiedFraudProofReleaseFinalityPolicy,
} from "./release-finality-policy.js";

/**
 * Creates the registry for the supplied launch scope. Missing, duplicate or
 * extra adapters fail startup instead of becoming a runtime fallback.
 */
export const createFraudProofWorkflowRegistry = ({
  adapters,
  launchScope = FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
}: {
  readonly adapters: readonly FraudProofFamilyWorkflowAdapter[];
  readonly launchScope?: readonly FraudProofCatalogueCategoryName[];
}): FraudProofWorkflowRegistry => {
  const scope = new Set<FraudProofCatalogueCategoryName>();
  for (const category of launchScope) {
    if (scope.has(category)) {
      throw new Error(`duplicate launch-scope category: ${category}`);
    }
    scope.add(category);
  }
  const registry = new Map<
    FraudProofCatalogueCategoryName,
    FraudProofFamilyWorkflowAdapter
  >();
  for (const adapter of adapters) {
    if (!scope.has(adapter.category)) {
      throw new Error(`adapter ${adapter.category} is outside launch scope`);
    }
    if (registry.has(adapter.category)) {
      throw new Error(`duplicate workflow adapter: ${adapter.category}`);
    }
    registry.set(adapter.category, adapter);
  }
  const missing = [...scope].filter((category) => !registry.has(category));
  if (missing.length > 0) {
    throw new Error(
      `missing launch-scope workflow adapters: ${missing.join(", ")}`,
    );
  }
  return registry;
};

export const verifiedReleaseFinality = async ({
  hubOraclePolicyId,
  authority,
}: {
  readonly hubOraclePolicyId: string;
  readonly authority: FraudProofReleaseFinalityAuthority;
}): Promise<{
  readonly hubOraclePolicyId: string;
  readonly releaseFinality: VerifiedFraudProofReleaseFinalityPolicy;
}> => {
  const normalized = normalizeHubOraclePolicyId(hubOraclePolicyId);
  const releaseFinality = validateVerifiedFraudProofReleaseFinalityPolicy(
    await authority.verifyForWorkflow({ hubOraclePolicyId: normalized }),
  );
  return { hubOraclePolicyId: normalized, releaseFinality };
};

export const normalizeTxHash = (value: string, field: string): string => {
  const normalized = value.trim().toLowerCase();
  if (!/^[0-9a-f]{64}$/u.test(normalized)) {
    throw new Error(`${field} must be 32-byte lowercase hex`);
  }
  return normalized;
};

export const normalizeOutRef = (value: string, field: string): string => {
  const normalized = value.trim().toLowerCase();
  if (
    normalized !== value ||
    !/^[0-9a-f]{64}#(0|[1-9][0-9]*)$/u.test(normalized)
  ) {
    throw new Error(`${field} must be a canonical transaction outRef`);
  }
  return normalized;
};
