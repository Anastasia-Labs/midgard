import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";

import type { WorkflowAdapterRegistration } from "./adapters.freeze-registration.js";

/** Every catalogue category before an application installs its runner. */
export const workflowAdapterRegistrationRows: readonly WorkflowAdapterRegistration[] =
  FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.map((category) => ({
    category,
    status: "missing",
    reason: "no_runner_installed",
  }));
