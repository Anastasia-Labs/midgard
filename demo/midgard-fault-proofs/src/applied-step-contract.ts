import { type SpendingValidator } from "@al-ft/midgard-sdk/core";

export const appliedStepContract = (step: SpendingValidator) =>
  Object.freeze({
    spendingScript: step.spendingScript,
    spendingScriptHash: step.spendingScriptHash,
    spendingScriptAddress: step.spendingScriptAddress,
  });
