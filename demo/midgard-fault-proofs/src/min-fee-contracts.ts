import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "./linear-fault-family.js";

export const MIN_FEE_CATEGORY_LABEL = "min-fee";

/**
 * Explicit pre-registration deployment record. Parameter order is:
 *
 * - step-01: step-02 hash, computation-thread policy, hub oracle, protocol params policy;
 * - step-02: fraud-proof policy, fraud-proof address, computation-thread
 *   policy, field-preimage certificate policy.
 */
export type MinFeeContracts = {
  readonly steps: readonly [LinearFaultStepContract, LinearFaultStepContract];
  readonly computationThread: {
    readonly policyId: string;
    readonly mintingScript: Script;
  };
  readonly fraudProof: {
    readonly policyId: string;
    readonly mintingScript: Script;
    readonly spendingScriptAddress: string;
  };
  readonly protocolParamsPolicyId: string;
  readonly hubOraclePolicyId: string;
  readonly stateQueuePolicyId: string;
  readonly fieldPreimageCertificatePolicyId: string;
};
