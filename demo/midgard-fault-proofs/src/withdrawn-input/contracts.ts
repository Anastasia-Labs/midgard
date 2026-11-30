import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

export const WITHDRAWN_INPUT_CATEGORY_LABEL = "withdrawn-input";

/** Explicit pre-registration deployment record. */
export type WithdrawnInputContracts = {
  readonly steps: readonly [
    LinearFaultStepContract,
    LinearFaultStepContract,
    LinearFaultStepContract,
  ];
  readonly computationThread: {
    readonly policyId: string;
    readonly mintingScript: Script;
  };
  readonly fraudProof: {
    readonly policyId: string;
    readonly mintingScript: Script;
    readonly spendingScriptHash: string;
    readonly spendingScriptAddress: string;
  };
  readonly hubOraclePolicyId: string;
  readonly stateQueuePolicyId: string;
  readonly fieldPreimageCertificatePolicyId: string;
};
