import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

export const MIN_ADA_CATEGORY_LABEL = "min-ada";

export type MinAdaContracts = {
  readonly steps: readonly [
    LinearFaultStepContract,
    LinearFaultStepContract,
    LinearFaultStepContract,
    LinearFaultStepContract,
  ];
  readonly yields: {
    readonly tx: {
      readonly withdrawalScriptCBOR: string;
      readonly withdrawalScript: Script;
      readonly withdrawalScriptHash: string;
    };
  };
  readonly computationThread: {
    readonly policyId: string;
    readonly mintingScript: Script;
  };
  readonly fraudProof: {
    readonly policyId: string;
    readonly mintingScript: Script;
    readonly spendingScriptAddress: string;
  };
  readonly hubOraclePolicyId: string;
  readonly stateQueuePolicyId: string;
  readonly fieldPreimageCertificatePolicyId: string;
  readonly referenceScriptAuthPolicyId: string;
};
