import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

export const DOUBLE_WITHDRAW_CATEGORY_LABEL = "double-withdraw";

/** Explicit pre-registration deployment record; the category id is separate. */
export type DoubleWithdrawContracts = {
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
  readonly hubOraclePolicyId: string;
  readonly stateQueuePolicyId: string;
};
