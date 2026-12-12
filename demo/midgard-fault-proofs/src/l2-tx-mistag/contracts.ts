import { type Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

export const L2_TX_MISTAG_CATEGORY_LABEL = "l2-tx-mistag";

export type L2TxMistagContracts = {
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
