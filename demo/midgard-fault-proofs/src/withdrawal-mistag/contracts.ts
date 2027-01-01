import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

export const WITHDRAWAL_MISTAG_CATEGORY_LABEL = "withdrawal-mistag";

/** Applied backwards with the exact parameter order pinned in the plan. */
export type WithdrawalMistagContracts = {
  readonly steps: readonly [
    LinearFaultStepContract,
    LinearFaultStepContract,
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
};

export type WithdrawalMistagCatalogueCategory = {
  readonly categoryId: "00000014";
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};
