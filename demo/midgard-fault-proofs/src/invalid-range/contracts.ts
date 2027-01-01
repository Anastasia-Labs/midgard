import type { Script } from "@lucid-evolution/lucid";
export type InvalidRangeStepContract = Readonly<{
  spendingScript: Script;
  spendingScriptHash: string;
  spendingScriptAddress: string;
}>;
export type InvalidRangeContracts = Readonly<{
  steps: readonly [InvalidRangeStepContract, InvalidRangeStepContract];
  computationThread: {
    readonly policyId: string;
    readonly mintingScript: Script;
  };
  fraudProof: {
    readonly policyId: string;
    readonly mintingScript: Script;
    readonly spendingScriptAddress: string;
  };
  protocolParamsPolicyId: string;
  hubOraclePolicyId: string;
  stateQueuePolicyId: string;
}>;
