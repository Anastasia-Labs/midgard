import { type Script } from "@lucid-evolution/lucid";

export type RedeemerCanonicityStepContract = Readonly<{
  spendingScript: Script;
  spendingScriptHash: string;
  spendingScriptAddress: string;
}>;

export type RedeemerCanonicityContracts = Readonly<{
  steps: readonly [
    RedeemerCanonicityStepContract,
    RedeemerCanonicityStepContract,
    RedeemerCanonicityStepContract,
    RedeemerCanonicityStepContract,
  ];
  computationThread: {
    readonly policyId: string;
    readonly mintingScript: Script;
  };
  fraudProof: {
    readonly policyId: string;
    readonly mintingScript: Script;
    readonly spendingScriptAddress: string;
  };
  hubOraclePolicyId: string;
  stateQueuePolicyId: string;
  fieldPreimageCertificatePolicyId: string;
  fieldPreimageCertificateMintingScript: Script;
}>;
