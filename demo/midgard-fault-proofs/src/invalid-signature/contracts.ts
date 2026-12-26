import type { Script } from "@lucid-evolution/lucid";
export type InvalidSignatureStepContract = Readonly<{
  spendingScript: Script;
  spendingScriptHash: string;
  spendingScriptAddress: string;
}>;
export type InvalidSignatureContracts = Readonly<{
  steps: readonly [InvalidSignatureStepContract, InvalidSignatureStepContract];
  computationThread: {
    readonly policyId: string;
    readonly mintingScript: Script;
  };
  fraudProof: {
    readonly policyId: string;
    readonly mintingScript: Script;
    readonly spendingScriptAddress: string;
  };
}>;
