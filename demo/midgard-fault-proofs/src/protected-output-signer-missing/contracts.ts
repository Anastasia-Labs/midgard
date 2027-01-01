import { parseFaultProofBlueprint } from "@al-ft/midgard-sdk/core";
import {
  buildFieldGrammarCertificateValidator,
  buildProtectedOutputSignerMissingChain,
  SIGNER_WITNESS_SCAN_TITLES,
} from "@al-ft/midgard-sdk/fraud-proof";
import { type Data, type Network, type Script } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { appliedStepContract } from "../applied-step-contract.js";

export const PROTECTED_OUTPUT_SIGNER_MISSING_BLUEPRINT_TITLES = [
  "fraud_proofs/protected_output_signer_missing/step_01.main.spend",
  "fraud_proofs/protected_output_signer_missing/step_02.main.spend",
  SIGNER_WITNESS_SCAN_TITLES.scan,
  SIGNER_WITNESS_SCAN_TITLES.terminal,
] as const;

export type ProtectedOutputSignerAppliedStep = Readonly<{
  spendingScript: Script;
  spendingScriptHash: string;
  spendingScriptAddress: string;
}>;
export type ProtectedOutputSignerMissingContracts = Readonly<{
  steps: ProtectedOutputSignerMissingSteps;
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
export type ProtectedOutputSignerBlueprint = Readonly<{
  validators: readonly Readonly<{
    title: string;
    compiledCode: string;
    parameters?: readonly unknown[];
  }>[];
}>;
export type ProtectedOutputSignerMissingSteps = readonly [
  ProtectedOutputSignerAppliedStep,
  ProtectedOutputSignerAppliedStep,
  ProtectedOutputSignerAppliedStep,
  ProtectedOutputSignerAppliedStep,
];

export const applyProtectedOutputSignerMissingScripts = ({
  blueprint,
  network,
  computationThreadPolicyId,
  fraudProofPolicyId,
  fraudProofTokenAddressData,
  fieldPreimageCertificatePolicyId,
  hubOracleScriptHash,
}: {
  readonly blueprint: ProtectedOutputSignerBlueprint;
  readonly network: Network;
  readonly computationThreadPolicyId: string;
  readonly fraudProofPolicyId: string;
  readonly fraudProofTokenAddressData: Data;
  readonly fieldPreimageCertificatePolicyId: string;
  readonly hubOracleScriptHash: string;
}): ProtectedOutputSignerMissingSteps => {
  const parsedBlueprint = parseFaultProofBlueprint(blueprint);
  const { steps } = Effect.runSync(
    buildProtectedOutputSignerMissingChain({
      blueprint: parsedBlueprint,
      network,
      hubOraclePolicyId: hubOracleScriptHash,
      computationThread: { policyId: computationThreadPolicyId },
      fraudProof: { policyId: fraudProofPolicyId },
      fraudProofTokenAddressData,
      fieldPreimageCertificatePolicyId,
      fieldGrammarCertificatePolicyId: buildFieldGrammarCertificateValidator({
        blueprint: parsedBlueprint,
        network,
        fieldPreimageCertificatePolicyId,
      }).policyId,
    }),
  );
  return [
    appliedStepContract(steps[0]),
    appliedStepContract(steps[1]),
    appliedStepContract(steps[2]),
    appliedStepContract(steps[3]),
  ];
};
