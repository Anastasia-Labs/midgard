import { parseFaultProofBlueprint } from "@al-ft/midgard-sdk/core";
import {
  buildFieldGrammarCertificateValidator,
  buildOutputReferenceScriptDecodingChain,
  buildScriptDecodeValidator,
} from "@al-ft/midgard-sdk/fraud-proof";
import { type Data, type Network, type Script } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { appliedStepContract } from "../applied-step-contract.js";

export const OUTPUT_REFERENCE_SCRIPT_DECODING_CATEGORY_LABEL =
  "output-reference-script-decoding";
export const OUTPUT_REFERENCE_SCRIPT_DECODING_BLUEPRINT_TITLES = [
  "fraud_proofs/output_reference_script_decoding/step_01.main.spend",
  "fraud_proofs/output_reference_script_decoding/step_02.main.spend",
  "fraud_proofs/output_reference_script_decoding/step_03.main.spend",
  "fraud_proofs/output_reference_script_decoding/step_04.main.spend",
  "fraud_proofs/output_reference_script_decoding/step_05.main.spend",
  "fraud_proofs/output_reference_script_decoding/step_06.main.spend",
] as const;

export type OutputReferenceScriptAppliedStep = Readonly<{
  spendingScript: Script;
  spendingScriptHash: string;
  spendingScriptAddress: string;
}>;
export type OutputReferenceScriptDecodingContracts = Readonly<{
  steps: readonly [
    OutputReferenceScriptAppliedStep,
    OutputReferenceScriptAppliedStep,
    OutputReferenceScriptAppliedStep,
    OutputReferenceScriptAppliedStep,
    OutputReferenceScriptAppliedStep,
    OutputReferenceScriptAppliedStep,
  ];
  computationThread: { policyId: string; mintingScript: Script };
  fraudProof: {
    policyId: string;
    mintingScript: Script;
    spendingScriptAddress: string;
  };
  hubOraclePolicyId: string;
  stateQueuePolicyId: string;
  fieldPreimageCertificatePolicyId: string;
  fieldPreimageCertificateMintingScript: Script;
}>;
export type OutputReferenceScriptBlueprint = Readonly<{
  validators: readonly Readonly<{
    title: string;
    compiledCode: string;
    parameters?: readonly unknown[];
  }>[];
}>;

export const applyOutputReferenceScriptDecodingScripts = ({
  blueprint,
  network,
  computationThreadPolicyId,
  fraudProofPolicyId,
  fraudProofTokenAddressData,
  fieldPreimageCertificatePolicyId,
  hubOracleScriptHash,
}: {
  blueprint: OutputReferenceScriptBlueprint;
  network: Network;
  computationThreadPolicyId: string;
  fraudProofPolicyId: string;
  fraudProofTokenAddressData: Data;
  fieldPreimageCertificatePolicyId: string;
  hubOracleScriptHash: string;
}): OutputReferenceScriptDecodingContracts["steps"] => {
  const parsedBlueprint = parseFaultProofBlueprint(blueprint);
  const { steps } = Effect.runSync(
    buildOutputReferenceScriptDecodingChain({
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
      scriptDecodePolicyId: buildScriptDecodeValidator(parsedBlueprint, network)
        .policyId,
    }),
  );
  return [
    appliedStepContract(steps[0]),
    appliedStepContract(steps[1]),
    appliedStepContract(steps[2]),
    appliedStepContract(steps[3]),
    appliedStepContract(steps[4]),
    appliedStepContract(steps[5]),
  ];
};
