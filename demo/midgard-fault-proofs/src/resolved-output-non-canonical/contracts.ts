import { parseFaultProofBlueprint } from "@al-ft/midgard-sdk/core";
import { buildResolvedOutputNonCanonicalChain } from "@al-ft/midgard-sdk/fraud-proof";
import { type Data, type Network, type Script } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { appliedStepContract } from "../applied-step-contract.js";

export const RESOLVED_OUTPUT_NON_CANONICAL_BLUEPRINT_TITLES = [
  "fraud_proofs/resolved_output_non_canonical/step_01.main.spend",
  "fraud_proofs/resolved_output_non_canonical/step_01_pre_state.main.spend",
  "fraud_proofs/resolved_output_non_canonical/step_02.main.spend",
  "fraud_proofs/resolved_output_non_canonical/step_03.main.spend",
  "fraud_proofs/resolved_output_non_canonical/step_04.main.spend",
  "fraud_proofs/resolved_output_non_canonical/step_04_datum.main.spend",
  "fraud_proofs/resolved_output_non_canonical/step_05.main.spend",
] as const;

export type ResolvedOutputNonCanonicalAppliedStep = Readonly<{
  spendingScript: Script;
  spendingScriptHash: string;
  spendingScriptAddress: string;
}>;

export type ResolvedOutputNonCanonicalContracts = Readonly<{
  steps: readonly [
    ResolvedOutputNonCanonicalAppliedStep,
    ResolvedOutputNonCanonicalAppliedStep,
    ResolvedOutputNonCanonicalAppliedStep,
    ResolvedOutputNonCanonicalAppliedStep,
    ResolvedOutputNonCanonicalAppliedStep,
    ResolvedOutputNonCanonicalAppliedStep,
    ResolvedOutputNonCanonicalAppliedStep,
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

export type ResolvedOutputNonCanonicalBlueprint = Readonly<{
  validators: readonly Readonly<{
    title: string;
    compiledCode: string;
    parameters?: readonly unknown[];
  }>[];
}>;

/** Applies the hash-linked chain from its terminal validator back to step 01. */
export const applyResolvedOutputNonCanonicalScripts = ({
  blueprint,
  network,
  computationThreadPolicyId,
  fraudProofPolicyId,
  fraudProofTokenAddressData,
  fieldPreimageCertificatePolicyId,
  hubOracleScriptHash,
}: {
  readonly blueprint: ResolvedOutputNonCanonicalBlueprint;
  readonly network: Network;
  readonly computationThreadPolicyId: string;
  readonly fraudProofPolicyId: string;
  readonly fraudProofTokenAddressData: Data;
  readonly fieldPreimageCertificatePolicyId: string;
  readonly hubOracleScriptHash: string;
}): ResolvedOutputNonCanonicalContracts["steps"] => {
  const { steps } = Effect.runSync(
    buildResolvedOutputNonCanonicalChain({
      blueprint: parseFaultProofBlueprint(blueprint),
      network,
      hubOraclePolicyId: hubOracleScriptHash,
      computationThread: { policyId: computationThreadPolicyId },
      fraudProof: { policyId: fraudProofPolicyId },
      fraudProofTokenAddressData,
      fieldPreimageCertificatePolicyId,
    }),
  );
  return [
    appliedStepContract(steps[0]),
    appliedStepContract(steps[1]),
    appliedStepContract(steps[2]),
    appliedStepContract(steps[3]),
    appliedStepContract(steps[4]),
    appliedStepContract(steps[5]),
    appliedStepContract(steps[6]),
  ];
};
