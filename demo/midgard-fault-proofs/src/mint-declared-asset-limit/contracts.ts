import {
  parseFaultProofBlueprint,
  type SpendingValidator,
} from "@al-ft/midgard-sdk/core";
import { buildMintDeclaredAssetLimitChain } from "@al-ft/midgard-sdk/fraud-proof";
import { type Data, type Network, type Script } from "@lucid-evolution/lucid";
import { Effect } from "effect";

export const MINT_DECLARED_ASSET_LIMIT_BLUEPRINT_TITLES = Object.freeze([
  "fraud_proofs/mint_declared_asset_limit/step_01.main.spend",
  "fraud_proofs/mint_declared_asset_limit/step_02.main.spend",
  "fraud_proofs/mint_declared_asset_limit/step_03.main.spend",
  "fraud_proofs/mint_declared_asset_limit/step_04.main.spend",
] as const);

export type MintDeclaredAssetLimitStepContract = Readonly<{
  spendingScript: Script;
  spendingScriptHash: string;
  spendingScriptAddress: string;
}>;

export type MintDeclaredAssetLimitContracts = Readonly<{
  steps: readonly [
    MintDeclaredAssetLimitStepContract,
    MintDeclaredAssetLimitStepContract,
    MintDeclaredAssetLimitStepContract,
    MintDeclaredAssetLimitStepContract,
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

export type MintDeclaredAssetLimitBlueprint = Readonly<{
  validators: readonly Readonly<{
    title: string;
    compiledCode: string;
    parameters?: readonly unknown[];
  }>[];
}>;

/** Applies the four scripts backwards, in their blueprint-declared order. */
export const applyMintDeclaredAssetLimitScripts = ({
  blueprint,
  network,
  computationThreadPolicyId,
  fraudProofPolicyId,
  fraudProofTokenAddressData,
  fieldPreimageCertificatePolicyId,
  hubOracleScriptHash,
}: {
  readonly blueprint: MintDeclaredAssetLimitBlueprint;
  readonly network: Network;
  readonly computationThreadPolicyId: string;
  readonly fraudProofPolicyId: string;
  readonly fraudProofTokenAddressData: Data;
  readonly fieldPreimageCertificatePolicyId: string;
  readonly hubOracleScriptHash: string;
}): MintDeclaredAssetLimitContracts["steps"] => {
  const { steps } = Effect.runSync(
    buildMintDeclaredAssetLimitChain({
      blueprint: parseFaultProofBlueprint(blueprint),
      network,
      hubOraclePolicyId: hubOracleScriptHash,
      computationThread: { policyId: computationThreadPolicyId },
      fraudProof: { policyId: fraudProofPolicyId },
      fraudProofTokenAddressData,
      fieldPreimageCertificatePolicyId,
    }),
  );
  const adapt = (step: SpendingValidator) =>
    Object.freeze({
      spendingScript: step.spendingScript,
      spendingScriptHash: step.spendingScriptHash,
      spendingScriptAddress: step.spendingScriptAddress,
    });
  return [adapt(steps[0]), adapt(steps[1]), adapt(steps[2]), adapt(steps[3])];
};
