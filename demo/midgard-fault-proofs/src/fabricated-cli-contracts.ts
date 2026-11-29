import { deploymentFamilyStepNames } from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  FABRICATED_DEPOSIT_FRAUD_CATEGORY_ID,
  FABRICATED_WITHDRAWAL_FRAUD_CATEGORY_ID,
  type FabricatedDepositFaultProofContracts,
  type FabricatedWithdrawalFaultProofContracts,
} from "@al-ft/midgard-sdk/fraud-proof";
import { type UTxO } from "@lucid-evolution/lucid";

import { readJsonFile } from "./json-file.js";
import {
  makeLucidForSubmit,
  requireDeploymentReferenceScript,
  resolveFaultProofDeploymentContracts,
  type SubmitProviderConfig,
} from "./runtime.js";
import { type FabricatedDepositContracts } from "./submit-fabricated-deposit-step-01.js";
import { type FabricatedWithdrawalContracts } from "./submit-fabricated-withdrawal-step-01.js";
import type { FaultProofWitnessReferenceScripts } from "./witness-reference-scripts.js";

/**
 * Per-family constants of the two fabricated families. The step names are the
 * deployment-info names of the family's four step scripts, in step order:
 * core's deployment step names, the same names `submit-init` registers, so a
 * thread opened by the CLI and one opened by the emulator resolve identical
 * script hashes.
 */
const FABRICATED_FAMILIES = {
  fabricatedDeposit: {
    label: "fabricated-deposit",
    categoryId: FABRICATED_DEPOSIT_FRAUD_CATEGORY_ID,
    stepDeploymentNames: deploymentFamilyStepNames("fabricatedDeposit"),
  },
  fabricatedWithdrawal: {
    label: "fabricated-withdrawal",
    categoryId: FABRICATED_WITHDRAWAL_FRAUD_CATEGORY_ID,
    stepDeploymentNames: deploymentFamilyStepNames("fabricatedWithdrawal"),
  },
} as const;

type FabricatedFamilyName = keyof typeof FABRICATED_FAMILIES;

export type FabricatedCliContractsConfig = SubmitProviderConfig & {
  readonly blueprintPath: string;
  readonly deploymentInfoPath: string;
};

export type FabricatedStepIndex = 0 | 1 | 2 | 3;

/**
 * Both fabricated families deploy their step scripts as reference scripts
 * rather than attaching them inline, so a submission needs two things the
 * older CLI families never resolved: the focused contracts record, and the
 * published reference-script UTxO for the step being run. Both are derived
 * from the same deployment info, and the reference script is re-hashed against
 * the deployed script hash before it is used.
 */
const resolveStepReferenceScript = async ({
  config,
  deploymentInfo,
  name,
}: {
  readonly config: FabricatedCliContractsConfig;
  readonly deploymentInfo: Parameters<
    typeof requireDeploymentReferenceScript
  >[0]["deploymentInfo"];
  readonly name: string;
}): Promise<UTxO> => {
  const lucid = await makeLucidForSubmit(config);
  return await requireDeploymentReferenceScript({
    lucid,
    deploymentInfo,
    name,
  });
};

type FabricatedCliContractsParams = {
  readonly config: FabricatedCliContractsConfig;
  readonly stepIndex: FabricatedStepIndex;
};

type FabricatedCliContracts<Contracts> = {
  readonly contracts: Contracts;
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts & {
    readonly stateQueueSpend: UTxO;
  };
};

const resolveFabricatedCliContracts = async <
  Name extends FabricatedFamilyName,
>({
  config,
  stepIndex,
  categoryName,
}: FabricatedCliContractsParams & { readonly categoryName: Name }) => {
  const family = FABRICATED_FAMILIES[categoryName];
  const [blueprint, deploymentInfo] = await Promise.all([
    readJsonFile(config.blueprintPath),
    readJsonFile(config.deploymentInfoPath),
  ]);
  const resolved = await resolveFaultProofDeploymentContracts({
    blueprint,
    deploymentInfo,
    network: config.network,
    categoryName,
    requireStateQueueMint: true,
    requireFraudProofSpend: true,
  });
  const chain = resolved.contracts as Pick<
    FabricatedDepositFaultProofContracts &
      FabricatedWithdrawalFaultProofContracts,
    "computationThread" | "fraudProof" | Name
  >;
  if (resolved.stateQueuePolicyId === undefined) {
    throw new Error(
      `Deployment info resolved no stateQueueMint policy id for ${family.label}.`,
    );
  }
  const contracts = {
    steps: chain[categoryName].steps,
    history: chain[categoryName].history,
    computationThread: chain.computationThread,
    fraudProof: chain.fraudProof,
    hubOraclePolicyId: resolved.hubOraclePolicyId,
    stateQueuePolicyId: resolved.stateQueuePolicyId,
    categoryId: family.categoryId,
  };
  const referenceScriptUtxo = await resolveStepReferenceScript({
    config,
    deploymentInfo: resolved.deploymentInfo,
    name: family.stepDeploymentNames[stepIndex],
  });
  if (stepIndex !== 3) return { contracts, referenceScriptUtxo };
  const [stateQueueSpend, computationThreadMint, fraudProofMint] =
    await Promise.all(
      ["stateQueueSpend", "computationThreadMint", "fraudProofMint"].map(
        (name) =>
          resolveStepReferenceScript({
            config,
            deploymentInfo: resolved.deploymentInfo,
            name,
          }),
      ),
    );
  return {
    contracts,
    referenceScriptUtxo,
    witnessReferenceScripts: {
      stateQueueSpend: stateQueueSpend!,
      computationThreadMint: computationThreadMint!,
      fraudProofMint: fraudProofMint!,
    },
  };
};

export const resolveFabricatedDepositCliContracts = (
  params: FabricatedCliContractsParams,
): Promise<FabricatedCliContracts<FabricatedDepositContracts>> =>
  resolveFabricatedCliContracts({
    ...params,
    categoryName: "fabricatedDeposit",
  });

export const resolveFabricatedWithdrawalCliContracts = (
  params: FabricatedCliContractsParams,
): Promise<FabricatedCliContracts<FabricatedWithdrawalContracts>> =>
  resolveFabricatedCliContracts({
    ...params,
    categoryName: "fabricatedWithdrawal",
  });
