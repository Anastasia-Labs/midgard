import {
  ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX,
  RETIRED_OPERATOR_NODE_ASSET_NAME_PREFIX,
} from "@al-ft/midgard-sdk/core";
import { credentialToAddress } from "@lucid-evolution/lucid";

import type { LiveEconomicTransaction } from "./e2e-state-correction-local-authority.fetch-json.js";
import { parseKupoOutputs } from "./e2e-state-correction-local-authority.open-ogmios-session.js";
import { parseKupoMatches } from "./e2e-state-correction-reconciliation.parse-kupo-matches.js";
import type { StateCorrectionL1CaptureClient } from "./e2e-state-correction-runner.l1-observations.js";

/**
 * Walks backwards on L1 from a family's proof-token creation transaction along
 * computation-thread token inputs to recover `[initTxHash, ...steps, proofTokenTxHash]`.
 */
export const traceProofTransactionChain = async ({
  client,
  proofTokenTxHash,
  computationThreadPolicyId,
  maxHops = 64,
}: {
  readonly client: StateCorrectionL1CaptureClient;
  readonly proofTokenTxHash: string;
  readonly computationThreadPolicyId: string;
  readonly maxHops?: number;
}): Promise<{
  readonly initTxHash: string;
  readonly proofStepTxHashes: readonly string[];
  readonly proofTokenTxHash: string;
}> => {
  const chainReversed: string[] = [proofTokenTxHash];
  const seen = new Set<string>([proofTokenTxHash]);
  let currentTxHash = proofTokenTxHash;

  for (let hop = 0; hop < maxHops; hop += 1) {
    const rawMatches = await client.fetchKupoMatches(
      `*@${currentTxHash}?resolve_hashes`,
    );
    const parsedMatches = parseKupoMatches(
      rawMatches,
      `Kupo proof chain ${currentTxHash}`,
    );
    const first = parsedMatches[0];
    if (first === undefined) {
      throw new Error(
        `local Kupo returned no outputs while tracing proof chain at ${currentTxHash}`,
      );
    }
    const block = await client.fetchOgmiosBlock(currentTxHash, first.createdAt);
    let parentTxHash: string | undefined;
    for (const inputOutRef of block.economicTx.inputs) {
      const [inputTxHash, inputIndexText] = inputOutRef.split("#");
      if (inputTxHash === undefined || inputIndexText === undefined) continue;
      const inputMatches = parseKupoOutputs(
        await client.fetchKupoMatches(
          `${inputIndexText}@${inputTxHash}?resolve_hashes`,
        ),
        `Kupo proof input ${inputOutRef}`,
      );
      const carriesComputationThread = inputMatches.some((output) =>
        Object.entries(output.assets).some(
          ([unit, quantity]) =>
            unit.startsWith(computationThreadPolicyId) && quantity !== "0",
        ),
      );
      if (carriesComputationThread) {
        parentTxHash = inputTxHash;
        break;
      }
    }
    if (parentTxHash === undefined) break;
    if (seen.has(parentTxHash)) {
      throw new Error(
        `cycle detected while tracing computation-thread chain at ${parentTxHash}`,
      );
    }
    seen.add(parentTxHash);
    chainReversed.push(parentTxHash);
    currentTxHash = parentTxHash;
  }

  const ordered = chainReversed.reverse();
  if (ordered.length === 1) {
    return {
      initTxHash: ordered[0]!,
      proofStepTxHashes: [ordered[0]!],
      proofTokenTxHash: ordered[0]!,
    };
  }
  if (ordered.length === 2) {
    return {
      initTxHash: ordered[0]!,
      proofStepTxHashes: [ordered[1]!],
      proofTokenTxHash: ordered[1]!,
    };
  }
  return {
    initTxHash: ordered[0]!,
    proofStepTxHashes: ordered.slice(1, -1),
    proofTokenTxHash: ordered[ordered.length - 1]!,
  };
};

export type InspectedRemovalEconomics = {
  readonly operatorCredential: string;
  readonly proverCredential: string;
  readonly operatorBondInputOutRef: string;
  readonly operatorBondInputLovelace: string;
  readonly proverRewardOutputOutRef: string;
  readonly removalFeeLovelace: string;
  readonly slashedLovelace: string;
  readonly proverRewardLovelace: string;
  readonly duplicateRewardCount: number;
};

/**
 * Inspects a confirmed removal/slashing transaction directly from live Kupo +
 * Ogmios to extract exact operator directory bond input, slash fee, and single
 * prover reward output.
 */
export const inspectRemovalTransactionEconomics = async ({
  client,
  familyId,
  removalTxHash,
  economicTx,
  expectedProofTokenOutRef,
  expectedProverCredential,
  expectedRewardLovelace,
  activeOperatorsAddress,
  activeOperatorsPolicyId,
  retiredOperatorsAddress,
  retiredOperatorsPolicyId,
}: {
  readonly client: StateCorrectionL1CaptureClient;
  readonly familyId: string;
  readonly removalTxHash: string;
  readonly economicTx: LiveEconomicTransaction;
  readonly expectedProofTokenOutRef: string;
  readonly expectedProverCredential: string;
  readonly expectedRewardLovelace: string;
  readonly activeOperatorsAddress: string;
  readonly activeOperatorsPolicyId: string;
  readonly retiredOperatorsAddress: string;
  readonly retiredOperatorsPolicyId: string;
}): Promise<InspectedRemovalEconomics> => {
  if (!economicTx.referenceInputs.includes(expectedProofTokenOutRef)) {
    throw new Error(
      `removal transaction ${removalTxHash} for ${familyId} does not reference proof token ${expectedProofTokenOutRef}`,
    );
  }
  const activePrefix = `${activeOperatorsPolicyId}${ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX}`;
  const retiredPrefix = `${retiredOperatorsPolicyId}${RETIRED_OPERATOR_NODE_ASSET_NAME_PREFIX}`;
  let matchedBond:
    | {
        readonly outRef: string;
        readonly lovelace: string;
        readonly operatorCredential: string;
      }
    | undefined;
  for (const inputOutRef of economicTx.inputs) {
    const [txHash, indexText] = inputOutRef.split("#");
    if (txHash === undefined || indexText === undefined) continue;
    const outputs = parseKupoOutputs(
      await client.fetchKupoMatches(`${indexText}@${txHash}?resolve_hashes`),
      `Kupo removal input ${inputOutRef}`,
    );
    const output = outputs.find(
      (entry) =>
        entry.txHash === txHash && entry.outputIndex === Number(indexText),
    );
    if (output === undefined) continue;
    const prefix =
      output.address === activeOperatorsAddress
        ? activePrefix
        : output.address === retiredOperatorsAddress
          ? retiredPrefix
          : undefined;
    if (prefix === undefined) continue;
    const bondAsset = Object.entries(output.assets).find(
      ([unit, quantity]) =>
        unit.startsWith(prefix) &&
        unit.length === prefix.length + 56 &&
        quantity === "1",
    );
    if (bondAsset === undefined) continue;
    if (matchedBond !== undefined) {
      throw new Error(
        `removal transaction ${removalTxHash} for ${familyId} spent multiple operator bond inputs`,
      );
    }
    matchedBond = {
      outRef: inputOutRef,
      lovelace: output.lovelace,
      operatorCredential: bondAsset[0].slice(prefix.length),
    };
  }
  if (matchedBond === undefined) {
    throw new Error(
      `removal transaction ${removalTxHash} for ${familyId} has no active or retired operator directory bond input`,
    );
  }
  const proverAddress = credentialToAddress("Preprod", {
    type: "Key",
    hash: expectedProverCredential,
  });
  const rewardOutputs = economicTx.outputs
    .map((output, outputIndex) => ({ output, outputIndex }))
    .filter(
      ({ output }) =>
        output.address === proverAddress &&
        output.lovelace === expectedRewardLovelace &&
        Object.keys(output.assets).length === 0,
    );
  if (rewardOutputs.length !== 1) {
    throw new Error(
      `removal transaction ${removalTxHash} for ${familyId} has ${rewardOutputs.length.toString()} exact prover reward outputs, expected 1`,
    );
  }
  const reward = rewardOutputs[0]!;
  return {
    operatorCredential: matchedBond.operatorCredential,
    proverCredential: expectedProverCredential,
    operatorBondInputOutRef: matchedBond.outRef,
    operatorBondInputLovelace: matchedBond.lovelace,
    proverRewardOutputOutRef: `${removalTxHash}#${reward.outputIndex.toString()}`,
    removalFeeLovelace: economicTx.feeLovelace,
    slashedLovelace: economicTx.feeLovelace,
    proverRewardLovelace: reward.output.lovelace,
    duplicateRewardCount: rewardOutputs.length - 1,
  };
};
