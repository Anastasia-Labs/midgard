import type { AuthenticatedValidator } from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/da";
import { credentialToAddress, Data, toUnit } from "@lucid-evolution/lucid";
import { type LucidEvolution, type Network } from "@lucid-evolution/lucid";
import {
  authenticatedManifestReference,
  availabilityParametersFromManifest,
  manifestReferenceScriptAuthPolicy,
  mintingValidatorOf,
  spendingValidatorOf,
} from "mg-sequencer/commands/availability-challenge-deployment";
import { type DaBondContext } from "mg-sequencer/commands/da-bond";
import { daLocalSigners } from "mg-sequencer/da/local-signers";

import { planDaBondOwnerQuorum } from "./da-bond-pool-live-port.da-bond-pool-apply-refusal.js";
import {
  daBondPoolJourneyParamsOf,
  type LiveJourneyContext,
} from "./da-bond-pool-live-port.select-da-bond-pool-challenger-coins.js";

/**
 * What the pool transactions of a live journey need: the da-bond command
 * context over the deployment's own references, and an owner quorum this run
 * can sign for.
 */
export const loadJourneyBondContext = async ({
  manifest,
  contracts,
  network,
  readLucid,
  newLucid,
  tipTime,
  localSigners,
  accountsSource,
}: Readonly<{
  manifest: LiveJourneyContext["deployment"]["manifest"];
  contracts: LiveJourneyContext["deployment"]["contracts"];
  network: Network;
  readLucid: LucidEvolution;
  newLucid: () => Promise<LucidEvolution>;
  tipTime: () => Promise<number>;
  localSigners: ReturnType<typeof daLocalSigners>;
  accountsSource: string;
}>) => {
  // The da-bond command context, as loadDaBondContext builds it.
  const authPolicy = manifestReferenceScriptAuthPolicy(manifest);
  const bondLucid = await newLucid();
  const poolSpending = await authenticatedManifestReference(
    bondLucid,
    manifest,
    authPolicy,
    "daBondPoolSpend",
    "da-bond-pool spending",
  );
  const poolMinting = await authenticatedManifestReference(
    bondLucid,
    manifest,
    authPolicy,
    "daBondPoolMint",
    "da-bond-pool minting",
  );
  const poolValidator: AuthenticatedValidator = {
    ...spendingValidatorOf(network, poolSpending.scriptRef),
    ...mintingValidatorOf(poolMinting.scriptRef),
  };
  if (
    contracts.daBondPool === undefined ||
    poolValidator.policyId !== contracts.daBondPool.policyId ||
    poolValidator.spendingScriptAddress !==
      contracts.daBondPool.spendingScriptAddress
  )
    throw new Error(
      "The manifest's DA bond pool references differ from the deployment",
    );
  const governorSpend = manifest.contracts.daParamsGovernorSpend?.scriptHash;
  const governorMint = manifest.contracts.daParamsGovernorMint?.scriptHash;
  if (governorSpend === undefined || governorMint === undefined)
    throw new Error("Deployment omits the DA params governor");
  const parameters = availabilityParametersFromManifest(manifest);
  const journeyParams = daBondPoolJourneyParamsOf(
    parameters,
    manifest.deploymentProfile.timing,
  );
  const daParamsGovernor = {
    address: credentialToAddress(network, {
      type: "Script",
      hash: governorSpend,
    }),
    unit: toUnit(governorMint, SDK.DA_PARAMS_ASSET_NAME),
  };
  // The da-bond commands read a synchronous clock; the adapter sets it to the
  // ledger tip before each command, since the node checks validity bounds
  // against the tip rather than the wall clock.
  let bondNow = await tipTime();
  const refreshBondNow = async () => {
    bondNow = await tipTime();
  };
  const bondContext: DaBondContext = {
    lucid: bondLucid,
    network,
    hubOraclePolicyId: manifest.contracts.hubOracleMint.scriptHash,
    poolValidator,
    poolSpendingReference: poolSpending,
    parameters,
    daParamsGovernor,
    withdrawDelayMs: BigInt(journeyParams.withdrawDelayMs),
    now: () => bondNow,
    // Pool transactions go through the da-bond CLI processes only.
    submit: async () => {
      throw new Error(
        "The live DA bond pool journey submits pool transactions only through the da-bond CLI",
      );
    },
  };

  // The owner quorum must be keys this run holds.
  const daParamsUtxos = await readLucid.utxosAtWithUnit(
    daParamsGovernor.address,
    daParamsGovernor.unit,
  );
  if (daParamsUtxos.length !== 1 || typeof daParamsUtxos[0]!.datum !== "string")
    throw new Error("Expected one DA params UTxO with an inline datum");
  const daParams = Data.from(daParamsUtxos[0]!.datum, SDK.DaParamsDatum);
  const quorum = planDaBondOwnerQuorum({
    owners: daParams.owners,
    updateThreshold: daParams.update_threshold,
    held: localSigners.map((signer) => ({
      role: signer.role,
      keyHash: signer.keyHashHex,
    })),
    source: `${accountsSource} (operator and cosigner seed phrases)`,
  });
  return {
    poolValidator,
    parameters,
    journeyParams,
    bondContext,
    refreshBondNow,
    quorum,
  };
};
