import { join } from "node:path";

import { paymentCredentialOf } from "@lucid-evolution/lucid";
import { type LucidEvolution } from "@lucid-evolution/lucid";
import { availabilityParametersFromManifest } from "mg-sequencer/commands/availability-challenge-deployment";

import { writeJourneyArtifact } from "./artifacts.js";
import { loadOrCreateSeed } from "./da-bond-pool-live-port.commit-within-ledger-validity.js";
import {
  assertDistinctChallengerKey,
  DA_BOND_POOL_CHALLENGER_SECRET,
  daBondPoolChallengerFundingShortfall,
  type LiveJourneyContext,
  planDaBondPoolChallengerFunding,
} from "./da-bond-pool-live-port.select-da-bond-pool-challenger-coins.js";

/** Opens the journey's own challenger wallet and funds what it is short of. */
export const fundJourneyChallenger = async ({
  manifest,
  accounts,
  runDirectory,
  evidenceDirectory,
  parameters,
  operatingLovelace,
  availabilitySeed,
  newLucid,
  awaitActionDepth,
  log,
}: Readonly<{
  manifest: LiveJourneyContext["deployment"]["manifest"];
  accounts: LiveJourneyContext["accounts"];
  runDirectory: string;
  evidenceDirectory: string;
  parameters: ReturnType<typeof availabilityParametersFromManifest>;
  operatingLovelace: bigint | undefined;
  availabilitySeed: string;
  newLucid: () => Promise<LucidEvolution>;
  awaitActionDepth: () => Promise<void>;
  log: (line: string) => void;
}>) => {
  const availabilityAddress = accounts.availability.address;
  // The challenger: a fresh key, distinct from every operational key.
  const challengerSeed = loadOrCreateSeed(
    join(runDirectory, DA_BOND_POOL_CHALLENGER_SECRET),
  );
  const challengerLucid = await newLucid();
  challengerLucid.selectWallet.fromSeed(challengerSeed, {
    addressType: "Enterprise",
  });
  const challengerAddress = await challengerLucid.wallet().address();
  const challengerKey = paymentCredentialOf(challengerAddress).hash;
  assertDistinctChallengerKey(challengerKey, {
    operator: paymentCredentialOf(accounts.operator.address).hash,
    publisher: paymentCredentialOf(accounts.publisher.address).hash,
    cosigner: paymentCredentialOf(accounts.cosigner.address).hash,
    availability: paymentCredentialOf(availabilityAddress).hash,
    "reference-script deployer": paymentCredentialOf(
      manifest.referenceScriptDeployAddress,
    ).hash,
  });
  const protocol = challengerLucid.config().protocolParameters;
  if (protocol === undefined)
    throw new Error("The challenger needs live ledger parameters");
  const plan = planDaBondPoolChallengerFunding({
    parameters,
    collateralPercentage: protocol.collateralPercentage,
    ...(operatingLovelace === undefined ? {} : { operatingLovelace }),
  });
  const shortfall = daBondPoolChallengerFundingShortfall({
    utxos: await challengerLucid.wallet().getUtxos(),
    address: challengerAddress,
    plan,
  });
  if (shortfall.length > 0) {
    log(
      `funding challenger ${challengerAddress} from the availability account: ${shortfall.join(", ")} lovelace`,
    );
    const funder = await newLucid();
    funder.selectWallet.fromSeed(availabilitySeed);
    let fundingTx = funder.newTx();
    for (const lovelace of shortfall)
      fundingTx = fundingTx.pay.ToAddress(challengerAddress, { lovelace });
    const signed = await (
      await fundingTx.complete({ localUPLCEval: true })
    ).sign
      .withWallet()
      .complete();
    const txHash = await signed.submit();
    await funder.awaitTx(txHash);
    await awaitActionDepth();
    await writeJourneyArtifact(join(evidenceDirectory, "challenger.json"), {
      challengerAddress,
      challengerKeyHash: challengerKey,
      fundingTxId: txHash,
      outputs: shortfall,
      plan,
    });
  }
  return { challengerLucid, challengerAddress, challengerKey, plan };
};
