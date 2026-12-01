/**
 * The wallet on L2: lucid-midgard over a node's public API, refused unless the
 * node serves the manifest's deployment.
 */
import { LucidMidgard } from "@al-ft/lucid-midgard";

import { type UserCliDeps } from "./deps.js";
import { type ShapeWallet } from "./l2-shapes.js";
import { type UserDeployment } from "./manifest.js";
import { refuse } from "./options.js";
import {
  resolveSeedPhrase,
  type SeedCliOptions,
  seedSourceOf,
  type UserWallet,
  walletOf,
} from "./seed.js";
import { manifestPathOf } from "./submission.js";

/** Options every L2 command takes. */
export type L2CommandOptions = SeedCliOptions & {
  readonly nodeEndpoint: string;
  readonly submitEndpoint?: string;
  readonly manifest?: string;
  readonly json?: boolean;
};

export type L2Wallet = {
  readonly midgard: LucidMidgard;
  readonly shapeWallet: ShapeWallet;
};

type L2Deployment = Pick<UserDeployment, "hubOraclePolicyId" | "network">;

/** The seed, the deployment and the wallet, before any network contact. */
export const prepareL2Command = async <Deployment extends L2Deployment>(
  options: L2CommandOptions,
  deps: UserCliDeps,
  load: (manifestPath: string) => Promise<Deployment>,
) => {
  const seedPhrase = resolveSeedPhrase(seedSourceOf(options), deps.env);
  const deployment = await load(manifestPathOf(options, deps));
  return {
    deployment,
    seedPhrase,
    wallet: walletOf(seedPhrase, deployment.network),
  };
};

export const openL2Wallet = async (
  deps: UserCliDeps,
  endpoint: string,
  deployment: L2Deployment,
  wallet: UserWallet,
  submitEndpoint?: string,
): Promise<L2Wallet> => {
  const effectiveSubmitEndpoint =
    submitEndpoint ?? deps.env.MIDGARD_SEQUENCER_URL;
  const provider = await deps.connectL2(endpoint, effectiveSubmitEndpoint);
  const served = (await provider.getProtocolInfo()).hubOraclePolicyId;
  if (served !== deployment.hubOraclePolicyId)
    refuse(
      `The node serves hubOraclePolicyId ${served ?? "(none reported)"}, not this manifest's ${deployment.hubOraclePolicyId}.`,
    );
  const midgard = await LucidMidgard.new(provider, {
    networkId: deployment.network === "Mainnet" ? 1 : 0,
  });
  midgard.selectWallet.fromPrivateKey(wallet.paymentKey, wallet.address);
  return {
    midgard,
    shapeWallet: {
      address: wallet.address,
      paymentKeyHash: wallet.paymentKeyHash,
      utxos: await midgard.utxosAt(wallet.address),
      currentSlot: await midgard.currentSlot(),
    },
  };
};
