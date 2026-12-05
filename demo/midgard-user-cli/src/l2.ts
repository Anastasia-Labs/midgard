/**
 * The wallet on L2: lucid-midgard over a node's public API, refused unless the
 * node serves the manifest's deployment.
 */
import { LucidMidgard } from "@al-ft/lucid-midgard";
import { type Network } from "@lucid-evolution/lucid";

import { type UserCliDeps } from "./deps.js";
import { type ShapeWallet } from "./l2-shapes.js";
import { loadUserDeployment, type UserDeployment } from "./manifest.js";
import { parseNetwork, refuse } from "./options.js";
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

const requireServedHubOracle = (
  served: string | undefined,
  deployment: { readonly hubOraclePolicyId: string },
): void => {
  if (served !== deployment.hubOraclePolicyId)
    refuse(
      `The node serves hubOraclePolicyId ${served ?? "(none reported)"}, not this manifest's ${deployment.hubOraclePolicyId}.`,
    );
};

/**
 * The node's provider and the network: --network, else the manifest's, else
 * the node's. A given manifest must agree with --network and the node.
 */
export const resolveL2Session = async (
  options: {
    readonly network?: string;
    readonly manifest?: string;
    readonly nodeEndpoint: string;
  },
  deps: UserCliDeps,
  submitEndpoint?: string,
) => {
  const explicitNetwork =
    options.network === undefined
      ? undefined
      : parseNetwork(options.network, "--network");
  const manifestPath = options.manifest ?? deps.env.MIDGARD_DEPLOYMENT_MANIFEST;
  const deployment =
    manifestPath !== undefined
      ? await loadUserDeployment(manifestPath)
      : undefined;
  if (
    explicitNetwork !== undefined &&
    deployment !== undefined &&
    deployment.network !== explicitNetwork
  )
    refuse(
      `--network ${explicitNetwork} does not match manifest network ${deployment.network}.`,
    );
  const provider = await deps.connectL2(options.nodeEndpoint, submitEndpoint);
  const protocolInfo = await provider.getProtocolInfo();
  if (deployment !== undefined)
    requireServedHubOracle(protocolInfo.hubOraclePolicyId, deployment);
  const envNetwork =
    deps.env.NETWORK === undefined
      ? undefined
      : parseNetwork(deps.env.NETWORK, "NETWORK");
  const network: Network =
    explicitNetwork ??
    deployment?.network ??
    envNetwork ??
    parseNetwork(protocolInfo.network, "node protocol-info network");
  return { provider, network };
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
  requireServedHubOracle(
    (await provider.getProtocolInfo()).hubOraclePolicyId,
    deployment,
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
