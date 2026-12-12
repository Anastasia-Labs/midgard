import { resolveProverSigner } from "@al-ft/midgard-fault-proofs/runtime";

import { loadWatcherWorkflowFundingProfileOverlay } from "../funding/workflow-funding-profile-overlay.js";
import { loadWatcherVerifiedDeploymentAuthority } from "./deployment-authority.js";
import {
  watcherDeploymentDaConfig,
  watcherDeploymentReleaseFinalityPolicy,
} from "./deployment-identity.watcher-deployment-availability-challenge-authority.js";
import {
  refusePermanently,
  WatcherPermanentRefusalError,
} from "./permanent-refusal.js";
import { type WatcherProcessConfig } from "./process-config.fault-proof-infrastructure.js";
import { loadWatcherSecretText } from "./process-config.parse-watcher-process-config.js";
import { createWatcherStartupProgress } from "./startup-progress.js";
import {
  prepareJournalDirectory,
  requireWatcherRuntimeConfig,
} from "./watcher-runtime.launch-checks.js";

export const prepareWatcherRuntimeAuthority = async (
  input: Readonly<{ config: WatcherProcessConfig }>,
  startup: ReturnType<typeof createWatcherStartupProgress>,
) => {
  await startup("runtime_configuration", () =>
    refusePermanently("runtime_configuration", () =>
      requireWatcherRuntimeConfig(input.config),
    ),
  );
  await prepareJournalDirectory(input.config.decisionJournalDirectory);
  const deploymentAuthority = await startup("deployment_authority", () =>
    refusePermanently("deployment_authority", () =>
      loadWatcherVerifiedDeploymentAuthority({
        path: input.config.deploymentAuthorityPath,
        ruleBundlePath: input.config.ruleBundlePath,
      }),
    ),
  );
  const { deploymentIdentity } = deploymentAuthority;
  const watcherConfig = input.config.watcherConfig;
  const releaseDepth =
    watcherDeploymentReleaseFinalityPolicy(deploymentIdentity).policy
      .confirmationDepth;
  if (
    deploymentIdentity.network !== watcherConfig.targetNetwork ||
    (watcherConfig.targetNetwork !== "Preprod" &&
      watcherConfig.targetNetwork !== "Custom") ||
    watcherConfig.l1.finality.depth !== releaseDepth
  ) {
    throw new WatcherPermanentRefusalError(
      "finality_policy",
      new Error(
        "watcher production finality differs from the verified release",
      ),
    );
  }
  const manifestDaScheme = watcherDeploymentDaConfig(deploymentIdentity).scheme;
  const configuredDaScheme = watcherConfig.da.scheme ?? "committee-v1";
  if (configuredDaScheme !== manifestDaScheme) {
    throw new WatcherPermanentRefusalError(
      "da_configuration",
      new Error(
        `watcher config DA scheme (${configuredDaScheme}) does not match verified deployment manifest DA scheme (${manifestDaScheme})`,
      ),
    );
  }
  const localL1Source = watcherConfig.l1.source;
  const fundingProfileOverlay = await loadWatcherWorkflowFundingProfileOverlay({
    bundlePath: input.config.fundingProfileBundlePath,
    deploymentIdentity,
  });

  return {
    deploymentAuthority,
    deploymentIdentity,
    localL1Source,
    fundingProfileOverlay,
  };
};

/**
 * A watcher wallet's enterprise address, from its secret (a bech32 private
 * key or a seed phrase), derived exactly as the prover signer and the
 * availability actor select it. Address derivation only: the runtime never
 * holds a live signer from it.
 */
const resolveWatcherRuntimeWalletAddress = (
  input: Readonly<{ config: WatcherProcessConfig }>,
  secret: string,
): string =>
  resolveProverSigner(
    secret.startsWith("ed25519_sk")
      ? {
          network: input.config.watcherConfig.targetNetwork,
          walletPrivateKey: secret,
        }
      : {
          network: input.config.watcherConfig.targetNetwork,
          walletSeedPhrase: secret,
        },
    Object.freeze({}),
  ).address;

/**
 * The prover and availability wallets' addresses, refused permanently when
 * both secrets resolve to one wallet (two encodings of one key): the two
 * actors would spend each other's UTxOs.
 */
export const resolveWatcherRuntimeWalletAddresses = async (
  input: Readonly<{ config: WatcherProcessConfig }>,
): Promise<Readonly<{ prover: string; availability?: string }>> => {
  const prover = resolveWatcherRuntimeWalletAddress(
    input,
    await loadWatcherSecretText(
      input.config.watcherConfig.proverWallet.keySource,
    ),
  );
  if (input.config.availability === undefined) {
    return { prover };
  }
  const availability = resolveWatcherRuntimeWalletAddress(
    input,
    await loadWatcherSecretText(input.config.availability.keySource),
  );
  if (prover === availability)
    throw new WatcherPermanentRefusalError(
      "wallet_distinctness",
      new Error(
        "the prover and availability wallet secrets resolve to the same wallet",
      ),
    );
  return { prover, availability };
};
