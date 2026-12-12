import { resolveL1ViewFatalMs } from "@al-ft/midgard-core";
import { parseL1Origin } from "@al-ft/midgard-core/l1-origin";
import { assertRoleL1Env } from "@al-ft/midgard-l1-follower";

import type { CommitteeConfig, Env } from "./config.committee-config.js";
import {
  libp2pPrivateKeySourceConfig,
  rejectPublicRetainedDaCoHosting,
} from "./config.libp2p-da-transport-config.js";
import {
  blobStorePathConfig,
  nativeTrieBuilderConfig,
} from "./config.member-settings.js";
import {
  optionalKeySource,
  optionalNonEmpty,
  requireEnv,
} from "./config.operational-provider-identity.js";
import {
  availabilityJournalPath,
  localState,
  optionalSignerConfig,
  parseNativeLedgerConfig,
  positiveInt,
} from "./config.settings.js";

/**
 * The committee settings its environment alone fixes.
 */
export type CommitteeEnvironmentConfig = Pick<
  CommitteeConfig,
  | "deploymentManifestPath"
  | "contractDeploymentInfoPath"
  | "nativeLedger"
  | "l1Origin"
  | "libp2pPrivateKeySource"
  | "signerIndex"
  | "signerKeySource"
  | "availabilityJournalPath"
  | "availabilitySubmitterKeySource"
  | "localState"
  | "blobStorePath"
  | "nativeTrieBuilder"
  | "apiHost"
  | "apiPort"
  | "pollIntervalMs"
  | "l1ViewFatalMs"
>;

/**
 * Parses every committee setting that needs neither deployment file: the
 * part of `loadCommitteeConfig` that runs before it reads them, so a
 * deployment tool can check a committee environment before the deployment
 * exists.
 */
export const parseCommitteeEnvironment = (
  env: Env,
): CommitteeEnvironmentConfig => {
  // A role: L1 only through its follower; a Kupmios, Blockfrost or tool
  // `L1_ACCESS` setting is refused at start, by name.
  assertRoleL1Env(env, "da-committee-node");
  const deploymentManifestPath = requireEnv(
    env,
    "MIDGARD_DEPLOYMENT_MANIFEST_PATH",
  );
  const contractDeploymentInfoPath = requireEnv(
    env,
    "MIDGARD_CONTRACT_DEPLOYMENT_INFO_PATH",
  );
  const libp2pPrivateKeySource = libp2pPrivateKeySourceConfig(env);
  rejectPublicRetainedDaCoHosting(env);
  // The deployment's L1 origin point until the redeploy carries it in the
  // manifest: `<slot>.<block hash>`, as `midgard-l1-follower find-origin`
  // prints it. Absent when unset.
  const l1OriginText = optionalNonEmpty(env.L1_ORIGIN);
  const l1Origin =
    l1OriginText === undefined
      ? undefined
      : parseL1Origin(l1OriginText, "L1_ORIGIN");
  const nativeLedger = parseNativeLedgerConfig(env);
  const maybeSigner = optionalSignerConfig(env);
  const pollIntervalMs = positiveInt(
    env.DA_COMMITTEE_POLL_INTERVAL_MS ?? "15000",
    "DA_COMMITTEE_POLL_INTERVAL_MS",
  );
  // Default L1 view staleness fatality window (10 minutes).
  const l1ViewFatalMs = resolveL1ViewFatalMs({
    value: env.L1_VIEW_FATAL_MS,
    defaultMs: 600_000,
    pollIntervalMs,
    fieldName: "L1_VIEW_FATAL_MS",
  });
  return {
    deploymentManifestPath,
    contractDeploymentInfoPath,
    ...(nativeLedger === undefined ? {} : { nativeLedger }),
    ...(l1Origin === undefined ? {} : { l1Origin }),
    libp2pPrivateKeySource,
    ...maybeSigner,
    availabilityJournalPath: availabilityJournalPath(env),
    availabilitySubmitterKeySource: optionalKeySource(
      env.DA_AVAILABILITY_SUBMITTER_KEY_SOURCE,
      "DA_AVAILABILITY_SUBMITTER_KEY_SOURCE",
    ),
    localState: localState(env),
    blobStorePath: blobStorePathConfig(env),
    nativeTrieBuilder: nativeTrieBuilderConfig(env),
    apiHost: env.DA_COMMITTEE_API_HOST ?? "127.0.0.1",
    apiPort: positiveInt(
      env.DA_COMMITTEE_API_PORT ?? "8787",
      "DA_COMMITTEE_API_PORT",
    ),
    pollIntervalMs,
    l1ViewFatalMs,
  };
};
