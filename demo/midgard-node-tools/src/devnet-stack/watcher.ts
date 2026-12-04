import { createHash, randomBytes } from "node:crypto";
import { existsSync, mkdirSync, readFileSync } from "node:fs";
import { join } from "node:path";

import {
  DEPLOYMENT_MANIFEST_L1_FINALITY,
  deploymentManifestHubOraclePolicyId,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import type { L1Origin } from "@al-ft/midgard-core/l1-origin";

import {
  buildWatcherConfig,
  DEVNET_WATCHER_LIMITS,
} from "../watcher-config.js";
import { readDevnetCustomNetwork } from "./chain.js";
import { LOCAL_AUTHORITY_ID } from "./da.js";
import { celestiaServiceEnv, daBackendOf } from "./da-backend.js";
import type { DeployContext } from "./deploy.js";
import { PREFLIGHT_L1_ORIGIN, recordedL1Origin } from "./deployment-origin.js";
import { writeDurableFile, writeOnceFile } from "./durable.js";
import { type Layout, type RunEnv, servicePorts } from "./layout.js";
import type { HubOracleOneShot } from "./node-env.js";
import type { ServiceSpec } from "./supervisor.js";
import {
  ensureWatcherReleaseBundle,
  loadWatcherModule,
  readFinalizedManifest,
  releasePaths,
  type WatcherModule,
} from "./watcher-release.js";

type SecretSource = { readonly kind: "file"; readonly path: string };

const SECRETS = {
  rollback: "rollback-authority.key",
  prover: "prover.seed",
  availability: "availability.seed",
} as const;

const hex32 = () => randomBytes(32).toString("hex");

/**
 * The watcher's secrets (rollback, prover, and under `committee-v1` availability),
 * one regular 0600 file each, no trailing newline, written once. The wallet seeds
 * are the run's own funded identities; the rollback key is random and belongs to
 * this run only.
 */
const ensureSecrets = (context: DeployContext, allowMissing: boolean) => {
  const { layout, identities } = context;
  const celestia = daBackendOf(context).scheme === "celestia-v1";
  const random = (name: string): SecretSource => {
    const path = layout.watcherSecret(name);
    if (!existsSync(path)) {
      if (!allowMissing)
        throw new Error(
          "established watcher secret is missing; it is never regenerated",
        );
      writeDurableFile(path, hex32(), 0o600);
    }
    return { kind: "file", path };
  };
  const fixed = (name: string, value: string): SecretSource => {
    const path = layout.watcherSecret(name);
    if (!existsSync(path) && !allowMissing)
      throw new Error(
        "established watcher secret is missing; it is never regenerated",
      );
    writeOnceFile(path, value, 0o600);
    return { kind: "file", path };
  };
  const secrets = {
    rollback: random(SECRETS.rollback),
    prover: fixed(SECRETS.prover, identities.seeds.watcherProver),
    ...(celestia
      ? {}
      : {
          availability: fixed(
            SECRETS.availability,
            identities.seeds.watcherAvailability,
          ),
        }),
  };
  const values = Object.values(secrets).map((source) =>
    readFileSync(source.path, "utf8"),
  );
  if (new Set(values).size !== values.length)
    throw new Error("the watcher's secrets are not pairwise distinct");
  return secrets;
};

/** The public retained-DA reader, as the committee's runtime manifest announces it. */
const retainedDaPeer = (layout: Layout) => {
  const manifest = JSON.parse(
    readFileSync(layout.committeeManifest(0), "utf8"),
  ) as {
    public_retained_da?: { announce_multiaddrs?: readonly string[] };
  };
  const multiaddr = manifest.public_retained_da?.announce_multiaddrs?.[0];
  if (multiaddr === undefined)
    throw new Error(
      `${layout.committeeManifest(0)} announces no public retained-DA address`,
    );
  return { identity: "devnet-public-retained-da", multiaddr };
};

const operationsEndpoint = (watcherOperationsPort: number) =>
  `http://127.0.0.1:${watcherOperationsPort}`;

/** Where the watcher's secrets live; `ensureSecrets` writes them. */
const secretSources = (layout: Layout) =>
  Object.fromEntries(
    Object.entries(SECRETS).map(([name, file]) => [
      name,
      { kind: "file" as const, path: layout.watcherSecret(file) },
    ]),
  ) as Record<keyof typeof SECRETS, SecretSource>;

/** The watcher configuration facts only the deployment fixes. */
type DeploymentFacts = {
  readonly origin: L1Origin | undefined;
  readonly confirmationDepth: number;
  readonly retainedDaPeer?: { identity: string; multiaddr: string };
};

/**
 * Shape-only stand-ins for the deployment's facts, so the preflight can run
 * the watcher's parsers before the deployment exists. Never written.
 */
const PREFLIGHT_DEPLOYMENT_FACTS = (
  run: RunEnv,
  celestia: boolean,
): DeploymentFacts => ({
  origin: PREFLIGHT_L1_ORIGIN,
  confirmationDepth: DEPLOYMENT_MANIFEST_L1_FINALITY.confirmationDepth,
  ...(celestia
    ? {}
    : {
        retainedDaPeer: {
          identity: "devnet-public-retained-da",
          multiaddr: `/ip4/127.0.0.1/tcp/${servicePorts(run).retainedLibp2p}/p2p/12D3KooWDpJ7As7BWAwRMfu1VU2WCqNjvq387JEYKDBj4kx6nXTN`,
        },
      }),
});

/**
 * The watcher's runtime and process configurations for this run, each
 * checked by the watcher's own parser.
 */
const watcherConfigs = (
  context: Pick<DeployContext, "layout" | "run" | "artifacts">,
  watcher: WatcherModule,
  deployment: DeploymentFacts,
) => {
  const { layout, run, artifacts } = context;
  const { retainedDaPeer: peer } = deployment;
  const secrets = secretSources(layout);
  const paths = releasePaths(layout);
  const { input: watcherInput } = buildWatcherConfig(watcher, {
    mode: "acceptance",
    network: {
      targetNetwork: "Custom",
      customNetwork: readDevnetCustomNetwork(layout),
    },
    source: {
      sourceMode: "local_node",
      authorityNodeId: LOCAL_AUTHORITY_ID,
      chainSync: {
        kind: "cardano_node_socket",
        socketPath: layout.cardanoSocket,
        nodeConfigPath: layout.hostCardanoConfig,
        genesisIdentitySha256: createHash("sha256")
          .update(readFileSync(layout.shelleyGenesis))
          .digest("hex"),
      },
    },
    origin: deployment.origin,
    finalityDepth: deployment.confirmationDepth,
    ...(peer === undefined
      ? { daScheme: "celestia-v1" as const, daPeers: [] }
      : { daPeers: [peer] }),
    // A custom devnet already admits its local peers.
    stackLoopbackPeers: false,
    storagePath: join(layout.watcherData, "watcher.sqlite"),
    rollbackAuthorityKeySource: secrets.rollback,
    proverKeySource: secrets.prover,
    limits: DEVNET_WATCHER_LIMITS,
  });
  const processInput = {
    schemaVersion: watcher.WATCHER_PROCESS_CONFIG_SCHEMA_VERSION,
    watcherConfig: watcherInput,
    watcherRuntimeConfigPath: layout.watcherRuntimeConfig,
    deploymentAuthorityPath: paths.authority,
    ruleBundlePath: paths.rules,
    fundingProfileBundlePath: paths.fundingProfiles,
    l1NodeTransportBinaryPath: artifacts.transportBinary,
    operationsEndpoint: operationsEndpoint(servicePorts(run).watcherOperations),
    decisionJournalDirectory: join(layout.watcherData, "workflows"),
    ...(peer === undefined
      ? {}
      : {
          availability: {
            keySource: secrets.availability,
            journalPath: join(layout.watcherData, "availability.sqlite"),
            minimumFundingLovelace: "100000000",
          },
        }),
    faultProofInfrastructure: {
      manifestPath: paths.manifest,
      blueprintPath: paths.blueprint,
      deploymentInfoPath: paths.deploymentInfo,
    },
  };
  watcher.parseWatcherProcessConfig(processInput);
  return { watcherInput, processInput };
};

/**
 * Runs the watcher's own parsers over this run's watcher configurations
 * before L1 starts, so a configuration mistake fails in seconds rather than
 * after funding and deploy. Everything but the deployment's facts (origin,
 * confirmation depth, retained-DA peer) is the run's own; those are
 * stand-ins here, and `ensureWatcherRelease` checks the real ones again when
 * it writes the configurations. Reads only the run's files: no chain, no
 * service. `up` passes the watcher's built dist (`loadWatcherModule`).
 */
export const preflightWatcherConfigs = (
  context: Pick<DeployContext, "layout" | "run" | "artifacts" | "daBackend">,
  watcher: WatcherModule,
): void => {
  const celestia = daBackendOf(context).scheme === "celestia-v1";
  watcherConfigs(
    context,
    watcher,
    PREFLIGHT_DEPLOYMENT_FACTS(context.run, celestia),
  );
};

const configText = (value: unknown) => `${JSON.stringify(value, null, 2)}\n`;

/**
 * Everything the watcher reads, generated once under the run's stack
 * directory: the trust-root key, the secrets, the signed release bundle, and
 * the runtime and process configurations. Every configuration is checked by the watcher's
 * own parser before it is written. A second call verifies and changes
 * nothing; a release signed for another deployment, or a configuration that
 * would now come out differently, is refused rather than replaced. Secrets
 * are generated only for a fresh watcher (no configuration and no data yet);
 * an established watcher's missing secret is refused, never regenerated.
 */
export const ensureWatcherRelease = async (
  context: DeployContext,
  oneShot: HubOracleOneShot,
): Promise<void> => {
  const { layout } = context;
  const manifest = readFinalizedManifest(layout);
  if (
    manifest.hubOracleOneShot.outRef !==
    `${oneShot.txHash}#${oneShot.outputIndex}`
  )
    throw new Error(
      `${layout.contractManifest} belongs to another hub-oracle nonce`,
    );
  const watcher = await loadWatcherModule(layout);
  const identity = await ensureWatcherReleaseBundle(layout, watcher, manifest);
  await watcher
    .watcherDeploymentReleaseFinalityAuthority(identity)
    .verifyForWorkflow({
      hubOraclePolicyId: deploymentManifestHubOraclePolicyId(manifest),
    });
  const expectedScheme = daBackendOf(context).scheme;
  if (manifest.da.scheme !== expectedScheme)
    throw new Error(
      `${layout.contractManifest} uses DA scheme "${manifest.da.scheme}", not "${expectedScheme}"`,
    );
  const { watcherInput, processInput } = watcherConfigs(context, watcher, {
    // The follower starts at the run's recorded origin.
    origin: recordedL1Origin(layout, oneShot),
    confirmationDepth: manifest.l1Finality.confirmationDepth,
    ...(expectedScheme === "celestia-v1"
      ? {}
      : { retainedDaPeer: retainedDaPeer(layout) }),
  });
  const fresh = ![
    layout.watcherRuntimeConfig,
    layout.watcherProcessConfig,
    layout.watcherData,
  ].some(existsSync);
  ensureSecrets(context, fresh);
  mkdirSync(layout.watcherData, { recursive: true, mode: 0o700 });
  writeOnceFile(layout.watcherRuntimeConfig, configText(watcherInput));
  writeOnceFile(layout.watcherProcessConfig, configText(processInput));
};

const WATCHER_ENV = {
  MALLOC_MMAP_THRESHOLD_: "131072",
  MIDGARD_CONFIG_MODE: "disabled",
  MIDGARD_DOTENV_MODE: "disabled",
} as const;

/**
 * The watcher's process. Its operations endpoint needs no credentials, but it
 * opens only after the watcher's startup catch-up, so the watcher gets a long
 * start grace.
 */
export const watcherServiceSpecs = (
  context: Pick<DeployContext, "layout" | "run" | "daBackend">,
): ServiceSpec[] => {
  const { layout, run } = context;
  const ports = servicePorts(run);
  const cli = join(layout.watcherRoot, "dist/cli.js");
  const operations = operationsEndpoint(ports.watcherOperations);
  return [
    {
      name: "watcher",
      command: process.execPath,
      args: [cli, "start", "--config", layout.watcherProcessConfig],
      cwd: layout.watcherRoot,
      env: {
        ...WATCHER_ENV,
        ...(daBackendOf(context).scheme === "celestia-v1"
          ? celestiaServiceEnv(layout, ports.celestiaBridge)
          : {}),
      },
      healthUrl: `${operations}/v1/status`,
      readyUrl: `${operations}/readyz`,
      startGraceMs: 60 * 60_000,
    },
  ];
};
