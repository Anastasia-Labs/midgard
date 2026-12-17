import { basename, join, resolve } from "node:path";

import { type Network, walletFromSeed } from "@lucid-evolution/lucid";

import { l1KupmiosEnvironment } from "../../src/environment.js";
import { requireCommitteeDa } from "../../src/full-stack/celestia.js";
import { loadStackConfig } from "../../src/full-stack/config.js";
import { stackPaths } from "../../src/full-stack/deployment.js";
import {
  hostL1Node,
  nativeLedgerPaths,
} from "../../src/full-stack/native-ledger.js";
import { stackNodeTls } from "../../src/full-stack/node-tls.js";
import { StackProcesses } from "../../src/full-stack/process.js";
import {
  releasePaths,
  verifyStackRelease,
} from "../../src/full-stack/release.js";
import { readRuntimeConfiguration } from "../../src/full-stack/runtime.js";
import { deriveStackWallets } from "../../src/full-stack/wallets.js";
import { journeyNetwork } from "./journey-network.js";
import {
  readStackDaProducerManifest,
  stackDaProducerManifestPath,
} from "./stack-da-producer.js";
import {
  assembleStackJourneyContext,
  keyHashOf,
  requireStackJourneyRunId,
  STACK_JOURNEY_SEED_ENV,
  type StackJourneyLayout,
  type StackJourneyRole,
} from "./stack-journey-attachment.js";
import { readStackLateShiftLeadMs } from "./stack-late-shift.js";

/**
 * The stack node `.env` name of operator-2's DA producer libp2p key source:
 * the producer identity the committee admits for operator-2's node, which the
 * drill publishes its payloads as. Its value is a secret.
 */
const STACK_JOURNEY_DA_PRODUCER_KEY_ENV = "STACK_OPERATOR2_DA_TRANSPORT";

const requiredSeed = (
  env: Readonly<Record<string, string>>,
  name: string,
): string => {
  const value = env[name];
  if (value === undefined || value.trim() === "")
    throw new Error(`Set ${name} in the stack node environment`);
  return value;
};

/**
 * The wallet of the seed phrase `env[name]` holds. A malformed phrase is
 * refused by its variable's name alone, never by the parser's error.
 */
const requiredSeedWallet = (
  env: Readonly<Record<string, string>>,
  name: string,
  network: Network,
): Readonly<{ seedPhrase: string; address: string }> => {
  const seedPhrase = requiredSeed(env, name);
  let address: string;
  try {
    address = walletFromSeed(seedPhrase, { network }).address;
  } catch {
    throw new Error(`${name} is not a valid seed phrase`);
  }
  return { seedPhrase, address };
};

/**
 * The Compose project the stack's services run in: the `COMPOSE_PROJECT_NAME`
 * the operator Compose wrapper or the env file sets, else Compose's own
 * default, the node directory's name normalized.
 */
export const stackComposeProject = (
  nodeRoot: string,
  env: Readonly<Record<string, string | undefined>>,
): string => {
  const given = env.COMPOSE_PROJECT_NAME;
  const project =
    given !== undefined && given !== ""
      ? given
      : basename(resolve(nodeRoot))
          .toLowerCase()
          .replace(/[^a-z0-9_-]/gu, "")
          .replace(/^[_-]+/u, "");
  if (!/^[a-z0-9][a-z0-9_-]*$/u.test(project))
    throw new Error(
      `Stack Compose project ${JSON.stringify(project)} is not a Compose project name`,
    );
  return project;
};

/**
 * What a stack journey's timing reads: the node configuration that names the
 * stack's Shelley genesis, and the stack's deployment manifest.
 */
const stackTimingPaths = (processes: StackProcesses) =>
  Object.freeze({
    nodeConfigPath: join(nativeLedgerPaths(processes).directory, "config.json"),
    manifestPath: stackPaths(processes).manifest,
  });

/**
 * A stack's timing paths (`stackTimingPaths`) from its configuration file.
 * Safe at Vitest module load: it opens no provider.
 */
export const readStackJourneyTimingPaths = async (configPath: string) => {
  const { config, env } = await loadStackConfig(configPath);
  return stackTimingPaths(new StackProcesses(config, env));
};

/**
 * Where a stack-mode journey finds everything it reads, from the stack's own
 * configuration and environment: the files the e2e-stack writes, its L1
 * endpoints and local node, the watcher's Compose project, process
 * configuration and prover address, and the drill's
 * wallets (addresses and key hashes only, never their seeds). The journey's
 * own directory is `<runDirectory>/fault-journeys/<runId>`, off `/tmp`.
 */
export const resolveStackJourneyLayout = (
  processes: StackProcesses,
  runId: string,
): StackJourneyLayout => {
  requireStackJourneyRunId(runId);
  const { config, env } = processes;
  const network = journeyNetwork().network;
  const stackWallets = deriveStackWallets(config, env);
  const proverAddress = stackWallets.prover;
  if (proverAddress === undefined)
    throw new Error("The stack configures no watcher prover wallet");
  const honestOperator = stackWallets.operator;
  if (honestOperator === undefined)
    throw new Error("The stack configures no operator wallet");
  const wallets = Object.fromEntries(
    (Object.keys(STACK_JOURNEY_SEED_ENV) as StackJourneyRole[]).map((role) => {
      const seedEnv = STACK_JOURNEY_SEED_ENV[role];
      const { address } = requiredSeedWallet(env, seedEnv, network);
      return [role, { seedEnv, address, keyHash: keyHashOf(address) }];
    }),
  ) as Record<
    StackJourneyRole,
    Readonly<{ seedEnv: string; address: string; keyHash: string }>
  >;
  const stackKeys = new Map(
    Object.entries(stackWallets).map(([role, address]) => [
      keyHashOf(address),
      role,
    ]),
  );
  const drillKeys = new Set<string>();
  for (const [role, wallet] of Object.entries(wallets)) {
    const shared = stackKeys.get(wallet.keyHash);
    if (shared !== undefined || drillKeys.has(wallet.keyHash))
      throw new Error(
        `Drill ${role} key (${wallet.seedEnv}) is shared with ${shared === undefined ? "another drill wallet" : `the stack's ${shared} wallet`}`,
      );
    drillKeys.add(wallet.keyHash);
  }
  const node = hostL1Node(processes);
  const timingPaths = stackTimingPaths(processes);
  const { kupoUrl, ogmiosUrl } = l1KupmiosEnvironment(env);
  return Object.freeze({
    runId,
    stackRunDirectory: config.runDirectory,
    directory: join(config.runDirectory, "fault-journeys", runId),
    manifestPath: timingPaths.manifestPath,
    kupoUrl,
    ogmiosUrl,
    node: Object.freeze({
      socketPath: node.socketPath,
      binaryPath: node.binaryPath,
      nodeConfigPath: timingPaths.nodeConfigPath,
    }),
    watcher: Object.freeze({
      composeProject: stackComposeProject(config.nodeRoot, env),
      processConfigPath: join(
        config.watcher.configDirectory,
        "watcher-process.json",
      ),
    }),
    proverAddress,
    honestOperatorKeyHash: keyHashOf(honestOperator),
    wallets: Object.freeze(wallets),
  });
};

/**
 * Opens a stack-mode journey over a running e2e-stack: its configuration and
 * environment, its signed watcher release (the deployment authority in this
 * mode; the journey mints none), its manifest and L1.
 */
export const openStackJourneyContext = async (
  configPath: string,
  runId: string,
) => {
  const { config, env } = await loadStackConfig(configPath);
  const processes = new StackProcesses(config, env);
  const layout = resolveStackJourneyLayout(processes, runId);
  const release = await verifyStackRelease(processes);
  const { operationsEndpoint } = await readRuntimeConfiguration(processes);
  const { blueprint: blueprintPath } = await releasePaths(processes);
  const network = journeyNetwork().network;
  const committeeDa = requireCommitteeDa(config);
  return assembleStackJourneyContext({
    layout,
    stackConfig: config,
    nodeTls: stackNodeTls(config, env),
    release,
    operationsEndpoint,
    blueprintPath,
    seedPhrases: Object.fromEntries(
      (Object.keys(STACK_JOURNEY_SEED_ENV) as StackJourneyRole[]).map(
        (role) => [
          role,
          requiredSeedWallet(env, layout.wallets[role].seedEnv, network)
            .seedPhrase,
        ],
      ),
    ) as Record<StackJourneyRole, string>,
    daProducerManifest: await readStackDaProducerManifest({
      manifestPath: stackDaProducerManifestPath(config.runDirectory),
      operatorKey: {
        name: STACK_JOURNEY_DA_PRODUCER_KEY_ENV,
        source: requiredSeed(env, STACK_JOURNEY_DA_PRODUCER_KEY_ENV),
      },
      honestProducerKey: {
        name: committeeDa.producerTransportEnv,
        source: requiredSeed(env, committeeDa.producerTransportEnv),
      },
    }),
    faultCommit: { kind: "lateShift", leadMs: readStackLateShiftLeadMs(env) },
    // Operator-2's node may be stopped when the funding deposit falls due.
    ledgerOwnerAbsorber: "ourNode",
  });
};
