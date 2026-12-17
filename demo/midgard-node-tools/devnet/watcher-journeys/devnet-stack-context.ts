import { existsSync, readFileSync } from "node:fs";
import { join } from "node:path";

import { verifyFinalizedDeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  loadWatcherVerifiedDeploymentAuthority,
  loadWatcherWorkflowFundingProfileOverlay,
  matchesWatcherSignedDeploymentManifest,
  parseWatcherProcessConfig,
} from "mg-challenger";
import { parseDaProducerPublicationManifest } from "mg-sequencer/da/libp2p-producer";
import { midgardContractsFromDeploymentManifest } from "mg-sequencer/services/midgard-contracts.midgard-contracts-from-deployment-manifest";

import { readJsonIfPresent } from "../../src/devnet-stack/durable.js";
import {
  furtherNode,
  furtherNodeLayout,
} from "../../src/devnet-stack/further-nodes.js";
import {
  type Identities,
  requireCompleteIdentities,
  walletInfo,
  walletInfos,
} from "../../src/devnet-stack/identities.js";
import {
  furtherNodePorts,
  type Layout,
  makeLayout,
  readRunEnv,
  servicePorts,
} from "../../src/devnet-stack/layout.js";
import { releasePaths } from "../../src/devnet-stack/watcher-release.js";
import {
  chooseDevnetStackAdversary,
  DEFAULT_DEVNET_STACK_DRILL_ROLES,
  type DevnetStackDrillRoles,
  readDevnetStackAppointment,
  recordedDevnetStackDrillRoles,
  requestedDevnetStackAdversary,
  resolveDevnetStackDrillRoles,
} from "./devnet-stack-drill-roles.js";
import { journeyNetwork } from "./journey-network.js";
import {
  assembleStackJourneyContext,
  keyHashOf,
  requireStackJourneyRunId,
  STACK_JOURNEY_SEED_ENV,
  type StackJourneyRole,
} from "./stack-journey-attachment.js";

/**
 * Whose wallets play the drill's roles on a devnet stack.
 * - `operator`: the adversary node's operator key, which signs the fault's
 *   commit while the drill holds that node stopped.
 * - `ledgerOwner`: node 2's merge wallet, whose key owns the L2 outputs the
 *   fault transactions spend. The drill signs only L2 transactions with it.
 * - `funding`: node 2's reference-script wallet, which pays the ledger
 *   owner's deposit and the adversary's re-onboarding bonds. A further node
 *   publishes no reference scripts, so no running process spends it and the
 *   drill may pay from it while every node runs.
 */
const DEVNET_STACK_DRILL_WALLET_NODE = 2;

const nodeEndpoint = (port: number) => `http://127.0.0.1:${port.toString()}`;

/** The HTTP endpoint of node `node` of a devnet stack run. */
export const devnetStackNodeEndpoint = (runDirectory: string, node: number) => {
  const run = readRunEnv(makeLayout(runDirectory));
  return nodeEndpoint(
    node === 1 ? servicePorts(run).nodeHttp : furtherNodePorts(run, node).http,
  );
};

/** One operator node of a devnet stack run, as the drill addresses it. */
const drillNode = (layout: Layout, identities: Identities, node: number) => {
  const endpoint = devnetStackNodeEndpoint(layout.runDir, node);
  if (node === 1)
    return Object.freeze({
      node,
      operatorSeed: identities.seeds.operator,
      libp2p: identities.libp2p.producer,
      producerManifest: layout.producerManifest,
      endpoint,
    });
  const further = furtherNode(layout, node);
  return Object.freeze({
    node,
    operatorSeed: further.seeds.operator,
    libp2p: further.libp2p,
    producerManifest: furtherNodeLayout(layout, node).producerManifest,
    endpoint,
  });
};

/**
 * The stack journey's settings on a devnet stack, where no stack
 * configuration file names them: the deposit that funds the drill's ledger
 * owner, the transfer our node commits, and how long the journey waits for
 * our node to commit one (two operators take turns, so a wait can span a
 * whole shift of operator-2's). `up` gives the watcher's prover 50,000 ADA of
 * capital besides its fee runway; the drill refuses one below a fifth of
 * that capital.
 */
const DEVNET_STACK_JOURNEY_SETTINGS = Object.freeze({
  timeoutMs: 4 * 60 * 60_000,
  journey: Object.freeze({
    depositLovelace: "20000000",
    transferLovelace: "10000000",
  }),
  wallets: Object.freeze({
    prover: Object.freeze({ minimumLovelace: "10000000000" }),
  }),
});

const deployedLayout = (runDirectory: string): Layout => {
  const layout = makeLayout(runDirectory);
  for (const path of [
    layout.contractManifest,
    layout.watcherProcessConfig,
    layout.identities,
  ])
    if (!existsSync(path))
      throw new Error(
        `${runDirectory} is not a deployed devnet stack run: ${path} is missing; start it with devnet-stack up --further-nodes 1`,
      );
  return layout;
};

/**
 * What a stack journey's timing reads of a devnet stack run: the node
 * configuration that names its Shelley genesis, and its deployment manifest.
 */
export const devnetStackJourneyTimingPaths = (runDirectory: string) => {
  const layout = makeLayout(runDirectory);
  return Object.freeze({
    nodeConfigPath: layout.hostCardanoConfig,
    manifestPath: layout.contractManifest,
  });
};

const journeyDirectory = (layout: Layout, runId: string) =>
  join(layout.state, "fault-journeys", runId);

/**
 * The roles a journey run attaches with: the ones it recorded when it
 * opened, and until then the default.
 */
export const devnetStackDrillRoles = (runDirectory: string, runId: string) =>
  recordedDevnetStackDrillRoles(
    journeyDirectory(makeLayout(runDirectory), runId),
  ) ?? DEFAULT_DEVNET_STACK_DRILL_ROLES;

/** The run's signed watcher release, checked as `ensureWatcherRelease` wrote it. */
const verifyDevnetStackRelease = async (layout: Layout) => {
  const paths = releasePaths(layout);
  const release = await loadWatcherVerifiedDeploymentAuthority({
    path: paths.authority,
    ruleBundlePath: paths.rules,
  });
  const manifest = verifyFinalizedDeploymentManifest(
    readJsonIfPresent(layout.contractManifest),
  );
  if (
    !matchesWatcherSignedDeploymentManifest(
      release.deploymentIdentity,
      manifest,
    )
  )
    throw new Error(
      `Watcher release is signed for another deployment manifest than ${layout.contractManifest}`,
    );
  await loadWatcherWorkflowFundingProfileOverlay({
    bundlePath: paths.fundingProfiles,
    deploymentIdentity: release.deploymentIdentity,
  });
  return release;
};

/**
 * Opens a stack-mode journey over a running devnet stack (`devnet-stack up
 * --further-nodes 1`, then `join-node --node 2`): the run's own `mg-node`,
 * committee and watcher play their own roles, one of its two operator nodes
 * is the adversary the drill signs as, with that node's operator key and DA
 * producer identity, and the other is the honest node. The journey's
 * directory is `<runDirectory>/stack/fault-journeys/<runId>`.
 *
 * The adversary is the node whose operator can commit the fault soonest
 * (`chooseDevnetStackAdversary`), or the one the environment names, and is
 * recorded in the journey's directory so that a resumed run keeps it. With
 * `assign: false` (a command that signs nothing, such as the replay
 * warm-up) nothing is chosen or recorded.
 */
export const openDevnetStackJourneyContext = async (
  runDirectory: string,
  runId: string,
  options: Readonly<{
    assign?: boolean;
    env?: Readonly<Record<string, string | undefined>>;
  }> = {},
) => {
  requireStackJourneyRunId(runId);
  const layout = deployedLayout(runDirectory);
  const run = readRunEnv(layout);
  const identities = requireCompleteIdentities(
    readJsonIfPresent<Identities>(layout.identities),
  );
  const directory = journeyDirectory(layout, runId);
  const kupoUrl = nodeEndpoint(run.kupoPort);
  const nodes = {
    1: drillNode(layout, identities, 1),
    2: drillNode(layout, identities, 2),
  };
  const roles: DevnetStackDrillRoles =
    options.assign === false
      ? devnetStackDrillRoles(runDirectory, runId)
      : await resolveDevnetStackDrillRoles({
          journeyDirectory: directory,
          requested: requestedDevnetStackAdversary(options.env ?? process.env),
          choose: async () =>
            chooseDevnetStackAdversary({
              appointment: await readDevnetStackAppointment({
                kupoUrl,
                schedulerPolicyId: midgardContractsFromDeploymentManifest(
                  journeyNetwork().network,
                  verifyFinalizedDeploymentManifest(
                    readJsonIfPresent(layout.contractManifest),
                  ),
                  layout.contractManifest,
                ).scheduler.policyId,
              }),
              nowMs: Date.now(),
              shiftDurationMs: Number(SDK.SHIFT_DURATION_MS),
              operators: {
                1: walletInfo(nodes[1].operatorSeed).paymentKeyHash,
                2: walletInfo(nodes[2].operatorSeed).paymentKeyHash,
              },
            }),
        });
  const adversary = nodes[roles.adversaryNode as 1 | 2];
  const honest = nodes[roles.honestNode as 1 | 2];
  const walletNode = furtherNode(layout, DEVNET_STACK_DRILL_WALLET_NODE);
  const drillWallets: Record<
    StackJourneyRole,
    Readonly<{ seedPhrase: string; name: string }>
  > = {
    operator: {
      seedPhrase: adversary.operatorSeed,
      name: `node ${adversary.node.toString()}'s operator wallet`,
    },
    ledgerOwner: {
      seedPhrase: walletNode.seeds.merge,
      name: `node ${walletNode.node.toString()}'s merge wallet`,
    },
    funding: {
      seedPhrase: walletNode.seeds.referenceScript,
      name: `node ${walletNode.node.toString()}'s reference-script wallet`,
    },
  };
  const roleNames = Object.keys(STACK_JOURNEY_SEED_ENV) as StackJourneyRole[];
  const seedPhrases = Object.fromEntries(
    roleNames.map((role) => [role, drillWallets[role].seedPhrase]),
  ) as Record<StackJourneyRole, string>;
  const wallets = Object.fromEntries(
    roleNames.map((role) => {
      const { address } = walletInfo(seedPhrases[role]);
      return [
        role,
        {
          seedEnv: drillWallets[role].name,
          address,
          keyHash: keyHashOf(address),
        },
      ];
    }),
  ) as Record<
    StackJourneyRole,
    Readonly<{ seedEnv: string; address: string; keyHash: string }>
  >;
  const processConfig = parseWatcherProcessConfig(
    readJsonIfPresent(layout.watcherProcessConfig),
  );
  return assembleStackJourneyContext({
    layout: Object.freeze({
      runId,
      stackRunDirectory: runDirectory,
      directory,
      manifestPath: layout.contractManifest,
      kupoUrl,
      ogmiosUrl: nodeEndpoint(run.ogmiosPort),
      node: Object.freeze({
        socketPath: layout.cardanoSocket,
        binaryPath: join(layout.bin, "midgard-l1-node-transport"),
        nodeConfigPath: layout.hostCardanoConfig,
      }),
      watcher: Object.freeze({
        composeProject: undefined,
        processConfigPath: layout.watcherProcessConfig,
      }),
      proverAddress: walletInfos(identities).watcherProver.address,
      honestOperatorKeyHash: walletInfo(honest.operatorSeed).paymentKeyHash,
      wallets: Object.freeze(wallets),
    }),
    stackConfig: Object.freeze({
      endpoint: honest.endpoint,
      // The stack's replica serves the reads; its sequencers serve none.
      readEndpoint: nodeEndpoint(servicePorts(run).mgNodeHttp),
      ...DEVNET_STACK_JOURNEY_SETTINGS,
    }),
    nodeTls: undefined,
    release: await verifyDevnetStackRelease(layout),
    operationsEndpoint: processConfig.operationsEndpoint,
    blueprintPath: releasePaths(layout).blueprint,
    seedPhrases,
    // The adversary node's own manifest: the committee admits its identity,
    // and its announce addresses already name it.
    daProducerManifest: parseDaProducerPublicationManifest(
      JSON.parse(readFileSync(adversary.producerManifest, "utf8")),
      { DA_LIBP2P_PRIVATE_KEY_SOURCE: `seed:${adversary.libp2p}` },
    ),
    // The run's own watcher removes a fault within seconds of its commit,
    // sooner than the shortest late-shift lead.
    faultCommit: { kind: "inShift" },
    // Every operator's node runs until the drill stages its first fault.
    ledgerOwnerAbsorber: "anyOperator",
  });
};
