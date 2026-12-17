import { execFile, spawn } from "node:child_process";
import { existsSync, readFileSync } from "node:fs";
import { join } from "node:path";

import { verifyFinalizedDeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  loadWatcherVerifiedDeploymentAuthority,
  loadWatcherWorkflowFundingProfileOverlay,
  matchesWatcherSignedDeploymentManifest,
  parseWatcherProcessConfig,
} from "mg-challenger";
import { parseDaProducerPublicationManifest } from "mg-sequencer/da/libp2p-producer";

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
import { alive, lockOwner } from "../../src/devnet-stack/lock.js";
import { releasePaths } from "../../src/devnet-stack/watcher-release.js";
import { isJourneyOperationsConnectionRefused } from "./operations.js";
import {
  OPERATOR_NODE_SERVICE,
  OPERATOR_READINESS_READ_TIMEOUT_MS,
  type OperatorNodeControl,
  type OperatorNodeReadiness,
} from "./operator-pause.js";
import {
  assembleStackJourneyContext,
  keyHashOf,
  requireStackJourneyRunId,
  STACK_JOURNEY_SEED_ENV,
  type StackJourneyRole,
} from "./stack-journey-attachment.js";
import { JourneyTransportError } from "./transport-failure.js";
import type { WatcherEvidenceExec } from "./watcher-evidence-reader.js";

/**
 * Operator-2 of a devnet stack run: its first further node. The stack's own
 * node is node 1, and `up --further-nodes` counts the others from 2.
 */
export const DEVNET_STACK_OPERATOR2_NODE = 2;

/**
 * Which of operator-2's own wallets play the drill's roles on a devnet
 * stack. A further node has four funded wallets and no others, and the
 * drill holds its node stopped throughout, so nothing else spends them:
 * - `operator`: operator-2's key, which signs the fault's commit;
 * - `ledgerOwner`: its merge wallet, which owns the L2 outputs the fault
 *   transactions spend;
 * - `funding`: its settlement wallet, which pays the ledger owner's deposit
 *   and operator-2's re-onboarding bonds.
 */
const DEVNET_STACK_DRILL_WALLETS = Object.freeze({
  operator: "operator",
  ledgerOwner: "merge",
  funding: "settlement",
} as const);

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

const nodeEndpoint = (port: number) => `http://127.0.0.1:${port.toString()}`;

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

/** Operator-2's node HTTP endpoint on a devnet stack run. */
export const devnetStackOperator2Endpoint = (runDirectory: string) => {
  const layout = makeLayout(runDirectory);
  return nodeEndpoint(
    furtherNodePorts(readRunEnv(layout), DEVNET_STACK_OPERATOR2_NODE).http,
  );
};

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
 * --further-nodes 1`, then `join-node --node 2`): the run's own sequencer,
 * `mg-node`, committee and watcher play every role but the adversary, and
 * the drill signs as operator-2, the run's node 2, with that node's own
 * wallets and DA producer identity. The journey's directory is
 * `<runDirectory>/stack/fault-journeys/<runId>`.
 */
export const openDevnetStackJourneyContext = async (
  runDirectory: string,
  runId: string,
) => {
  requireStackJourneyRunId(runId);
  const layout = deployedLayout(runDirectory);
  const run = readRunEnv(layout);
  const identities = requireCompleteIdentities(
    readJsonIfPresent<Identities>(layout.identities),
  );
  const operator2 = furtherNode(layout, DEVNET_STACK_OPERATOR2_NODE);
  const operator2Layout = furtherNodeLayout(layout, operator2.node);
  const seedPhrases = Object.fromEntries(
    (Object.keys(STACK_JOURNEY_SEED_ENV) as StackJourneyRole[]).map((role) => [
      role,
      operator2.seeds[DEVNET_STACK_DRILL_WALLETS[role]],
    ]),
  ) as Record<StackJourneyRole, string>;
  const wallets = Object.fromEntries(
    (Object.keys(STACK_JOURNEY_SEED_ENV) as StackJourneyRole[]).map((role) => {
      const { address } = walletInfo(seedPhrases[role]);
      return [
        role,
        {
          seedEnv: `node ${operator2.node.toString()}'s ${DEVNET_STACK_DRILL_WALLETS[role]} wallet`,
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
  const ports = servicePorts(run);
  return assembleStackJourneyContext({
    layout: Object.freeze({
      runId,
      stackRunDirectory: runDirectory,
      directory: join(layout.state, "fault-journeys", runId),
      manifestPath: layout.contractManifest,
      kupoUrl: nodeEndpoint(run.kupoPort),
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
      honestOperatorKeyHash: walletInfo(identities.seeds.operator)
        .paymentKeyHash,
      wallets: Object.freeze(wallets),
    }),
    stackConfig: Object.freeze({
      endpoint: nodeEndpoint(ports.nodeHttp),
      // The stack's replica serves the reads; its sequencer serves none.
      readEndpoint: nodeEndpoint(ports.mgNodeHttp),
      ...DEVNET_STACK_JOURNEY_SETTINGS,
    }),
    nodeTls: undefined,
    release: await verifyDevnetStackRelease(layout),
    operationsEndpoint: processConfig.operationsEndpoint,
    blueprintPath: releasePaths(layout).blueprint,
    seedPhrases,
    // Node 2's own manifest: the committee admits its identity, and its
    // announce addresses already name it.
    daProducerManifest: parseDaProducerPublicationManifest(
      JSON.parse(readFileSync(operator2Layout.producerManifest, "utf8")),
      { DA_LIBP2P_PRIVATE_KEY_SOURCE: `seed:${operator2.libp2p}` },
    ),
    // The run's own watcher removes a fault within seconds of its commit,
    // sooner than the shortest late-shift lead.
    faultCommit: { kind: "inShift" },
  });
};

/** How long one devnet-stack controller command may run before it is killed. */
const CONTROLLER_COMMAND_TIMEOUT_MS = 120_000;

/** The supervisor's record of a service's last start and what followed it. */
const lastRun = (eventsPath: string, service: string) => {
  if (!existsSync(eventsPath)) return undefined;
  const events = readFileSync(eventsPath, "utf8")
    .split("\n")
    .filter((line) => line.trim() !== "")
    .map(
      (line) =>
        JSON.parse(line) as {
          event?: string;
          service?: string;
          code?: number | null;
        },
    )
    .filter((event) => event.service === service);
  const started = events.map((event) => event.event).lastIndexOf("start");
  if (started === -1) return undefined;
  return events.slice(started + 1).find((event) => event.event === "exit");
};

/**
 * Operator-2's node as the devnet stack runs it: a `node-2` service under
 * its own supervisor, which this stops (the supervisor stops its service)
 * and starts again through the run's controller (`join-node --no-register
 * --no-wait`). Its data, database and journal stay. Its exit code is the one
 * its supervisor recorded for the service's last start.
 */
export const devnetStackOperatorNodeControl = (
  runDirectory: string,
): OperatorNodeControl => {
  const layout = makeLayout(runDirectory);
  const own = furtherNodeLayout(layout, DEVNET_STACK_OPERATOR2_NODE);
  const service = `node-${DEVNET_STACK_OPERATOR2_NODE.toString()}`;
  const endpoint = devnetStackOperator2Endpoint(runDirectory);
  const startCommand = [
    process.execPath,
    join(layout.toolsRoot, "dist/devnet-stack.js"),
    "join-node",
    "--run-dir",
    runDirectory,
    "--node",
    DEVNET_STACK_OPERATOR2_NODE.toString(),
    "--no-register",
    "--no-wait",
  ];
  return Object.freeze({
    name: `${runDirectory} ${service}`,
    stop: async () => {
      const pid = lockOwner(own.supervisorPid);
      if (pid === undefined) return;
      process.kill(pid, "SIGTERM");
      const deadline = performance.now() + CONTROLLER_COMMAND_TIMEOUT_MS;
      while (alive(pid)) {
        if (performance.now() >= deadline)
          throw new Error(
            `Operator-2's supervisor ${pid.toString()} did not stop within ${CONTROLLER_COMMAND_TIMEOUT_MS.toString()} ms`,
          );
        await new Promise((resolve) => setTimeout(resolve, 250));
      }
    },
    start: () =>
      new Promise<void>((resolve, reject) => {
        execFile(
          startCommand[0]!,
          startCommand.slice(1),
          {
            cwd: "/",
            encoding: "utf8",
            timeout: CONTROLLER_COMMAND_TIMEOUT_MS,
          },
          (error, _stdout, stderr) => {
            if (error === null) resolve();
            else
              reject(
                new Error(
                  `Could not start operator-2's node of ${runDirectory}: ${stderr.trim().split("\n").slice(-5).join(" | ") || error.message}`,
                  { cause: error },
                ),
              );
          },
        );
      }),
    startCommand,
    // The supervisor outlives its service only while it restarts it, so a
    // live supervisor is a node that runs or is about to.
    runningServices: () =>
      Promise.resolve(
        lockOwner(own.supervisorPid) === undefined
          ? []
          : [OPERATOR_NODE_SERVICE],
      ),
    exitCode: () => {
      const exit = lastRun(own.supervisorEvents, service);
      // A service a signal ended has no code; it did not exit cleanly.
      return Promise.resolve(exit === undefined ? undefined : (exit.code ?? 1));
    },
    readReadiness: async (): Promise<OperatorNodeReadiness> => {
      let response: Response;
      try {
        response = await fetch(new URL("/readyz", endpoint), {
          signal: AbortSignal.timeout(OPERATOR_READINESS_READ_TIMEOUT_MS),
        });
      } catch (cause) {
        if (isJourneyOperationsConnectionRefused(cause))
          return { reachable: false };
        throw cause;
      }
      const text = await response.text();
      let body: unknown = text;
      try {
        body = JSON.parse(text);
      } catch {
        // A non-JSON answer still proves something is serving the port.
      }
      return { reachable: true, httpStatus: response.status, body };
    },
  });
};

/**
 * The devnet stack's watcher, a host process: the reader script runs with
 * this Node in the watcher's own package directory, where the watcher's
 * process resolves `./dist/index.js`, and reads the journal that process
 * writes. A reader that did not run is a `JourneyTransportError`.
 */
export const devnetStackWatcherEvidenceExec = (
  runDirectory: string,
): WatcherEvidenceExec => {
  const { watcherRoot } = makeLayout(runDirectory);
  return ({ script, request }) =>
    new Promise((resolve, reject) => {
      const child = spawn(
        process.execPath,
        ["--input-type=module", "-e", script, request],
        { cwd: watcherRoot, stdio: ["ignore", "pipe", "pipe"] },
      );
      const stdout: Buffer[] = [];
      const stderr: Buffer[] = [];
      const timer = setTimeout(() => child.kill("SIGKILL"), 120_000);
      child.stdout.on("data", (chunk: Buffer) => stdout.push(chunk));
      child.stderr.on("data", (chunk: Buffer) => stderr.push(chunk));
      child.on("error", (cause) => {
        clearTimeout(timer);
        reject(
          new JourneyTransportError(
            `Could not read the devnet stack watcher's evidence: ${cause.message}`,
            { cause },
          ),
        );
      });
      child.on("close", (code) => {
        clearTimeout(timer);
        if (code === 0) resolve(Buffer.concat(stdout).toString("utf8"));
        else
          reject(
            new JourneyTransportError(
              `Could not read the devnet stack watcher's evidence: ${Buffer.concat(stderr).toString("utf8").trim().split("\n").slice(-5).join(" | ") || `the reader exited with code ${String(code)}`}`,
            ),
          );
      });
    });
};
