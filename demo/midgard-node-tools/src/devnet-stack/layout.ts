import { existsSync, readFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { parse as parseDotenv } from "dotenv";

/** Every path the devnet controller owns, derived from one run directory. */
export type Layout = ReturnType<typeof makeLayout>;

const repoRootFromBundle = (): string => {
  // dist/devnet-stack.js -> demo/midgard-node-tools -> demo -> repository.
  const here = dirname(fileURLToPath(import.meta.url));
  for (const candidate of [
    resolve(here, "../../.."),
    resolve(here, "../../../.."),
  ])
    if (existsSync(join(candidate, "onchain/plutarch/midgard-plutarch.cabal")))
      return candidate;
  throw new Error(`cannot locate the repository root from ${here}`);
};

export const makeLayout = (runDir: string) => {
  const repoRoot = repoRootFromBundle();
  const demo = join(repoRoot, "demo");
  const isolatedChainRoot = join(
    demo,
    "midgard-node-tools/devnet/isolated-chain",
  );
  const state = join(runDir, "stack");
  return {
    runDir,
    repoRoot,
    nodeRoot: join(demo, "mg-sequencer"),
    mgNodeRoot: join(demo, "mg-node"),
    daRoot: join(demo, "da-committee-node"),
    watcherRoot: join(demo, "mg-challenger"),
    transportRoot: join(demo, "l1-node-transport"),
    toolsRoot: join(demo, "midgard-node-tools"),
    userCliRoot: join(demo, "midgard-user-cli"),
    isolatedChainRoot,
    isolatedChainScripts: join(isolatedChainRoot, "scripts"),
    composeFile: join(isolatedChainRoot, "compose.yaml"),
    runEnv: join(runDir, "run.env"),
    /** Restart policy + socket mode for the L1 containers (written by us). */
    supervisedComposeFile: join(state, "compose.supervised.yaml"),
    state,
    identities: join(state, "identities.json"),
    journal: join(state, "journal.json"),
    daBackendConfig: join(state, "da-backend.json"),
    celestiaHome: join(state, "celestia"),
    lock: join(state, "controller.lock"),
    logs: join(state, "logs"),
    stepLogs: join(state, "logs/steps"),
    bin: join(state, "bin"),
    artifacts: join(state, "artifacts"),
    blueprint: join(state, "artifacts/plutus.json"),
    cardanoSocket: join(runDir, "cardano/ipc/node.socket"),
    hostCardanoConfig: join(runDir, "config/host-config.json"),
    deploymentInfo: join(runDir, "deploymentInfo"),
    contractManifest: join(
      runDir,
      "deploymentInfo/contract-deployment-info.json",
    ),
    deploymentRunState: join(
      runDir,
      "deploymentInfo/deployment-run-state.json",
    ),
    producerManifest: join(runDir, "deploymentInfo/da-producer-manifest.json"),
    committeeManifest: (index: number) =>
      join(runDir, `deploymentInfo/da-committee-${index}-manifest.json`),
    nodeData: join(state, "node"),
    mgNodeData: join(state, "mg-node"),
    committeeData: (index: number) => join(state, `da-committee-${index}`),
    supervisorPid: join(state, "supervisor.pid"),
    /** Digest of the service set the running supervisor was started with. */
    supervisorSpecs: join(state, "supervisor.specs"),
    supervisorEvents: join(state, "logs/supervisor.ndjson"),
    serviceLog: (name: string) => join(state, `logs/${name}.log`),
    journeyDir: join(state, "journey"),
    /** One JSON line per chaos drill; `.restore.json` beside it is an owed restore. */
    drillsLog: join(state, "logs/drills.ndjson"),
    shelleyGenesis: join(runDir, "genesis/shelley-genesis.json"),
    /** The watcher's signed release, secrets, configs and stores. */
    watcher: join(state, "watcher"),
    /** ed25519 key that signs the watcher's deployment identity; never rotated. */
    watcherTrustRootKey: join(state, "watcher/trust-root.pem"),
    watcherSecret: (name: string) => join(state, `watcher/secrets/${name}`),
    watcherRelease: join(state, "watcher/release"),
    watcherRuntimeConfig: join(state, "watcher/config/watcher.json"),
    watcherProcessConfig: join(state, "watcher/config/watcher-process.json"),
    watcherData: join(state, "watcher/data"),
  };
};

/**
 * Safe byte cap for `cardano/ipc/node.socket` (Linux `sockaddr_un.sun_path` is
 * 108 bytes including NUL; matches `HTTP_SOCKET_PATH` in `mg-sequencer`).
 */
export const MAX_CARDANO_SOCKET_PATH_BYTES = 100;

/**
 * Fails fast before building or generating L1 if `--run-dir` yields a Cardano
 * Unix socket path that exceeds Linux's `sun_path` limit.
 */
export const assertCardanoSocketPathLength = (
  layout: Pick<Layout, "runDir" | "cardanoSocket">,
): void => {
  const byteLength = Buffer.byteLength(layout.cardanoSocket, "utf8");
  if (byteLength <= MAX_CARDANO_SOCKET_PATH_BYTES) return;
  const suffixBytes = byteLength - Buffer.byteLength(layout.runDir, "utf8");
  const maxRunDirBytes = Math.max(
    1,
    MAX_CARDANO_SOCKET_PATH_BYTES - suffixBytes,
  );
  throw new Error(
    `Cardano Unix socket path ${layout.cardanoSocket} is ${byteLength.toString()} bytes, exceeding the ${MAX_CARDANO_SOCKET_PATH_BYTES.toString()}-byte limit (Linux sun_path max is 108 bytes); pass a shorter --run-dir (at most ${maxRunDirBytes.toString()} UTF-8 bytes)`,
  );
};

export const ISOLATED_CHAIN_POSTGRES_TUNING_KEYS = [
  "MIDGARD_ISOLATED_CHAIN_POSTGRES_MAX_CONNECTIONS",
  "MIDGARD_ISOLATED_CHAIN_POSTGRES_SHARED_BUFFERS",
  "MIDGARD_ISOLATED_CHAIN_POSTGRES_EFFECTIVE_CACHE_SIZE",
  "MIDGARD_ISOLATED_CHAIN_POSTGRES_WORK_MEM",
  "MIDGARD_ISOLATED_CHAIN_POSTGRES_MAINTENANCE_WORK_MEM",
  "MIDGARD_ISOLATED_CHAIN_POSTGRES_MAX_WAL_SIZE",
  "MIDGARD_ISOLATED_CHAIN_POSTGRES_SYNCHRONOUS_COMMIT",
] as const;

export const pickIsolatedChainPostgresTuningEnv = (
  source: Readonly<Record<string, string | undefined>>,
): Readonly<Record<string, string>> => {
  const picked: Record<string, string> = {};
  for (const key of ISOLATED_CHAIN_POSTGRES_TUNING_KEYS) {
    const value = source[key]?.trim();
    if (value !== undefined && value.length > 0) picked[key] = value;
  }
  return picked;
};

export type RunEnv = {
  readonly runId: string;
  readonly composeProject: string;
  readonly networkMagic: number;
  readonly ogmiosPort: number;
  readonly kupoPort: number;
  readonly postgresPort: number;
  readonly postgresUser: string;
  readonly postgresPassword: string;
  readonly postgresDatabase: string;
  readonly cardanoImage: string;
  readonly postgresImage: string;
  /** Host-port offset of this checkout; every service port shifts by it. */
  readonly portOffset: number;
  /** Optional PostgreSQL tuning overrides recorded in `run.env`. */
  readonly postgresTuning?: Readonly<Record<string, string>>;
};

export const readRunEnv = (layout: Layout): RunEnv => {
  const env = parseDotenv(readFileSync(layout.runEnv, "utf8"));
  const need = (name: string): string => {
    const value = env[name];
    if (value === undefined || value === "")
      throw new Error(`${layout.runEnv} is missing ${name}`);
    return value;
  };
  if (
    resolve(need("MIDGARD_ISOLATED_CHAIN_RUN_DIR")) !== resolve(layout.runDir)
  )
    throw new Error("run.env belongs to a different run directory");
  const ogmiosPort = Number(need("MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT"));
  const postgresTuning = pickIsolatedChainPostgresTuningEnv(env);
  return {
    runId: need("MIDGARD_ISOLATED_CHAIN_RUN_ID"),
    composeProject: need("MIDGARD_ISOLATED_CHAIN_COMPOSE_PROJECT"),
    networkMagic: Number(need("MIDGARD_ISOLATED_CHAIN_NETWORK_MAGIC")),
    ogmiosPort,
    kupoPort: Number(need("MIDGARD_ISOLATED_CHAIN_KUPO_PORT")),
    postgresPort: Number(need("MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT")),
    postgresUser: need("MIDGARD_ISOLATED_CHAIN_POSTGRES_USER"),
    postgresPassword: need("MIDGARD_ISOLATED_CHAIN_POSTGRES_PASSWORD"),
    postgresDatabase: need("MIDGARD_ISOLATED_CHAIN_POSTGRES_DATABASE"),
    cardanoImage: need("MIDGARD_ISOLATED_CHAIN_CARDANO_NODE_IMAGE"),
    postgresImage: need("MIDGARD_ISOLATED_CHAIN_POSTGRES_IMAGE"),
    portOffset: ogmiosPort - 2337,
    ...(Object.keys(postgresTuning).length > 0 ? { postgresTuning } : {}),
  };
};

/** Node 1 uses 3000 and its mg-node replica uses 3001. */
export const furtherNodePorts = (
  run: Pick<RunEnv, "portOffset">,
  node: number,
) => ({
  http: 3000 + run.portOffset + node,
  metrics: 9464 + run.portOffset + node - 1,
  libp2p: 39004 + run.portOffset + node,
});

/** Validate the complete listener set at preflight, including nodes joining later. */
export const servicePorts = (
  run: Pick<RunEnv, "portOffset" | "ogmiosPort" | "kupoPort" | "postgresPort">,
  committeeSize = 2,
  furtherNodes = 0,
) => {
  const ports = {
    nodeHttp: 3000 + run.portOffset,
    mgNodeHttp: 3001 + run.portOffset,
    nodeMetrics: 9464 + run.portOffset,
    committeeApi: (index: number) => 8787 + run.portOffset + index,
    // Preserve the original pair at 39001/39004. Further operators start at 39006.
    committeeLibp2p: (index: number) =>
      (index < 2 ? 39001 + 3 * index : 39020 + index) + run.portOffset,
    producerLibp2p: 39002 + run.portOffset,
    retainedLibp2p: 39003 + run.portOffset,
    watcherOperations: 7402 + run.portOffset,
    publicRetainedDaHealth: 7406 + run.portOffset,
    celestiaBridge: 26758 + run.portOffset,
    celestiaRpc: 26757 + run.portOffset,
    celestiaGrpc: 9190 + run.portOffset,
  };
  const allocated = [
    ports.nodeHttp,
    ports.mgNodeHttp,
    ports.nodeMetrics,
    ...Array.from({ length: committeeSize }, (_, index) => [
      ports.committeeApi(index),
      ports.committeeLibp2p(index),
    ]).flat(),
    ...Array.from({ length: furtherNodes }, (_, index) =>
      Object.values(furtherNodePorts(run, index + 2)),
    ).flat(),
    ports.producerLibp2p,
    ports.retainedLibp2p,
    ports.watcherOperations,
    ports.publicRetainedDaHealth,
    ports.celestiaBridge,
    ports.celestiaRpc,
    ports.celestiaGrpc,
    run.ogmiosPort,
    run.kupoPort,
    run.postgresPort,
  ];
  if (
    allocated.some(
      (port) => !Number.isInteger(port) || port < 1 || port > 65535,
    )
  )
    throw new Error("devnet service ports must be valid TCP ports");
  if (new Set(allocated).size !== allocated.length)
    throw new Error("devnet service ports must not overlap");
  return ports;
};
