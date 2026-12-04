import { createHash } from "node:crypto";
import { mkdir, readFile } from "node:fs/promises";
import { join, resolve } from "node:path";

import type { L1Origin } from "@al-ft/midgard-core/l1-origin";
import { parse } from "dotenv";
import {
  parseWatcherConfig,
  parseWatcherProcessConfig,
  WATCHER_CONFIG_SCHEMA_VERSION,
} from "mg-challenger";

import { buildWatcherConfig } from "../watcher-config.js";
import { celestiaContainerOverlay, isCelestiaStack } from "./celestia.js";
import { mountedFilesLabels } from "./compose-yaml.js";
import { localUrl } from "./config.js";
import { readJsonIfPresent, writeDurableJson } from "./journal.js";
import { nativeLedgerPaths } from "./native-ledger.js";
import { runL1Origin } from "./origin.js";
import type { StackProcesses } from "./process.js";
import { prepareStackRelease } from "./release.js";

/** Release signatures and measured funding profiles are inputs, never fabricated. */
export async function generateWatcherServices(
  processes: StackProcesses,
  publicDaMultiaddr?: string,
) {
  const { watcher } = processes.config;
  const celestia = isCelestiaStack(processes.config);
  if (
    !resolve(watcher.configDirectory).startsWith(
      `${resolve(processes.config.runDirectory)}/`,
    )
  )
    throw new Error(
      "Generated watcher configuration must live inside the run directory",
    );
  const templateInput = await readJsonIfPresent(watcher.processTemplate);
  if (
    parseWatcherProcessConfig(templateInput).watcherConfig.l1.source
      .sourceMode !== "local_node"
  )
    throw new Error("Require local-node watcher chain sync");
  // Refuses a release whose signature covers another deployment manifest.
  await prepareStackRelease(processes);
  const env = parse(await readFile(watcher.composeEnvFile));
  const requiredKeys = celestia
    ? ["WATCHER_ROLLBACK_KEY_FILE", "WATCHER_PROVER_KEY_FILE"]
    : [
        "WATCHER_ROLLBACK_KEY_FILE",
        "WATCHER_PROVER_KEY_FILE",
        "WATCHER_AVAILABILITY_KEY_FILE",
      ];
  for (const key of requiredKeys)
    if (!env[key])
      throw new Error(`Missing ${key} in watcher Compose environment`);
  await mkdir(watcher.configDirectory, { recursive: true, mode: 0o700 });
  const l1Directory = nativeLedgerPaths(processes).directory;
  const genesis = await readFile(join(l1Directory, "shelley-genesis.json"));
  const genesisIdentitySha256 = createHash("sha256")
    .update(genesis)
    .digest("hex");
  const { input, config: processConfig } = stackWatcherProcessConfig(
    templateInput,
    {
      genesisIdentitySha256,
      ...(celestia ? {} : { publicDaMultiaddr: publicDaMultiaddr! }),
      // The origin step restored the run's origin before this step runs.
      l1Origin: runL1Origin(processes.env),
      // A public stack's watcher dials its retained DA's public name; celestia-v1 has no peers.
      stackLoopbackPeers: !celestia && processes.config.public === undefined,
    },
  );
  localUrl(processConfig.operationsEndpoint);
  const generated = [
    join(watcher.configDirectory, "watcher-process.json"),
    join(watcher.configDirectory, "watcher-runtime.json"),
  ];
  await writeDurableJson(generated[0]!, input);
  await writeDurableJson(generated[1]!, input.watcherConfig);
  const celestiaOverlay = celestia
    ? celestiaContainerOverlay(processes.env, "read")
    : undefined;
  const source = await renderWatcherCompose(processes, {
    env,
    operationsEndpoint: processConfig.operationsEndpoint,
    l1Directory,
  });
  // A changed generated configuration recreates the watcher's container.
  const service = source.services.watcher!;
  service.labels = {
    ...service.labels,
    ...(await mountedFilesLabels([
      ...generated,
      ...(celestiaOverlay?.labelFiles ?? []),
    ])),
  };
  return { ...source, operationsEndpoint: processConfig.operationsEndpoint };
}

/**
 * The stack watcher's process configuration: the operator template (as read
 * from its file), bound to this run's genesis, retained-DA peer (or `celestia-v1`
 * with `da.peers: []`) and L1 origin. `input` is what to write, and `config` is
 * the watcher's own parse of it. The parse adds derived fields (a peer's id)
 * that the watcher refuses when it reads them back, so only `input` is ever written.
 */
export function stackWatcherProcessConfig(
  templateInput: unknown,
  run: {
    genesisIdentitySha256: string;
    publicDaMultiaddr?: string;
    l1Origin: L1Origin | undefined;
    stackLoopbackPeers: boolean;
  },
) {
  const base = parseWatcherProcessConfig(templateInput).watcherConfig;
  const celestia = run.publicDaMultiaddr === undefined;
  const { input } = buildWatcherConfig(
    { WATCHER_CONFIG_SCHEMA_VERSION, parseWatcherConfig },
    {
      mode: base.mode,
      network: base,
      source: {
        ...base.l1.source,
        chainSync: {
          ...base.l1.source.chainSync,
          genesisIdentitySha256: run.genesisIdentitySha256,
        },
      },
      origin: run.l1Origin,
      finalityDepth: base.l1.finality.depth,
      ...(celestia
        ? { daScheme: "celestia-v1" as const, daPeers: [] }
        : {
            daPeers: [
              {
                identity: "public-retained-da",
                multiaddr: run.publicDaMultiaddr!,
              },
            ],
          }),
      stackLoopbackPeers: celestia ? false : run.stackLoopbackPeers,
      storagePath: base.storage.path,
      rollbackAuthorityKeySource: base.storage.rollbackAuthorityKeySource,
      proverKeySource: base.proverWallet.keySource,
      limits: base,
    },
  );
  const rawTemplate = templateInput as Record<string, unknown>;
  const processBase = celestia
    ? Object.fromEntries(
        Object.entries(rawTemplate).filter(([key]) => key !== "availability"),
      )
    : rawTemplate;
  const processInput = {
    ...processBase,
    watcherConfig: input,
  };
  return {
    input: processInput,
    config: parseWatcherProcessConfig(processInput),
  };
}

const SECRET_MOUNTS = {
  "/run/secrets/rollback_key": "WATCHER_ROLLBACK_KEY_FILE",
  "/run/secrets/prover_key": "WATCHER_PROVER_KEY_FILE",
  "/run/secrets/availability_key": "WATCHER_AVAILABILITY_KEY_FILE",
} as const;
const explicitPort = (url: string) => {
  const port = new URL(url).port;
  if (!port) throw new Error(`Watcher endpoint ${url} needs an explicit port`);
  return port;
};

/**
 * Renders the watcher's own Compose file from the validated watcher env file
 * alone: the node stack's environment would otherwise take precedence over it.
 */
export async function renderWatcherCompose(
  processes: StackProcesses,
  input: {
    env: Record<string, string>;
    operationsEndpoint: string;
    l1Directory: string;
  },
) {
  const { config } = processes;
  const celestia = isCelestiaStack(config);
  const ports = {
    WATCHER_OPERATIONS_PORT: explicitPort(input.operationsEndpoint),
  };
  const taken = [
    Number(new URL(config.endpoint).port),
    ...(celestia
      ? []
      : [
          config.da.ports.database,
          config.da.ports.retainedTransport,
          ...config.da.members.flatMap((_, index) => [
            config.da.ports.committeeApiBase + index,
            config.da.ports.committeeTransportBase + index,
          ]),
        ]),
  ];
  if (taken.includes(Number(ports.WATCHER_OPERATIONS_PORT)))
    throw new Error(
      "The watcher operations port must differ from node and DA ports",
    );
  const ipc = join(config.nodeRoot, "cardano/ipc");
  const source = (await processes.command(
    "watcher-compose-configuration",
    "docker",
    [
      "compose",
      "--env-file",
      config.watcher.composeEnvFile,
      "-f",
      "compose.yaml",
      "config",
      "--format",
      "json",
    ],
    {
      ...input.env,
      // compose.yaml requires WATCHER_AVAILABILITY_KEY_FILE for standalone committee-v1;
      // under celestia-v1 we satisfy schema rendering and immediately strip the mount below.
      ...(celestia && !input.env.WATCHER_AVAILABILITY_KEY_FILE
        ? { WATCHER_AVAILABILITY_KEY_FILE: "/dev/null" }
        : {}),
      MIDGARD_L1_CONFIG_DIR: input.l1Directory,
      MIDGARD_L1_IPC_DIR: ipc,
      ...ports,
    },
    resolve(config.nodeRoot, "../mg-challenger"),
    "host",
  )) as {
    services: Record<
      string,
      {
        image?: string;
        labels?: Record<string, string>;
        environment?: Record<string, string>;
        volumes: {
          source: string;
          target: string;
          type: string;
          read_only?: boolean;
        }[];
      }
    >;
    volumes: Record<string, Record<string, unknown>>;
  };
  const watcherService = source.services.watcher!;
  if (celestia) {
    watcherService.volumes = watcherService.volumes.filter(
      (value) => value.target !== "/run/secrets/availability_key",
    );
  }
  const volume = (target: string) => {
    const found = watcherService.volumes.find(
      (value) => value.target === target,
    );
    if (!found) throw new Error(`Watcher Compose is missing ${target}`);
    return found;
  };
  // Checked equals mounted: every secret comes from the validated env file.
  const requiredMounts = celestia
    ? Object.entries(SECRET_MOUNTS).filter(
        ([target]) => target !== "/run/secrets/availability_key",
      )
    : Object.entries(SECRET_MOUNTS);
  for (const [target, key] of requiredMounts)
    if (resolve(volume(target).source) !== resolve(input.env[key]!))
      throw new Error(
        `Watcher ${target} is not ${key} from ${config.watcher.composeEnvFile}`,
      );
  if (celestia) {
    const overlay = celestiaContainerOverlay(processes.env, "read");
    if (Object.keys(overlay.env).length > 0) {
      watcherService.environment = {
        ...watcherService.environment,
        ...overlay.env,
      };
    }
    watcherService.volumes.push(...overlay.volumes);
  }
  for (const [target, path] of [
    [
      "/etc/midgard/watcher-process.json",
      join(config.watcher.configDirectory, "watcher-process.json"),
    ],
    [
      "/etc/midgard/watcher-runtime.json",
      join(config.watcher.configDirectory, "watcher-runtime.json"),
    ],
    ["/etc/midgard/bundles", config.watcher.releaseDirectory],
    ["/cardano-config", input.l1Directory],
    ["/ipc", ipc],
  ] as const)
    volume(target).source = path;
  // One image per Compose project, as for the node and DA images.
  source.services.watcher!.image = "midgard-watcher:${COMPOSE_PROJECT_NAME}";
  // Project-scoped on purpose: the stack's watcher keeps its own state, never
  // a standalone mg-challenger deployment's volumes.
  for (const value of Object.values(source.volumes)) delete value.name;
  return source;
}
