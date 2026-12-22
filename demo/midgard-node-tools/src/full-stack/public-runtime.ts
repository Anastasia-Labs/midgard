import { constants } from "node:fs";
import { access, lstat, mkdir, readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";

import { writeTextFileAtomic } from "@al-ft/midgard-core/atomic-write";
import { canonicalJson } from "@al-ft/midgard-core/canonical-json";
import {
  deploymentManifestHubOraclePolicyId,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  authenticatePublicHttpRelease,
  PUBLIC_NODE_SECRET_NAMES,
} from "mg-sequencer/commands/listen-public-http";

import {
  classificationOf,
  signDeploymentRelease,
  SIGNED_RELEASE_FILES,
} from "../sign-deployment-release.js";
import { celestiaContainerOverlay, isCelestiaStack } from "./celestia.js";
import { composeYaml, mountedFilesLabels, override } from "./compose-yaml.js";
import type { StackConfig } from "./config.js";
import { stackPaths } from "./deployment.js";
import { readJsonIfPresent } from "./journal.js";
import { nativeLedgerPaths } from "./native-ledger.js";
import { publicOriginHost } from "./node-tls.js";
import { publicRolesPath, type StackProcesses } from "./process.js";
import { CONTAINER, hostUser, privateDirectory } from "./public-containers.js";
import { renderNodePublicIngress } from "./public-ingress-config.js";
import {
  l2PeerEnvironment,
  l2PeerNodeNetworks,
  l2PeerRoute,
} from "./public-l2-peers.js";
import {
  MONITORING_IMAGES,
  monitoringPorts,
  publicMonitoringServices,
} from "./public-monitoring.js";
import { publicReadNode, READ_NODE } from "./public-read-node.js";
import {
  completedProvenancePath,
  completePublicReleaseInput,
  proverFundingKeyHash,
  readReleaseInput,
  stackBlueprintPath,
} from "./release.js";
import type { StackStep } from "./workflow.js";

/** The Postgres password file the public Postgres container reads, in the run directory. */
export const publicPostgresPasswordPath = (config: StackConfig) =>
  join(config.runDirectory, "postgres-password");

/**
 * The public stack's Compose overlay on the base files: the release's
 * digest-pinned role images, the node as the host user, host ports bound to
 * loopback, and Postgres reading its password from a private file rather than
 * its environment. The node drops the base files' env_file: Compose appends env_file lists across files, and
 * the stack's .env holds other roles' secrets, so it reads only the node.env
 * the services file adds (publicNodeServices). The node publishes no API
 * port: it serves HTTP only on its socket, behind the TLS ingress. The DA
 * port serves the stack's own committee, which dials the loopback.
 */
async function writePublicRoles(processes: StackProcesses) {
  const { env, config } = processes;
  const loopback = "127.0.0.1:";
  const node = {
    image: env.MIDGARD_PUBLIC_NODE_IMAGE!,
    pull_policy: "missing",
    user: hostUser(),
    cap_drop: ["ALL"],
    security_opt: ["no-new-privileges:true"],
    env_file: override([]),
  };
  const password = publicPostgresPasswordPath(config);
  await writeTextFileAtomic(password, env.POSTGRES_PASSWORD!, { mode: 0o600 });
  await writeTextFileAtomic(
    publicRolesPath(config),
    `${composeYaml({
      services: {
        "midgard-node": {
          ...node,
          ports: override([
            `${loopback}${monitoringPorts(env).sequencer}:9464`,
            `${loopback}\${MIDGARD_NODE_DA_HOST_PORT:-39002}:39002`,
          ]),
        },
        postgres: {
          image: env.MIDGARD_PUBLIC_POSTGRES_IMAGE!,
          pull_policy: "missing",
          ports: override([
            `${loopback}\${MIDGARD_POSTGRES_HOST_PORT:-5433}:5432`,
          ]),
          environment: override({
            POSTGRES_USER: "${POSTGRES_USER}",
            POSTGRES_DB: "${POSTGRES_DB}",
            POSTGRES_PASSWORD_FILE: CONTAINER.postgresPassword,
            PGDATA: "/var/lib/postgresql/data/pgdata",
          }),
          volumes: [`${password}:${CONTAINER.postgresPassword}:ro`],
        },
      },
    })}\n`,
    { mode: 0o644 },
  );
}

/**
 * Pulls the release's digest-pinned images and writes the overlay that pins
 * the node and Postgres to them, before any service starts.
 */
export async function preparePublicImages(processes: StackProcesses) {
  const { env, config } = processes;
  const images = [
    env.MIDGARD_PUBLIC_NODE_IMAGE!,
    env.MIDGARD_PUBLIC_POSTGRES_IMAGE!,
    env.MIDGARD_PUBLIC_INGRESS_IMAGE!,
    ...(config.attachedTo === undefined
      ? [env.MIDGARD_PUBLIC_READ_IMAGE!, ...MONITORING_IMAGES]
      : []),
  ];
  for (const [index, image] of images.entries())
    await processes.command(
      `public-image-pull-${index}`,
      "docker",
      ["pull", image],
      {},
      config.nodeRoot,
      "host",
    );
  await writePublicRoles(processes);
}

const releaseFile = (
  processes: StackProcesses,
  name: keyof typeof SIGNED_RELEASE_FILES,
) =>
  join(processes.config.public!.releaseDirectory, SIGNED_RELEASE_FILES[name]);

const sameJson = (left: unknown, right: unknown) =>
  canonicalJson(left, "classification") ===
  canonicalJson(right, "classification");

/** The classification the reference-script deployment used, as `checkPublicInputs` checked it. */
const deployedClassification = async (processes: StackProcesses) =>
  JSON.parse(
    await readFile(
      processes.config.public!.blueprintClassificationFile,
      "utf8",
    ),
  ) as unknown;

/**
 * Opens the public release as the node does, against the operator's trust
 * roots, for the manifest this deployment finalized, and with the
 * classification its reference-script deployment used.
 */
async function verifyPublicRelease(processes: StackProcesses) {
  const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(
    verifyFinalizedDeploymentManifest(
      await readJsonIfPresent(stackPaths(processes).manifest),
    ),
  );
  authenticatePublicHttpRelease({
    ...processes.env,
    MIDGARD_PUBLIC_RELEASE_AUTHORITY_FILE: releaseFile(processes, "authority"),
    MIDGARD_PUBLIC_RELEASE_PROVENANCE_FILE: releaseFile(
      processes,
      "provenance",
    ),
    MIDGARD_PUBLIC_RELEASE_TRUST_ROOTS_FILE:
      processes.config.public!.trustRootsFile,
    MIDGARD_PUBLIC_FINALIZED_MANIFEST_FILE: releaseFile(processes, "manifest"),
    MIDGARD_PUBLIC_HUB_ORACLE_POLICY_ID: hubOraclePolicyId,
    MIDGARD_DEPLOYMENT_PARAMETER_REGISTRY_FILE: releaseFile(
      processes,
      "parameterRegistry",
    ),
    MIDGARD_BLUEPRINT_CLASSIFICATION_FILE: releaseFile(
      processes,
      "classification",
    ),
  });
  if (
    !sameJson(
      JSON.parse(
        await readFile(releaseFile(processes, "classification"), "utf8"),
      ),
      await deployedClassification(processes),
    )
  )
    throw new Error(
      "its blueprint classification differs from public.blueprintClassificationFile",
    );
  return { hubOraclePolicyId };
}

/**
 * Reopens an existing public release; never signs over one. A release signed
 * out of band, or by an earlier run, must carry exactly the provenance this
 * stack completes for the deployment.
 */
async function reopenPublicRelease(processes: StackProcesses) {
  const directory = processes.config.public!.releaseDirectory;
  try {
    const opened = await verifyPublicRelease(processes);
    const completed = await readJsonIfPresent(
      completedProvenancePath(processes.config),
    );
    if (
      canonicalJson(
        await readJsonIfPresent(releaseFile(processes, "provenance")),
        "release provenance",
      ) !== canonicalJson(completed, "completed provenance")
    )
      throw new Error(
        `its ${SIGNED_RELEASE_FILES.provenance} differs from the provenance this stack completed, ${completedProvenancePath(processes.config)}`,
      );
    return opened;
  } catch (error) {
    throw new Error(
      `public.releaseDirectory ${directory} holds a release this deployment cannot use (${(error as Error).message}); move it aside so the stack signs a new one`,
    );
  }
}

/**
 * Once the deployment is final, the stack signs the public release
 * for it into public.releaseDirectory with the release input's signing key,
 * through the same code as the release signing command, which also opens
 * the written release as public listen does. A resume reopens and verifies
 * the release already there and never signs again.
 */
export function publicReleaseStep(processes: StackProcesses): StackStep {
  const directory = processes.config.public!.releaseDirectory;
  return {
    id: "public-release",
    reconcile: async () => {
      if ((await lstat(directory).catch(() => undefined)) === undefined)
        return { status: "retry" };
      await completePublicReleaseInput(processes);
      return { status: "complete", data: await reopenPublicRelease(processes) };
    },
    execute: async () => {
      // The operator's provenance, completed with this deployment's registry.
      const releaseInput = await completePublicReleaseInput(processes);
      if ((await lstat(directory).catch(() => undefined)) !== undefined)
        return reopenPublicRelease(processes);
      // The release's classification comes from its registry; the
      // reference-script deployment already used the operator's.
      const { deploymentParameterRegistry } =
        await readReleaseInput(releaseInput);
      if (
        !sameJson(
          classificationOf(deploymentParameterRegistry),
          await deployedClassification(processes),
        )
      )
        throw new Error(
          `This deployment's parameter registry classifies the unused validators differently from public.blueprintClassificationFile ${processes.config.public!.blueprintClassificationFile}, which the reference-script deployment used`,
        );
      await signDeploymentRelease({
        releaseInput,
        deploymentInfo: stackPaths(processes).manifest,
        blueprint: stackBlueprintPath(processes.config),
        output: directory,
        fundingPaymentKeyHash: proverFundingKeyHash(processes),
      });
      return reopenPublicRelease(processes);
    },
  };
}

/** The private configuration the public node container reads, in the run directory. */
const publicNodeConfigPath = (servicesDirectory: string) =>
  join(servicesDirectory, "node-config.json");

/** Writes the node container's private configuration: its secrets and DA identity. */
export async function writePublicNodeConfig(
  processes: StackProcesses,
  servicesDirectory: string,
) {
  const { env, config } = processes;
  const path = publicNodeConfigPath(servicesDirectory);
  const configData: Record<string, string> = Object.fromEntries(
    PUBLIC_NODE_SECRET_NAMES.map((name) => [name, env[name]!]),
  );
  if (isCelestiaStack(config)) {
    for (const key of [
      "P2P_PRIVATE_KEY_SOURCE",
      "MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE",
    ] as const) {
      if (env[key]?.trim()) configData[key] = env[key];
    }
  } else {
    configData.DA_LIBP2P_PRIVATE_KEY_SOURCE =
      env[config.da.producerTransportEnv]!;
  }
  await writeFile(path, JSON.stringify(configData), { mode: 0o600 });
  // A container runs as the host user and writes its database under the node directory.
  const db = join(config.nodeRoot, "db");
  await mkdir(db, { recursive: true, mode: 0o700 });
  await access(db, constants.W_OK).catch(() => {
    throw new Error(
      `${db} must be writable by the host user, which runs the public node`,
    );
  });
}

/**
 * The public node container's environment: the testing node's, without
 * secrets (they come from the mounted configuration, and a process setting
 * would override it), plus the mounted public inputs.
 */
export async function publicNodeEnvironment(
  processes: StackProcesses,
  nodeEnv: Record<string, string>,
) {
  const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(
    verifyFinalizedDeploymentManifest(
      await readJsonIfPresent(stackPaths(processes).manifest),
    ),
  );
  const env: Record<string, string> = { ...nodeEnv };
  for (const name of [
    ...PUBLIC_NODE_SECRET_NAMES,
    "DA_LIBP2P_PRIVATE_KEY_SOURCE",
    "P2P_PRIVATE_KEY_SOURCE",
    "MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE",
  ])
    delete env[name];
  return {
    ...env,
    MIDGARD_DOTENV_MODE: "disabled",
    MIDGARD_CONFIG_FILE: CONTAINER.config,
    HTTP_SOCKET_PATH: CONTAINER.httpSocket,
    MIDGARD_PUBLIC_RELEASE_TRUST_ROOTS_FILE: CONTAINER.trustRoots,
    MIDGARD_PUBLIC_RELEASE_AUTHORITY_FILE: `${CONTAINER.release}/${SIGNED_RELEASE_FILES.authority}`,
    MIDGARD_PUBLIC_RELEASE_PROVENANCE_FILE: `${CONTAINER.release}/${SIGNED_RELEASE_FILES.provenance}`,
    MIDGARD_BLUEPRINT_CLASSIFICATION_FILE: `${CONTAINER.release}/${SIGNED_RELEASE_FILES.classification}`,
    MIDGARD_PUBLIC_FINALIZED_MANIFEST_FILE: `${CONTAINER.release}/${SIGNED_RELEASE_FILES.manifest}`,
    MIDGARD_DEPLOYMENT_PARAMETER_REGISTRY_FILE: `${CONTAINER.release}/${SIGNED_RELEASE_FILES.parameterRegistry}`,
    MIDGARD_PUBLIC_HUB_ORACLE_POLICY_ID: hubOraclePolicyId,
    // The release image carries its own pinned L1 transport.
    L1_NODE_TRANSPORT_BINARY_PATH: CONTAINER.transport,
    ...(await l2PeerEnvironment(processes.config, env.L2_TX_PEERS)),
  };
}

/**
 * The host directory holding the node's HTTP socket, mounted into the node
 * and the ingress, which both run as the host user. Mode 0700: no other
 * user on the host can reach the socket.
 */
const publicHttpSocketDirectory = (servicesDirectory: string) =>
  join(servicesDirectory, "http-socket");

/**
 * The public node's Compose services: the release image (from
 * public-roles.yaml), its private and release mounts and its HTTP socket,
 * the TLS ingress in front of it and the read node the ingress sends L2 reads
 * to. The ingress publishes the node API host port (on every interface for a
 * first instance without public.ingressHostPort, on the loopback otherwise) and
 * public.ingressHostPort when set; the node has no HTTP port. With an instance
 * attached on the host, the two nodes also share a network
 * (public-l2-peers.ts). Given the watcher's `operationsEndpoint`, the stack's
 * monitoring is included.
 */
export async function publicNodeServices(
  processes: StackProcesses,
  input: {
    servicesDirectory: string;
    envFile: unknown;
    producer?: string;
    operationsEndpoint?: string;
  },
) {
  const { config, env } = processes;
  const inputs = config.public!;
  const ledger = nativeLedgerPaths(processes);
  const socketDirectory = publicHttpSocketDirectory(input.servicesDirectory);
  await privateDirectory(socketDirectory);
  const socketMount = `${socketDirectory}:${CONTAINER.httpSocketDirectory}`;
  const peerRoute = l2PeerRoute(config);
  const celestia = isCelestiaStack(config)
    ? celestiaContainerOverlay(env, "publish")
    : undefined;
  const volumes = [
    `${publicNodeConfigPath(input.servicesDirectory)}:${CONTAINER.config}:ro`,
    `${inputs.trustRootsFile}:${CONTAINER.trustRoots}:ro`,
    `${inputs.releaseDirectory}:${CONTAINER.release}:ro`,
    `${ledger.socketDirectory}:/ipc:ro`,
    `${ledger.directory}:/cardano-config:ro`,
    ...(celestia?.volumes.map((v) => `${v.source}:${v.target}:ro`) ?? []),
  ];
  // Written here so its digest labels the node: a changed secret or DA
  // identity recreates the container.
  await writePublicNodeConfig(processes, input.servicesDirectory);
  const services: Record<string, unknown> = {
    "midgard-node": {
      env_file: input.envFile,
      labels: await mountedFilesLabels([
        ...(input.producer === undefined ? [] : [input.producer]),
        publicNodeConfigPath(input.servicesDirectory),
        ...(celestia?.labelFiles ?? []),
      ]),
      volumes: [
        ...(input.producer === undefined
          ? []
          : [`${input.producer}:/app/stack/producer.json:ro`]),
        ...volumes,
        socketMount,
      ],
      healthcheck: {
        test: [
          "CMD",
          "node",
          "-e",
          `require('node:http').get({socketPath:'${CONTAINER.httpSocket}',path:'/readyz',headers:{'x-midgard-client-ip':'127.0.0.1'}},(r)=>process.exit(r.statusCode===200?0:1)).on('error',()=>process.exit(1))`,
        ],
      },
      ...l2PeerNodeNetworks(peerRoute),
    },
  };
  // A second instance (attached-config.ts) serves no reads: the stack's do.
  const readSocketMount =
    config.attachedTo === undefined
      ? `${await privateDirectory(join(input.servicesDirectory, "read-socket"))}:${CONTAINER.readSocketDirectory}`
      : undefined;
  if (readSocketMount !== undefined)
    services[READ_NODE] = await publicReadNode(processes, {
      socketMount: readSocketMount,
      ...(input.producer === undefined ? {} : { producer: input.producer }),
    });
  const ingressConfig = join(input.servicesDirectory, "public-ingress.conf");
  await writeFile(
    ingressConfig,
    await renderNodePublicIngress(
      config.nodeRoot,
      env,
      CONTAINER.httpSocket,
      readSocketMount === undefined ? undefined : CONTAINER.readSocket,
    ),
    { mode: 0o644 },
  );
  // A second instance (attached-config.ts) has no public port of its own.
  const api =
    inputs.ingressHostPort === null && config.attachedTo === undefined
      ? ""
      : "127.0.0.1:";
  services["public-ingress"] = {
    image: env.MIDGARD_PUBLIC_INGRESS_IMAGE!,
    pull_policy: "missing",
    user: hostUser(),
    read_only: true,
    cap_drop: ["ALL"],
    security_opt: ["no-new-privileges:true"],
    entrypoint: [],
    command: ["nginx", "-g", "daemon off;"],
    ports: [
      `${api}\${MIDGARD_NODE_API_HOST_PORT:-\${PORT:-3000}}:8443`,
      ...(inputs.ingressHostPort === null
        ? []
        : [`${inputs.ingressHostPort}:8443`]),
    ],
    volumes: [
      `${ingressConfig}:/etc/nginx/nginx.conf:ro`,
      `${inputs.tlsCertFile}:${CONTAINER.tlsCert}:ro`,
      `${inputs.tlsKeyFile}:${CONTAINER.tlsKey}:ro`,
      socketMount,
      ...(readSocketMount === undefined ? [] : [readSocketMount]),
    ],
    tmpfs: ["/tmp:rw,noexec,nosuid,size=32m"],
    // A network of its own: the ingress reaches the node only through the socket.
    // The user check calls it there by the public origin's name.
    networks: { public_ingress: { aliases: [publicOriginHost(env)] } },
    // Up before the node is ready, answering 503 with Retry-After until the
    // node's socket serves, so readiness polls through it see the node start.
    depends_on: { "midgard-node": { condition: "service_started" } },
    restart: "unless-stopped",
  };
  const monitoring =
    input.operationsEndpoint === undefined
      ? {}
      : await publicMonitoringServices(
          processes,
          input.operationsEndpoint,
          input.servicesDirectory,
        );
  return {
    services: { ...services, ...monitoring },
    networks: { public_ingress: {}, ...peerRoute?.networks },
    startServices: [
      "public-ingress",
      ...(readSocketMount === undefined ? [] : [READ_NODE]),
      ...Object.keys(monitoring),
    ],
  };
}
