import { chmod, mkdir } from "node:fs/promises";
import { isIPv4 } from "node:net";
import { join } from "node:path";

import { writeTextFileAtomic } from "@al-ft/midgard-core/atomic-write";
import { formatL1Origin } from "@al-ft/midgard-core/l1-origin";
import {
  generateDaLibp2pRuntimeManifest,
  writeDaLibp2pRuntimeManifest,
} from "mg-sequencer/da/libp2p-runtime-manifest";

import { L1OriginUndeterminedError } from "../l1-origin.js";
import { requireCommitteeDa } from "./celestia.js";
import { configureStackCommittee } from "./committee.js";
import { checkoutImageBuild, mountedFilesLabels } from "./compose-yaml.js";
import { stackPaths } from "./deployment.js";
import { readJsonIfPresent } from "./journal.js";
import {
  containerChainSync,
  containerNativeLedger,
  shareWithContainers,
} from "./native-ledger.js";
import { runL1Origin } from "./origin.js";
import type { StackProcesses } from "./process.js";

const BLOB_DIRECTORY = "/var/lib/midgard-da-blobs";
/** Project-scoped, so two stacks on one host never overwrite each other's image. */
const STACK_DA_IMAGE = "midgard-stack-da:${COMPOSE_PROJECT_NAME}";

/** The public retained-DA reader's login and the only tables it may read. */
export const STACK_DA_READER_ROLE = "midgard_da_reader";
const STACK_DA_READER_TABLES = [
  "committee_blocks",
  "committee_block_blobs",
] as const;

/**
 * The reader's table grants in one member's database, run once the committee
 * node has created its tables. It first removes every other table privilege,
 * including the default privileges earlier stacks granted on every table, so
 * the role never reaches a follower or private committee table. Only member
 * 0's database is served; the others keep no table grant at all.
 */
export const stackDaReaderGrantSql = (signerIndex: number): string =>
  [
    `ALTER DEFAULT PRIVILEGES FOR ROLE midgard_da_writer IN SCHEMA public REVOKE ALL ON TABLES FROM ${STACK_DA_READER_ROLE};`,
    `REVOKE ALL ON ALL TABLES IN SCHEMA public FROM ${STACK_DA_READER_ROLE};`,
    ...(signerIndex === 0
      ? [
          `GRANT SELECT ON ${STACK_DA_READER_TABLES.join(", ")} TO ${STACK_DA_READER_ROLE};`,
        ]
      : []),
  ].join(" ");

export async function writePrivateEnv(
  path: string,
  env: Record<string, string>,
) {
  const body = Object.entries(env)
    .map(([key, value]) => {
      if (/\r|\n/.test(value))
        throw new Error(
          `Multiline ${key} is not supported in a Compose environment file`,
        );
      return `${key}=${JSON.stringify(value.replaceAll("$", "$$"))}`;
    })
    .join("\n");
  await writeTextFileAtomic(path, `${body}\n`, { mode: 0o600 });
}

/**
 * The host's address on Docker's default bridge, which containers reach as
 * host.docker.internal. The members listen there because, outside Docker
 * Desktop, the node's container cannot reach the host's loopback.
 */
async function dockerGateway(processes: StackProcesses) {
  const network = (await processes.command(
    "docker-bridge-network",
    "docker",
    ["network", "inspect", "bridge", "--format", "{{json .IPAM}}"],
    {},
    processes.config.nodeRoot,
    "host",
  )) as { Config?: { Gateway?: string }[] } | null;
  const gateway = network?.Config?.map(({ Gateway }) => Gateway).find(
    (address) => address !== undefined && isIPv4(address),
  );
  if (gateway === undefined)
    throw new Error(
      "Docker's default bridge network has no IPv4 gateway, so the node's container could not reach the DA committee on this host",
    );
  return gateway;
}

export async function generateDaServices(processes: StackProcesses) {
  const { config, env } = processes;
  const da = requireCommitteeDa(config);
  const directory = join(config.runDirectory, "services");
  await mkdir(directory, { recursive: true, mode: 0o700 });
  const manifestPath = stackPaths(processes).manifest;
  // A public contract manifest the DA containers read as their own user.
  await shareWithContainers(manifestPath);
  const threshold = Number(env.DA_THRESHOLD);
  if (
    !Number.isSafeInteger(threshold) ||
    threshold < 1 ||
    threshold > da.members.length
  )
    throw new Error(
      "Set the exact configured DA_THRESHOLD before running the stack",
    );
  // Each committee follower starts from the run's origin, which the origin
  // step restored; without it no committee environment is written.
  const origin = runL1Origin(env);
  if (origin === undefined)
    throw new L1OriginUndeterminedError(
      "the run has no L1 origin yet, so no committee environment is written",
    );
  const committeeL1Origin = formatL1Origin(origin);
  const members = (await configureStackCommittee(config, env)).map((member) => {
    const { signerIndex } = member;
    return {
      signerIndex,
      daVkey: member.daVkey,
      seedEnv: member.seedEnv,
      libp2pPrivateKeySource: env[member.transportEnv]!,
      roles: ["committee", "retrieval"],
      endpoint: { port: da.ports.committeeTransportBase + signerIndex },
    };
  });
  const common = {
    contractDeploymentInfoPath: manifestPath,
    network: "Preprod",
    producerPrivateKeySource: env[da.producerTransportEnv]!,
    publicRetainedDaPrivateKeySource: env[da.retainedTransportEnv]!,
    committeeMembers: members,
    threshold,
    publicRetainedDaPort: da.ports.retainedTransport,
    // A public stack announces its retained DA at its public DNS name; a
    // preprod-testing stack's watcher reaches it on this host.
    ...(config.public?.retainedDaHost === undefined
      ? {}
      : { publicRetainedDaPublicHost: config.public.retainedDaHost }),
  };
  const producer = join(directory, "producer.json");
  await writeDaLibp2pRuntimeManifest(
    producer,
    await generateDaLibp2pRuntimeManifest({
      ...common,
      target: "producer",
      profile: "producer-container-committee-host",
    }),
  );
  await writeDaLibp2pRuntimeManifest(
    join(directory, "producer-host.json"),
    await generateDaLibp2pRuntimeManifest({
      ...common,
      target: "producer",
      producerPort: Number(env.MIDGARD_NODE_DA_HOST_PORT ?? 39002),
      profile: "host",
    }),
  );
  const mount = (source: string, target: string) => `${source}:${target}:ro`;
  const build = checkoutImageBuild(config.nodeRoot, "da-committee-node");
  const services: Record<string, unknown> = {};
  const writerPassword = env[da.databasePasswordEnv]!;
  const readerPassword = env[da.readerPasswordEnv]!;
  if (writerPassword === readerPassword)
    throw new Error("DA reader and writer passwords must differ");
  const pgEnv = join(directory, "da-postgres.env");
  await writePrivateEnv(pgEnv, {
    POSTGRES_USER: "midgard_da_writer",
    POSTGRES_PASSWORD: writerPassword,
    POSTGRES_DB: "midgard_da_0",
    STACK_DA_READER_PASSWORD: readerPassword,
  });
  const init = join(directory, "da-postgres-init.sh");
  // Container users (postgres, node) read these; an explicit mode is not masked by the umask.
  await writeTextFileAtomic(
    init,
    `#!/bin/sh\nset -eu\nreader_password_sql=$(printf '%s' "$STACK_DA_READER_PASSWORD" | sed "s/'/''/g")\nprintf "CREATE ROLE midgard_da_reader LOGIN PASSWORD '%s';\\n" "$reader_password_sql" | psql -v ON_ERROR_STOP=1 --username "$POSTGRES_USER" --dbname "$POSTGRES_DB"\nfor index in ${members.map((member) => member.signerIndex).join(" ")}; do\n  database="midgard_da_$index"\n  if [ "$index" != 0 ]; then createdb --username "$POSTGRES_USER" "$database"; fi\n  printf '%s\\n' 'GRANT CONNECT ON DATABASE '"$database"' TO midgard_da_reader;' 'GRANT USAGE ON SCHEMA public TO midgard_da_reader;' | psql -v ON_ERROR_STOP=1 --username "$POSTGRES_USER" --dbname "$database"\ndone\n`,
    { mode: 0o644 },
  );
  services["da-postgres"] = {
    image: "postgres:15.15-alpine",
    restart: "unless-stopped",
    env_file: [pgEnv],
    ports: [`127.0.0.1:${da.ports.database}:5432`],
    volumes: [
      "da-postgres-data:/var/lib/postgresql/data",
      mount(init, "/docker-entrypoint-initdb.d/10-reader.sh"),
    ],
    healthcheck: {
      test: ["CMD-SHELL", "pg_isready -U midgard_da_writer -d midgard_da_0"],
      interval: "2s",
      timeout: "3s",
      retries: 60,
    },
  };
  const gateway = await dockerGateway(processes);
  for (const member of members) {
    const memberManifest = join(
      directory,
      `committee-${member.signerIndex}.json`,
    );
    await writeDaLibp2pRuntimeManifest(
      memberManifest,
      await generateDaLibp2pRuntimeManifest({
        ...common,
        target: "committee",
        profile: "host",
        localSignerIndex: member.signerIndex,
        alsoListenOn: [gateway],
        admittedProducerMultiaddrs: da.admittedProducers ?? [],
        producerPort: Number(env.MIDGARD_NODE_DA_HOST_PORT ?? 39002),
      }),
    );
    // Public peer identities and addresses only; the node user in the image reads it.
    await chmod(memberManifest, 0o644);
    const envFile = join(directory, `committee-${member.signerIndex}.env`);
    await writePrivateEnv(envFile, {
      MIDGARD_DEPLOYMENT_MANIFEST_PATH: "/config/committee.json",
      MIDGARD_CONTRACT_DEPLOYMENT_INFO_PATH: "/config/manifest.json",
      CARDANO_LOCAL_NODE_AUTHORITY_ID: "local-cardano-node",
      L1_ORIGIN: committeeL1Origin,
      ...containerNativeLedger(processes).env,
      DA_LIBP2P_PRIVATE_KEY_SOURCE: member.libp2pPrivateKeySource,
      DA_SIGNER_INDEX: String(member.signerIndex),
      DA_SIGNER_KEY_SOURCE: `cardano-seed:${env[member.seedEnv]}`,
      DA_BLOB_STORE_PATH: BLOB_DIRECTORY,
      // Only member 0 answers availability challenges. Its journal must stay
      // private when the public reader mounts this member's blobs.
      ...(member.signerIndex === 0
        ? {
            DA_AVAILABILITY_SUBMITTER_KEY_SOURCE: `seed:${env[config.wallets.daResponder!.seedEnv]}`,
            DA_AVAILABILITY_JOURNAL_PATH:
              "/var/lib/midgard-da/availability-journal.jsonl",
          }
        : {}),
      DA_COMMITTEE_DATABASE_URL: `postgresql://midgard_da_writer:${encodeURIComponent(writerPassword)}@127.0.0.1:${da.ports.database}/midgard_da_${member.signerIndex}`,
      DA_COMMITTEE_API_HOST: "127.0.0.1",
      DA_COMMITTEE_API_PORT: String(
        da.ports.committeeApiBase + member.signerIndex,
      ),
    });
    services[`da-committee-${member.signerIndex}`] = {
      build,
      image: STACK_DA_IMAGE,
      network_mode: "host",
      restart: "unless-stopped",
      env_file: [envFile],
      labels: await mountedFilesLabels([memberManifest, manifestPath]),
      volumes: [
        mount(memberManifest, "/config/committee.json"),
        mount(manifestPath, "/config/manifest.json"),
        mount(
          join(config.watcher.configDirectory, "cardano"),
          "/cardano-config",
        ),
        `${join(config.nodeRoot, "cardano/ipc")}:/ipc`,
        containerChainSync(processes).volume,
        `da-committee-${member.signerIndex}-blobs:${BLOB_DIRECTORY}`,
        ...(member.signerIndex === 0
          ? ["da-committee-0-state:/var/lib/midgard-da"]
          : []),
      ],
      depends_on: { "da-postgres": { condition: "service_healthy" } },
    };
  }
  const publicEnv = join(directory, "retained.env");
  await writePrivateEnv(publicEnv, {
    MIDGARD_DEPLOYMENT_MANIFEST_PATH: "/config/committee.json",
    MIDGARD_CONTRACT_DEPLOYMENT_INFO_PATH: "/config/manifest.json",
    DA_PUBLIC_RETAINED_DA_ENABLED: "true",
    DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH: BLOB_DIRECTORY,
    DA_PUBLIC_RETAINED_DA_PRIVATE_KEY_SOURCE: env[da.retainedTransportEnv]!,
    DA_PUBLIC_RETAINED_DA_DATABASE_ROLE: "midgard_da_reader",
    DA_PUBLIC_RETAINED_DA_DATABASE_URL: `postgresql://midgard_da_reader:${encodeURIComponent(readerPassword)}@127.0.0.1:${da.ports.database}/midgard_da_0`,
  });
  services["public-retained-da"] = {
    build,
    image: STACK_DA_IMAGE,
    command: ["dist/public-retained-da.js"],
    network_mode: "host",
    restart: "unless-stopped",
    env_file: [publicEnv],
    labels: await mountedFilesLabels([
      join(directory, "committee-0.json"),
      manifestPath,
    ]),
    volumes: [
      mount("da-committee-0-blobs", BLOB_DIRECTORY),
      mount(join(directory, "committee-0.json"), "/config/committee.json"),
      mount(manifestPath, "/config/manifest.json"),
    ],
    depends_on: { "da-postgres": { condition: "service_healthy" } },
  };
  return {
    directory,
    services,
    producer,
    volumes: {
      "da-committee-0-state": {},
      ...Object.fromEntries(
        members.map((member) => [
          `da-committee-${member.signerIndex}-blobs`,
          {},
        ]),
      ),
    },
  };
}

/**
 * The deployment fingerprint (the hub-oracle policy id) and committee peer ids
 * by signer index, from the generated committee manifest.
 */
export async function committeeExpectation(servicesDir: string) {
  const committee = (await readJsonIfPresent(
    join(servicesDir, "committee-0.json"),
  )) as {
    deployment: { fingerprint: string };
    da_committee: { members: { signer_index: number; peer_id: string }[] };
  };
  const peerIds: string[] = [];
  for (const member of committee.da_committee.members)
    peerIds[member.signer_index] = member.peer_id;
  return { hubOraclePolicyId: committee.deployment.fingerprint, peerIds };
}

/** Grants `midgard_da_reader` read-only access to each member's database. */
export async function grantDaPublicReaders(
  processes: StackProcesses,
  compose: string,
) {
  for (const signerIndex of requireCommitteeDa(processes.config).members.keys())
    await processes.compose(
      `public-reader-grant-${signerIndex}`,
      [
        "exec",
        "-T",
        "da-postgres",
        "psql",
        "-v",
        "ON_ERROR_STOP=1",
        "-U",
        "midgard_da_writer",
        "-d",
        `midgard_da_${signerIndex}`,
        "-c",
        stackDaReaderGrantSql(signerIndex),
      ],
      compose,
    );
}
