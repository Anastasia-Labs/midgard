#!/usr/bin/env node
import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import { loadRuntimeConfig } from "@al-ft/midgard-core/runtime-config";

import { PublicRetainedDaListener } from "./da/libp2p/PublicRetainedDaListener.js";
import { loadPublicRetainedDaRuntimeConfig } from "./public-retained-da-config.js";
import {
  listenPublicRetainedDaHealth,
  probePublicRetainedDaStore,
  type PublicRetainedDaHealthServer,
} from "./public-retained-da-health.js";
import { stopPublicRetainedDaRuntime } from "./public-retained-da-runtime.js";
import {
  openPublicRetainedDaBlobs,
  PostgresPublicRetainedDaStore,
} from "./store/public-retained-da.js";

const main = async (): Promise<void> => {
  if (process.argv.includes("--help")) {
    printHelp();
    return;
  }
  if (process.argv.length > 2) {
    throw new Error("midgard-public-retained-da does not accept arguments");
  }
  loadRuntimeConfig();
  const config = await loadPublicRetainedDaRuntimeConfig();
  const identity = await loadDaLibp2pIdentity(
    config.publicRetainedDa.privateKeySource,
  );
  if (identity.peerId !== config.publicRetainedDa.peerId) {
    throw new Error(
      "DA_PUBLIC_RETAINED_DA_PRIVATE_KEY_SOURCE does not match public_retained_da.peer_id",
    );
  }
  const blobs = openPublicRetainedDaBlobs(config.blobStorePath);
  const store = await PostgresPublicRetainedDaStore.open({
    databaseUrl: config.databaseUrl,
    expectedRole: config.databaseRole,
    deploymentFingerprint: config.deploymentFingerprint,
  });
  const listener = new PublicRetainedDaListener({
    deploymentFingerprint: config.deploymentFingerprint,
    config: config.publicRetainedDa,
    store,
    blobs,
    privateKey: identity.privateKey,
  });
  try {
    await listener.start();
  } catch (error) {
    await stopPublicRetainedDaRuntime({ listener, store }).catch(
      () => undefined,
    );
    throw error;
  }
  process.stdout.write(
    `midgard-public-retained-da listening on ${listener.getMultiaddrs().join(", ")}\n`,
  );
  const health = await listenHealthFromEnv(listener, store).catch(
    async (error: unknown) => {
      await stopPublicRetainedDaRuntime({ listener, store }).catch(
        () => undefined,
      );
      throw error;
    },
  );
  try {
    await waitForShutdown(listener, store);
  } finally {
    await health?.close();
  }
};

/**
 * `/healthz` and `/readyz` for the reader's supervisor, on
 * DA_PUBLIC_RETAINED_DA_HEALTH_PORT (DA_PUBLIC_RETAINED_DA_HEALTH_HOST,
 * default 127.0.0.1). Without a port the reader serves no HTTP at all.
 */
const listenHealthFromEnv = async (
  listener: PublicRetainedDaListener,
  store: PostgresPublicRetainedDaStore,
): Promise<PublicRetainedDaHealthServer | undefined> => {
  const port = process.env.DA_PUBLIC_RETAINED_DA_HEALTH_PORT;
  if (port === undefined || port === "") return undefined;
  if (!/^\d+$/u.test(port) || Number(port) > 65_535) {
    throw new Error(
      "DA_PUBLIC_RETAINED_DA_HEALTH_PORT must be a TCP port number",
    );
  }
  const host = process.env.DA_PUBLIC_RETAINED_DA_HEALTH_HOST ?? "127.0.0.1";
  const health = await listenPublicRetainedDaHealth({
    port: Number(port),
    host,
    listener,
    probeStore: () => probePublicRetainedDaStore(store),
  });
  process.stdout.write(
    `midgard-public-retained-da health on http://${host}:${port}\n`,
  );
  return health;
};

const waitForShutdown = async (
  listener: PublicRetainedDaListener,
  store: PostgresPublicRetainedDaStore,
): Promise<void> =>
  new Promise((resolve, reject) => {
    let stopping = false;
    const shutdown = async (): Promise<void> => {
      if (stopping) return;
      stopping = true;
      try {
        await stopPublicRetainedDaRuntime({ listener, store });
        resolve();
      } catch (error) {
        reject(
          error instanceof Error
            ? error
            : new Error("Failed to stop retained DA runtime", { cause: error }),
        );
      } finally {
        stopping = true;
      }
    };
    process.once("SIGINT", () => void shutdown());
    process.once("SIGTERM", () => void shutdown());
  });

const printHelp = (): void => {
  process.stdout.write(`midgard-public-retained-da

Dedicated public retained-DA TCP/Noise/Yamux reader. It requires:
  DA_PUBLIC_RETAINED_DA_ENABLED=true
  MIDGARD_DEPLOYMENT_MANIFEST_PATH
  MIDGARD_CONTRACT_DEPLOYMENT_INFO_PATH
  DA_PUBLIC_RETAINED_DA_PRIVATE_KEY_SOURCE
  DA_PUBLIC_RETAINED_DA_DATABASE_URL
  DA_PUBLIC_RETAINED_DA_DATABASE_ROLE
  DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH

Optional: DA_PUBLIC_RETAINED_DA_HEALTH_PORT (and _HOST, default 127.0.0.1)
serves /healthz and /readyz for a supervisor.

The database role must have SELECT and no DML privileges on committee_blocks and
committee_block_blobs,
and no other table. The committee's DA_COMMITTEE_DATABASE_URL credentials are
refused.

DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH is the committee member's blob
directory. The reader only reads it, and refuses to start on one the member
has not opened yet (no pending/ directory).
`);
};

main().catch((error) => {
  process.stderr.write(
    `${error instanceof Error ? (error.stack ?? error.message) : String(error)}\n`,
  );
  process.exit(1);
});
