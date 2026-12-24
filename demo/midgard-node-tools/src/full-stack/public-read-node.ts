import { join } from "node:path";

import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";

import { SIGNED_RELEASE_FILES } from "../sign-deployment-release.js";
import { celestiaContainerOverlay, isCelestiaStack } from "./celestia.js";
import { mountedFilesLabels } from "./compose-yaml.js";
import { nativeLedgerPaths } from "./native-ledger.js";
import type { StackProcesses } from "./process.js";
import {
  CONTAINER,
  HARDENED,
  privateDirectory,
  socketHealthcheck,
} from "./public-containers.js";
import { l2PeerRoute, l2Peers } from "./public-l2-peers.js";
import {
  monitoringPorts,
  READ_NODE_METRICS_PORT,
} from "./public-monitoring.js";

/** The read node's Compose service. Not `mg-node`, which the base file defines for hosts that run one alone. */
export const READ_NODE = "public-mg-node";

/**
 * The read node (`mg-node`) behind the ingress: it holds no key, follows L1
 * through the stack's Cardano node, reads blocks from the public DA and hears
 * the soft feed of every operator's node, since only the one on shift signs it.
 * It serves its API only on its own socket, and its metrics on a port published
 * to the host's loopback for Prometheus.
 */
export async function publicReadNode(
  processes: StackProcesses,
  input: { socketMount: string; producer?: string },
) {
  const { config, env } = processes;
  const release = config.public!.releaseDirectory;
  const ledger = nativeLedgerPaths(processes);
  const celestia = isCelestiaStack(config)
    ? celestiaContainerOverlay(env, "read", true)
    : undefined;
  const data = await privateDirectory(
    join(config.runDirectory, "mg-node-data"),
  );
  // The libp2p identity of the stack's own node.
  const identity = isCelestiaStack(config)
    ? env.P2P_PRIVATE_KEY_SOURCE?.trim()
    : env[config.da.producerTransportEnv];
  const { peerId } = identity
    ? await loadDaLibp2pIdentity(identity)
    : { peerId: undefined };
  return {
    image: env.MIDGARD_PUBLIC_READ_IMAGE!,
    ...HARDENED,
    command: [
      ...[
        "--manifest",
        `${CONTAINER.release}/${SIGNED_RELEASE_FILES.manifest}`,
      ],
      ...(input.producer === undefined
        ? []
        : ["--da-manifest", "/app/stack/producer.json"]),
      ...["--node-socket", "/ipc/node.socket"],
      ...["--node-config", "/cardano-config/config.json"],
      ...["--transport-binary", CONTAINER.transport],
      ...["--l1-origin", env.L1_ORIGIN!],
      // The sequencer's fee and size limit, which the read node reports to wallets.
      ...["--min-fee-a", env.MIN_FEE_A!, "--min-fee-b", env.MIN_FEE_B!],
      ...(env.MAX_SUBMIT_TX_CBOR_BYTES === undefined
        ? []
        : ["--max-submit-tx-cbor-bytes", env.MAX_SUBMIT_TX_CBOR_BYTES]),
      ...["--data-dir", CONTAINER.readData],
      // The explorer lists every transaction and move, final ones included.
      "--archive",
      ...["--http-socket", CONTAINER.readSocket],
      ...["--metrics-listen", `0.0.0.0:${READ_NODE_METRICS_PORT}`],
      ...(peerId === undefined
        ? ["--no-soft-feed"]
        : [
            `/dns4/midgard-node/tcp/39002/p2p/${peerId}`,
            ...(await l2Peers(config, env.L2_TX_PEERS)),
          ].flatMap((peer) => [
            ...["--soft-feed-peer", peer],
            // Each also serves the ledger to a read node starting on an empty data directory.
            ...["--snapshot-peer", peer],
          ])),
    ],
    ...(celestia === undefined
      ? {}
      : {
          environment: celestia.env,
          extra_hosts: ["host.docker.internal:host-gateway"],
        }),
    labels: await mountedFilesLabels([
      ...(input.producer === undefined ? [] : [input.producer]),
      ...(celestia?.labelFiles ?? []),
    ]),
    volumes: [
      ...(input.producer === undefined
        ? []
        : [`${input.producer}:/app/stack/producer.json:ro`]),
      `${release}:${CONTAINER.release}:ro`,
      `${ledger.socketDirectory}:/ipc:ro`,
      `${ledger.directory}:/cardano-config:ro`,
      ...(celestia?.volumes.map((v) => `${v.source}:${v.target}:ro`) ?? []),
      `${data}:${CONTAINER.readData}`,
      input.socketMount,
    ],
    tmpfs: ["/tmp:rw,noexec,nosuid,size=64m"],
    healthcheck: socketHealthcheck(CONTAINER.readSocket),
    ports: [
      `127.0.0.1:${monitoringPorts(env).readNode}:${READ_NODE_METRICS_PORT}`,
    ],
    networks: {
      midgard_net: {},
      ...(l2PeerRoute(config) === undefined ? {} : { l2_peers: {} }),
    },
  };
}
