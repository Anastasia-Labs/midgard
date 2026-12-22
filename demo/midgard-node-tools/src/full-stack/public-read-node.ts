import { join } from "node:path";

import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";

import { SIGNED_RELEASE_FILES } from "../sign-deployment-release.js";
import { celestiaContainerOverlay, isCelestiaStack } from "./celestia.js";
import { mountedFilesLabels } from "./compose-yaml.js";
import { nativeLedgerPaths } from "./native-ledger.js";
import type { StackProcesses } from "./process.js";
import { CONTAINER, hostUser, privateDirectory } from "./public-containers.js";
import {
  monitoringPorts,
  READ_NODE_METRICS_PORT,
} from "./public-monitoring.js";

/** The read node's Compose service. Not `mg-node`, which the base file defines for hosts that run one alone. */
export const READ_NODE = "public-mg-node";

/**
 * The read node (`mg-node`) behind the ingress: it holds no key, follows L1
 * through the stack's Cardano node, reads blocks from the public DA and hears
 * the node's soft feed. It serves its API only on its own socket, and its
 * metrics on a port published to the host's loopback for Prometheus.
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
  // The node's libp2p identity: the peer that signs the soft feed.
  const identity = isCelestiaStack(config)
    ? env.P2P_PRIVATE_KEY_SOURCE?.trim()
    : env[config.da.producerTransportEnv];
  const { peerId } = identity
    ? await loadDaLibp2pIdentity(identity)
    : { peerId: undefined };
  return {
    image: env.MIDGARD_PUBLIC_READ_IMAGE!,
    pull_policy: "missing",
    user: hostUser(),
    read_only: true,
    cap_drop: ["ALL"],
    security_opt: ["no-new-privileges:true"],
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
      // The fee the sequencer charges, which the read node evaluates and reports.
      ...["--min-fee-a", env.MIN_FEE_A!, "--min-fee-b", env.MIN_FEE_B!],
      ...["--data-dir", CONTAINER.readData],
      // The explorer lists every transaction and move, final ones included.
      "--archive",
      ...["--http-socket", CONTAINER.readSocket],
      ...["--metrics-listen", `0.0.0.0:${READ_NODE_METRICS_PORT}`],
      ...(peerId === undefined
        ? ["--no-soft-feed"]
        : ["--soft-feed-peer", `/dns4/midgard-node/tcp/39002/p2p/${peerId}`]),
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
    healthcheck: {
      test: [
        "CMD",
        "node",
        "-e",
        `require('node:http').get({socketPath:'${CONTAINER.readSocket}',path:'/healthz'},(r)=>process.exit(r.statusCode===200?0:1)).on('error',()=>process.exit(1))`,
      ],
      interval: "10s",
      timeout: "3s",
      retries: 12,
      start_period: "30s",
    },
    ports: [
      `127.0.0.1:${monitoringPorts(env).readNode}:${READ_NODE_METRICS_PORT}`,
    ],
    networks: { midgard_net: {} },
    restart: "unless-stopped",
  };
}
