/**
 * L2 transaction sharing between a public stack and the instance attached to
 * it on the same host (attached-config.ts), whose producer the stack's
 * committee admits on the loopback. Each node publishes its libp2p listener
 * on the host's loopback only, which the other's container cannot reach, so
 * one Docker network holds both nodes and each dials the other there by
 * name. The stack's Compose project creates the network, named for the
 * stack; the attached instance's project joins it.
 */
import { createHash } from "node:crypto";
import { readFile } from "node:fs/promises";
import { join } from "node:path";

import { attachedProducers } from "./attached-config.js";
import type { StackConfig } from "./config.js";

/** The port each node's libp2p listener serves on inside its container. */
const LIBP2P_PORT = 39002;

const STACK_NODE = "l2-peer-stack";
const ATTACHED_NODE = "l2-peer-attached";

export type L2PeerRoute = NonNullable<ReturnType<typeof l2PeerRoute>>;

/** The network and the node's name on it; undefined with no instance attached on the host. */
export function l2PeerRoute(config: StackConfig) {
  const isStack = config.attachedTo === undefined;
  const stack = config.attachedTo ?? config;
  const attached = attachedProducers(stack);
  if (attached.length === 0) return undefined;
  if (attached.length > 1)
    throw new Error(
      `A public stack shares L2 transactions with at most one instance attached on its host: the network names one attached node. da.admittedProducers names ${attached.length.toString()} on the loopback`,
    );
  return {
    networks: {
      l2_peers: {
        name: `midgard-l2-peers-${createHash("sha256").update(stack.runDirectory).digest("hex").slice(0, 12)}`,
        ...(isStack ? {} : { external: true }),
      },
    },
    alias: isStack ? STACK_NODE : ATTACHED_NODE,
  };
}

/**
 * The node's L2_TX_PEERS with the other instance's node added to
 * `configuredPeers`, the peers the operator set: the attached node by the
 * peer id the stack admits, the stack's by its producer manifest.
 */
export async function l2PeerEnvironment(
  config: StackConfig,
  configuredPeers: string | undefined,
): Promise<Record<string, string>> {
  const stack = config.attachedTo;
  const [attached] = attachedProducers(stack ?? config);
  if (attached === undefined) return {};
  const peerId =
    stack === undefined
      ? attached.split("/p2p/")[1]!
      : (
          JSON.parse(
            await readFile(
              join(stack.runDirectory, "services/producer.json"),
              "utf8",
            ),
          ) as { runtime_topology: { producer_peer_id: string } }
        ).runtime_topology.producer_peer_id;
  const peer = `/dns4/${stack === undefined ? ATTACHED_NODE : STACK_NODE}/tcp/${LIBP2P_PORT.toString()}/p2p/${peerId}`;
  return {
    L2_TX_PEERS: [configuredPeers, peer].filter(Boolean).join(","),
  };
}

/** The node's place on the peer network, under the name its peer dials. */
export const l2PeerNodeNetworks = (route: L2PeerRoute | undefined) =>
  route === undefined
    ? {}
    : { networks: { l2_peers: { aliases: [route.alias] } } };
