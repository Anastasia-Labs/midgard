import { createHash } from "node:crypto";

import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";

import {
  createNodeLibp2pTransport,
  resolveNodeP2pIdentityFromEnv,
  resolveNodeP2pKeySourceFromEnv,
} from "./libp2p-node-transport.js";
import type { DaProducerTransport } from "./libp2p-producer.parse-committee-peers.js";

let cachedNodeDialTransport:
  | Promise<{
      readonly key: string;
      readonly transport: DaProducerTransport;
    }>
  | undefined;

/**
 * Dial-only libp2p transport for DA-agnostic node requests (such as
 * `ledger-snapshot` bootstrap on `celestia-v1` deployments without a
 * `committee-v1` DA manifest).
 */
export const getNodeDialTransport = async (
  env: NodeJS.ProcessEnv = process.env,
): Promise<DaProducerTransport> => {
  const source = resolveNodeP2pKeySourceFromEnv(env);
  const key =
    source === undefined
      ? "ephemeral"
      : createHash("sha256").update(source).digest("hex");
  const existing = cachedNodeDialTransport;
  if (existing !== undefined) {
    const resolved = await existing;
    if (resolved.key === key) {
      return resolved.transport;
    }
    await resolved.transport.close?.();
  }
  const created = resolveNodeP2pIdentityFromEnv(env, source)
    .then(({ identity }) =>
      createNodeLibp2pTransport({
        privateKey: identity.privateKey,
        localPeerId: identity.peerId,
        listenMultiaddrs: [],
        announceMultiaddrs: [],
        bootstrapMultiaddrs: [],
        maxStreamsPerPeer: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
        maxChunkBytes: DA_TRANSPORT_LIMITS.maxChunkBytes,
        maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
        maxGossipMessageBytes: DA_TRANSPORT_LIMITS.maxGossipMessageBytes,
        allowedTopics: new Set(),
      }),
    )
    .then((transport) => ({ key, transport }));
  cachedNodeDialTransport = created;
  try {
    return (await created).transport;
  } catch (error) {
    if (cachedNodeDialTransport === created) {
      cachedNodeDialTransport = undefined;
    }
    throw error;
  }
};

export const closeDaLibp2pPublicationTransport = async (): Promise<void> => {
  const cached = cachedNodeDialTransport;
  cachedNodeDialTransport = undefined;
  const transport = await cached?.catch(() => undefined);
  await transport?.transport.close?.();
};
