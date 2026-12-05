import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";

import {
  P2P_PRIVATE_KEY_SOURCE_ENV,
  parseOptionalP2pPrivateKeySource,
} from "../services/config.p2p.js";
import {
  createDaLibp2pProducerTransport,
  createNodeLibp2pTransport,
  resolveNodeP2pIdentityFromEnv,
} from "./libp2p-producer.create-da-libp2p-producer-transport.js";
import {
  type DaProducerPublicationManifest,
  type DaProducerTransport,
  LIBP2P_PRIVATE_KEY_SOURCE_ENV,
} from "./libp2p-producer.parse-committee-peers.js";
import { publicationTransportKey } from "./libp2p-producer.publish-da-payload-insert.js";

let cachedPublicationTransport:
  | Promise<{
      readonly key: string;
      readonly transport: DaProducerTransport;
    }>
  | undefined;

let cachedNodeDialTransport:
  | Promise<{
      readonly key: string;
      readonly transport: DaProducerTransport;
    }>
  | undefined;

export const getPublicationTransport = async (
  manifest: DaProducerPublicationManifest,
): Promise<DaProducerTransport> => {
  const key = publicationTransportKey(manifest);
  const existing = cachedPublicationTransport;
  if (existing !== undefined) {
    const resolved = await existing;
    if (resolved.key === key) {
      return resolved.transport;
    }
    await resolved.transport.close?.();
  }
  const created = createDaLibp2pProducerTransport(manifest, {
    mode: "dial-only",
  }).then((transport) => ({ key, transport }));
  cachedPublicationTransport = created;
  try {
    return (await created).transport;
  } catch (error) {
    if (cachedPublicationTransport === created) {
      cachedPublicationTransport = undefined;
    }
    throw error;
  }
};

/**
 * Dial-only libp2p transport for DA-agnostic node requests (such as
 * `ledger-snapshot` bootstrap on `celestia-v1` deployments without a
 * `committee-v1` DA manifest).
 */
export const getNodeDialTransport = async (
  env: NodeJS.ProcessEnv = process.env,
): Promise<DaProducerTransport> => {
  const key =
    parseOptionalP2pPrivateKeySource(
      env[P2P_PRIVATE_KEY_SOURCE_ENV],
      P2P_PRIVATE_KEY_SOURCE_ENV,
    ) ??
    parseOptionalP2pPrivateKeySource(
      env[LIBP2P_PRIVATE_KEY_SOURCE_ENV],
      LIBP2P_PRIVATE_KEY_SOURCE_ENV,
    ) ??
    "ephemeral";
  const existing = cachedNodeDialTransport;
  if (existing !== undefined) {
    const resolved = await existing;
    if (resolved.key === key) {
      return resolved.transport;
    }
    await resolved.transport.close?.();
  }
  const created = resolveNodeP2pIdentityFromEnv(env)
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
  const cached = cachedPublicationTransport;
  const cachedDial = cachedNodeDialTransport;
  cachedPublicationTransport = undefined;
  cachedNodeDialTransport = undefined;
  const [resolved, resolvedDial] = await Promise.all([
    cached?.catch(() => undefined),
    cachedDial?.catch(() => undefined),
  ]);
  await Promise.all([
    resolved?.transport.close?.(),
    resolvedDial?.transport.close?.(),
  ]);
};

export const getDaPublicationTransportForTest = getPublicationTransport;
