import { randomBytes } from "node:crypto";

import {
  type DaLibp2pIdentity,
  loadDaLibp2pIdentity,
} from "@al-ft/midgard-core/da-libp2p-identity";
import { withDaRequestDeadline } from "@al-ft/midgard-core/da-request-deadline";
import {
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import type { PrivateKey } from "@libp2p/interface";
import { multiaddr as parseMultiaddr } from "@multiformats/multiaddr";

import {
  P2P_PRIVATE_KEY_SOURCE_ENV,
  parseOptionalP2pPrivateKeySource,
} from "../services/config.p2p.js";
import {
  type DaProducerStream,
  type DaProducerStreamHandler,
  type DaProducerTransport,
  LIBP2P_PRIVATE_KEY_SOURCE_ENV,
} from "./libp2p-producer.parse-committee-peers.js";

export type NodeLibp2pTransport = DaProducerTransport & {
  readonly boundMultiaddrs: () => readonly string[];
};

export type NodeLibp2pTransportConfig = {
  readonly privateKey: PrivateKey;
  readonly localPeerId: string;
  readonly listenMultiaddrs: readonly string[];
  readonly announceMultiaddrs: readonly string[];
  readonly bootstrapMultiaddrs: readonly string[];
  readonly maxStreamsPerPeer: number;
  readonly maxChunkBytes: number;
  readonly maxPayloadBytes: number;
  readonly maxGossipMessageBytes: number;
  readonly allowedTopics: ReadonlySet<string>;
  readonly requestHandlers?: ReadonlyMap<string, DaProducerStreamHandler>;
};

export const resolveNodeP2pKeySourceFromEnv = (
  env: NodeJS.ProcessEnv = process.env,
): string | undefined =>
  parseOptionalP2pPrivateKeySource(
    env[P2P_PRIVATE_KEY_SOURCE_ENV],
    P2P_PRIVATE_KEY_SOURCE_ENV,
  ) ??
  parseOptionalP2pPrivateKeySource(
    env[LIBP2P_PRIVATE_KEY_SOURCE_ENV],
    LIBP2P_PRIVATE_KEY_SOURCE_ENV,
  );

export const resolveNodeP2pIdentityFromEnv = async (
  env: NodeJS.ProcessEnv = process.env,
  preResolvedSource?: string,
): Promise<{
  readonly identity: DaLibp2pIdentity;
  readonly ephemeral: boolean;
}> => {
  const source = preResolvedSource ?? resolveNodeP2pKeySourceFromEnv(env);
  if (source !== undefined) {
    return { identity: await loadDaLibp2pIdentity(source), ephemeral: false };
  }
  return {
    identity: await loadDaLibp2pIdentity(
      `seed:${randomBytes(32).toString("hex")}`,
    ),
    ephemeral: true,
  };
};

export const assertAnnouncePeerIdsMatch = (
  announceMultiaddrs: readonly string[],
  localPeerId: string,
): void => {
  for (const addr of announceMultiaddrs) {
    const p2pComponent = parseMultiaddr(addr)
      .getComponents()
      .find((component) => component.name === "p2p");
    if (
      p2pComponent?.value !== undefined &&
      p2pComponent.value !== localPeerId
    ) {
      throw new Error(
        `P2P announce multiaddr ${addr} peer id does not match local peer id ${localPeerId}`,
      );
    }
  }
};

export const writeSharedFrameChunks = async (
  stream: DaProducerStream,
  frame: Uint8Array,
  maxChunkBytes: number,
): Promise<void> => {
  if (!Number.isSafeInteger(maxChunkBytes) || maxChunkBytes <= 0) {
    throw new Error("maxChunkBytes must be a positive safe integer");
  }
  for (let offset = 0; offset < frame.length; offset += maxChunkBytes) {
    const accepted = stream.send(
      frame.subarray(offset, Math.min(offset + maxChunkBytes, frame.length)),
    );
    if (!accepted) {
      if (stream.onDrain === undefined) {
        throw new Error("DA stream backpressure requires onDrain support");
      }
      await stream.onDrain();
    }
  }
};

export const createNodeLibp2pTransport = async (
  config: NodeLibp2pTransportConfig,
): Promise<NodeLibp2pTransport> => {
  const [
    { createLibp2p },
    { tcp },
    { noise },
    { yamux },
    { bootstrap },
    { identify },
    { gossipsub, StrictSign },
  ] = await Promise.all([
    import("libp2p"),
    import("@libp2p/tcp"),
    import("@chainsafe/libp2p-noise"),
    import("@chainsafe/libp2p-yamux"),
    import("@libp2p/bootstrap"),
    import("@libp2p/identify"),
    import("@libp2p/gossipsub"),
  ]);
  const node = await createLibp2p({
    privateKey: config.privateKey,
    addresses: {
      listen: [...config.listenMultiaddrs],
      announce: [...config.announceMultiaddrs],
    },
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [
      yamux({
        maxInboundStreams: config.maxStreamsPerPeer,
        maxOutboundStreams: config.maxStreamsPerPeer,
        maxMessageSize: config.maxChunkBytes,
      }),
    ],
    peerDiscovery:
      config.bootstrapMultiaddrs.length === 0
        ? []
        : [bootstrap({ list: [...config.bootstrapMultiaddrs] })],
    services: {
      identify: identify(),
      pubsub: gossipsub({
        globalSignaturePolicy: StrictSign,
        allowPublishToZeroTopicPeers: true,
        allowedTopics: new Set(config.allowedTopics),
        maxInboundDataLength: config.maxGossipMessageBytes,
      }),
    },
  });
  // createLibp2p has already bound the listen address. Any failure from here
  // on must release it, or every start retry hits EADDRINUSE on our own socket.
  try {
    for (const [protocolId, handler] of config.requestHandlers ?? []) {
      await node.handle(
        protocolId,
        async (stream) => {
          await handler(stream as DaProducerStream);
        },
        {
          maxInboundStreams: config.maxStreamsPerPeer,
          maxOutboundStreams: config.maxStreamsPerPeer,
          runOnLimitedConnection: false,
        },
      );
    }
  } catch (error) {
    await Promise.resolve()
      .then(() => node.stop())
      .catch(() => undefined);
    throw error;
  }
  return {
    localPeerId: () => config.localPeerId,
    boundMultiaddrs: () => node.getMultiaddrs().map((addr) => addr.toString()),
    sign: (message) => config.privateKey.sign(message),
    request: async (peer, protocolId, payload, timeoutMs) =>
      withDaRequestDeadline({
        timeoutMs,
        open: (signal) =>
          node.dialProtocol(
            peer.multiaddrs.map((address) => parseMultiaddr(address)),
            protocolId,
            { signal },
          ),
        run: async (stream) => {
          await writeDaStreamFrame(stream, payload, {
            maxFrameBytes: config.maxPayloadBytes,
            close: true,
          });
          return readSingleDaStreamFrame(stream, {
            maxFrameBytes: config.maxPayloadBytes,
          });
        },
        abort: (stream, error) => stream.abort?.(error),
      }),
    requestFramed: async (peer, protocolId, frame, timeoutMs, maxChunkBytes) =>
      withDaRequestDeadline({
        timeoutMs,
        open: (signal) =>
          node.dialProtocol(
            peer.multiaddrs.map((address) => parseMultiaddr(address)),
            protocolId,
            { signal },
          ),
        run: async (stream) => {
          await writeSharedFrameChunks(stream, frame, maxChunkBytes);
          await stream.close();
          return readSingleDaStreamFrame(stream, {
            maxFrameBytes: config.maxPayloadBytes,
          });
        },
        abort: (stream, error) => stream.abort?.(error),
      }),
    publish: async (topic, payload) => {
      const result = await node.services.pubsub.publish(topic, payload);
      return {
        recipients: result.recipients.map((peerId) => peerId.toString()),
      };
    },
    close: async () => {
      for (const protocolId of config.requestHandlers?.keys() ?? []) {
        await node.unhandle(protocolId);
      }
      await node.stop();
    },
  };
};
