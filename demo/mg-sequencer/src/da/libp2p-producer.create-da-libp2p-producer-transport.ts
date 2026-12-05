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
import {
  computeDaSha256Hash,
  DA_TRANSPORT_LIMITS,
  DA_TRANSPORT_PROTOCOL_VERSION,
  daDeploymentFingerprintFromHex,
  DaGossipTopic,
  daGossipTopic,
  DaTransportSigningDomain,
  encodeDaPayloadAnnouncementCbor,
  normalizeDaDeploymentFingerprintHex,
} from "@al-ft/midgard-core/da-transport";
import { SOFT_FEED_MAX_MESSAGE_BYTES } from "@al-ft/midgard-core/soft-feed";
import type { PrivateKey } from "@libp2p/interface";
import { multiaddr as parseMultiaddr } from "@multiformats/multiaddr";

import { DaPayloadsDB } from "../database/index.js";
import {
  DEFAULT_NODE_P2P_LISTEN_MULTIADDR,
  P2P_ANNOUNCE_MULTIADDRS_ENV,
  P2P_BOOTSTRAP_MULTIADDRS_ENV,
  P2P_LISTEN_MULTIADDRS_ENV,
  P2P_PRIVATE_KEY_SOURCE_ENV,
  parseOptionalP2pPrivateKeySource,
  parseP2pMultiaddrList,
} from "../services/config.p2p.js";
import {
  createDaLibp2pRetainedPayloadRequestHandlers,
  loadAndValidateProducerIdentity,
} from "./libp2p-producer.create-da-libp2p-retained-payload-request-handlers.js";
import {
  type DaProducerAnnouncementResult,
  type DaProducerPublicationManifest,
  type DaProducerStream,
  type DaProducerStreamHandler,
  type DaProducerTransport,
  type DaProducerTransportOptions,
  type DaRetainedPayloadServer,
  type DaRetainedPayloadServerLookups,
  LIBP2P_PRIVATE_KEY_SOURCE_ENV,
  MANIFEST_PATH_ENV,
} from "./libp2p-producer.parse-committee-peers.js";
import {
  loadDaProducerPublicationManifestFromEnv,
  rootSummaryHash,
} from "./libp2p-producer.parse-da-producer-publication-manifest.js";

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

export const resolveNodeP2pIdentityFromEnv = async (
  env: NodeJS.ProcessEnv = process.env,
): Promise<{
  readonly identity: DaLibp2pIdentity;
  readonly ephemeral: boolean;
}> => {
  const source =
    parseOptionalP2pPrivateKeySource(
      env[P2P_PRIVATE_KEY_SOURCE_ENV],
      P2P_PRIVATE_KEY_SOURCE_ENV,
    ) ??
    parseOptionalP2pPrivateKeySource(
      env[LIBP2P_PRIVATE_KEY_SOURCE_ENV],
      LIBP2P_PRIVATE_KEY_SOURCE_ENV,
    );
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

const assertAnnouncePeerIdsMatch = (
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

export const startDaLibp2pRetainedPayloadServerFromEnv = async ({
  env = process.env,
  ...lookups
}: DaRetainedPayloadServerLookups & {
  readonly env?: NodeJS.ProcessEnv;
}): Promise<DaRetainedPayloadServer> => {
  if (env[MANIFEST_PATH_ENV]?.trim()) {
    const manifest = await loadDaProducerPublicationManifestFromEnv(env);
    const requestHandlers = new Map(
      createDaLibp2pRetainedPayloadRequestHandlers({
        manifest,
        ...lookups,
      }),
    );
    for (const [protocolId, handler] of lookups.extraRequestHandlers ?? []) {
      requestHandlers.set(protocolId, handler);
    }
    const transport = await createDaLibp2pProducerTransport(manifest, {
      mode: "bind-listen",
      requestHandlers,
      extraAllowedTopics: lookups.extraAllowedTopics,
    });
    let localPeerId: string;
    try {
      localPeerId = await transport.localPeerId();
    } catch (error) {
      await transport.close?.().catch(() => undefined);
      throw error;
    }
    return {
      configured: true,
      deploymentFingerprint: manifest.deploymentFingerprint,
      localPeerId,
      ephemeralIdentity: false,
      listenMultiaddrs: manifest.listenMultiaddrs,
      announceMultiaddrs: manifest.announceMultiaddrs,
      transport,
      close: async () => {
        await transport.close?.();
      },
    };
  }

  if (lookups.deploymentFingerprint === undefined) {
    return {
      configured: false,
      reason: "no libp2p DA manifest configured",
    };
  }

  const deploymentFingerprint = normalizeDaDeploymentFingerprintHex(
    lookups.deploymentFingerprint,
  );
  const { identity, ephemeral } = await resolveNodeP2pIdentityFromEnv(env);
  const configuredListen = parseP2pMultiaddrList(
    P2P_LISTEN_MULTIADDRS_ENV,
    env[P2P_LISTEN_MULTIADDRS_ENV],
  );
  const listenMultiaddrs =
    configuredListen.length > 0
      ? configuredListen
      : [DEFAULT_NODE_P2P_LISTEN_MULTIADDR];
  const announceMultiaddrs = parseP2pMultiaddrList(
    P2P_ANNOUNCE_MULTIADDRS_ENV,
    env[P2P_ANNOUNCE_MULTIADDRS_ENV],
  );
  const bootstrapMultiaddrs = parseP2pMultiaddrList(
    P2P_BOOTSTRAP_MULTIADDRS_ENV,
    env[P2P_BOOTSTRAP_MULTIADDRS_ENV],
  );
  assertAnnouncePeerIdsMatch(announceMultiaddrs, identity.peerId);

  const requestHandlers = new Map(
    createDaLibp2pRetainedPayloadRequestHandlers({
      manifest: {
        deploymentFingerprint,
        maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
        maxInlineResponseBytes: DA_TRANSPORT_LIMITS.maxInlineResponseBytes,
        maxChunkBytes: DA_TRANSPORT_LIMITS.maxChunkBytes,
        requestTimeoutMs: DA_TRANSPORT_LIMITS.requestTimeoutMs,
      },
      ...lookups,
    }),
  );
  for (const [protocolId, handler] of lookups.extraRequestHandlers ?? []) {
    requestHandlers.set(protocolId, handler);
  }
  const extraAllowedTopics = lookups.extraAllowedTopics ?? [];
  const transport = await createNodeLibp2pTransport({
    privateKey: identity.privateKey,
    localPeerId: identity.peerId,
    listenMultiaddrs,
    announceMultiaddrs,
    bootstrapMultiaddrs,
    maxStreamsPerPeer: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
    maxChunkBytes: DA_TRANSPORT_LIMITS.maxChunkBytes,
    maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
    maxGossipMessageBytes:
      extraAllowedTopics.length > 0
        ? Math.max(
            DA_TRANSPORT_LIMITS.maxGossipMessageBytes,
            SOFT_FEED_MAX_MESSAGE_BYTES,
          )
        : DA_TRANSPORT_LIMITS.maxGossipMessageBytes,
    allowedTopics: new Set(extraAllowedTopics),
    requestHandlers,
  });
  const bound = transport.boundMultiaddrs();
  return {
    configured: true,
    deploymentFingerprint,
    localPeerId: identity.peerId,
    ephemeralIdentity: ephemeral,
    listenMultiaddrs: bound.length > 0 ? bound : listenMultiaddrs,
    announceMultiaddrs,
    transport,
    close: async () => {
      await transport.close?.();
    },
  };
};

export const publishDaPayloadAnnouncement = async ({
  insert,
  manifest,
  transport,
  announcedAtSlot = 0,
}: {
  readonly insert: DaPayloadsDB.InsertInput;
  readonly manifest: DaProducerPublicationManifest;
  readonly transport: DaProducerTransport;
  readonly announcedAtSlot?: number;
}): Promise<DaProducerAnnouncementResult> => {
  const headerHash = insert[DaPayloadsDB.Columns.HEADER_HASH];
  const payloadBytes = insert[DaPayloadsDB.Columns.PAYLOAD_CBOR];
  const payloadHash = verifyPayloadHash(insert);
  const deploymentFingerprint = daDeploymentFingerprintFromHex(
    manifest.deploymentFingerprint,
  );
  const topic = daGossipTopic(
    manifest.deploymentFingerprint,
    DaGossipTopic.payloadAnnouncements,
  );
  const localPeerId = await transport.localPeerId();
  const announcementWithoutSignature = {
    deploymentFingerprint,
    headerHash,
    payloadHash,
    payloadSchemaVersion: insert[DaPayloadsDB.Columns.VERSION],
    payloadBytes: payloadBytes.length,
    chunkSize: payloadBytes.length,
    chunkCount: 1,
    rootSummaryHash: rootSummaryHash(insert),
    announcedByPeerId: localPeerId,
    announcedAtSlot,
  };
  const signature = Buffer.from(
    await transport.sign(
      payloadAnnouncementSigningPreimage(announcementWithoutSignature),
    ),
  );
  const announcementBytes = encodeDaPayloadAnnouncementCbor({
    ...announcementWithoutSignature,
    signature,
  });
  if (announcementBytes.length > manifest.maxGossipMessageBytes) {
    throw new Error(
      `DA payload announcement is ${announcementBytes.length.toString()} bytes, exceeding max_gossip_message_bytes=${manifest.maxGossipMessageBytes.toString()}`,
    );
  }
  const published = await transport.publish(topic, announcementBytes);
  return {
    topic,
    payloadHash: payloadHash.toString("hex"),
    recipients: published.recipients,
  };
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
    { multiaddr },
  ] = await Promise.all([
    import("libp2p"),
    import("@libp2p/tcp"),
    import("@chainsafe/libp2p-noise"),
    import("@chainsafe/libp2p-yamux"),
    import("@libp2p/bootstrap"),
    import("@libp2p/identify"),
    import("@libp2p/gossipsub"),
    import("@multiformats/multiaddr"),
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
            peer.multiaddrs.map((address) => multiaddr(address)),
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
            peer.multiaddrs.map((address) => multiaddr(address)),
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

export const createDaLibp2pProducerTransport = async (
  manifest: DaProducerPublicationManifest,
  {
    mode = "bind-listen",
    requestHandlers,
    extraAllowedTopics,
  }: DaProducerTransportOptions = {},
): Promise<DaProducerTransport> => {
  const allowedTopics = new Set<string>([
    daGossipTopic(
      manifest.deploymentFingerprint,
      DaGossipTopic.payloadAnnouncements,
    ),
    ...(extraAllowedTopics ?? []),
  ]);
  const maxGossipBytes =
    extraAllowedTopics !== undefined && extraAllowedTopics.length > 0
      ? Math.max(manifest.maxGossipMessageBytes, SOFT_FEED_MAX_MESSAGE_BYTES)
      : manifest.maxGossipMessageBytes;
  const identity = await loadAndValidateProducerIdentity(manifest);
  return createNodeLibp2pTransport({
    privateKey: identity.privateKey,
    localPeerId: identity.peerId,
    listenMultiaddrs: mode === "bind-listen" ? manifest.listenMultiaddrs : [],
    announceMultiaddrs:
      mode === "bind-listen" ? manifest.announceMultiaddrs : [],
    bootstrapMultiaddrs: manifest.bootstrapMultiaddrs,
    maxStreamsPerPeer: manifest.maxStreamsPerPeer,
    maxChunkBytes: manifest.maxChunkBytes,
    maxPayloadBytes: manifest.maxPayloadBytes,
    maxGossipMessageBytes: maxGossipBytes,
    allowedTopics,
    requestHandlers,
  });
};

const payloadAnnouncementSigningPreimage = (message: {
  readonly deploymentFingerprint: Buffer;
  readonly headerHash: Buffer;
  readonly payloadHash: Buffer;
  readonly payloadSchemaVersion: 1;
  readonly payloadBytes: number;
  readonly chunkSize: number;
  readonly chunkCount: number;
  readonly rootSummaryHash: Buffer;
  readonly announcedByPeerId: string;
  readonly announcedAtSlot: number;
}): Buffer =>
  Buffer.concat([
    Buffer.from(DaTransportSigningDomain.payloadAnnouncement, "utf8"),
    Buffer.from([0]),
    Buffer.from([DA_TRANSPORT_PROTOCOL_VERSION]),
    encodeDaPayloadAnnouncementCbor({
      ...message,
      signature: Buffer.alloc(0),
    }),
  ]);

export const verifyPayloadHash = (insert: DaPayloadsDB.InsertInput): Buffer => {
  const expected = insert[DaPayloadsDB.Columns.PAYLOAD_SHA256];
  const actual = computeDaSha256Hash(insert[DaPayloadsDB.Columns.PAYLOAD_CBOR]);
  if (!expected.equals(actual)) {
    throw new Error(
      `DA payload hash mismatch for ${insert[
        DaPayloadsDB.Columns.HEADER_HASH
      ].toString("hex")}`,
    );
  }
  return expected;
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
