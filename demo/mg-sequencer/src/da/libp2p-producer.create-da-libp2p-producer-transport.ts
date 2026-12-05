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

import { DaPayloadsDB } from "../database/index.js";
import {
  DEFAULT_NODE_P2P_LISTEN_MULTIADDR,
  P2P_ANNOUNCE_MULTIADDRS_ENV,
  P2P_BOOTSTRAP_MULTIADDRS_ENV,
  P2P_LISTEN_MULTIADDRS_ENV,
  parseP2pMultiaddrList,
} from "../services/config.p2p.js";
import {
  assertAnnouncePeerIdsMatch,
  createNodeLibp2pTransport,
  type NodeLibp2pTransport,
  type NodeLibp2pTransportConfig,
  resolveNodeP2pIdentityFromEnv,
  resolveNodeP2pKeySourceFromEnv,
  writeSharedFrameChunks,
} from "./libp2p-node-transport.js";
import {
  createDaLibp2pRetainedPayloadRequestHandlers,
  createLedgerSnapshotRequestHandler,
  loadAndValidateProducerIdentity,
} from "./libp2p-producer.create-da-libp2p-retained-payload-request-handlers.js";
import {
  type DaProducerAnnouncementResult,
  type DaProducerPublicationManifest,
  type DaProducerStreamHandler,
  type DaProducerTransport,
  type DaProducerTransportOptions,
  type DaRetainedPayloadServer,
  type DaRetainedPayloadServerLookups,
  MANIFEST_PATH_ENV,
} from "./libp2p-producer.parse-committee-peers.js";
import {
  loadDaProducerPublicationManifestFromEnv,
  rootSummaryHash,
} from "./libp2p-producer.parse-da-producer-publication-manifest.js";

export {
  createNodeLibp2pTransport,
  type NodeLibp2pTransport,
  type NodeLibp2pTransportConfig,
  resolveNodeP2pIdentityFromEnv,
  resolveNodeP2pKeySourceFromEnv,
  writeSharedFrameChunks,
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

  const requestHandlers = new Map<string, DaProducerStreamHandler>();
  if (lookups.ledgerEntries !== undefined) {
    const [protocolId, handler] = createLedgerSnapshotRequestHandler({
      manifest: {
        deploymentFingerprint,
        maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
        maxInlineResponseBytes: DA_TRANSPORT_LIMITS.maxInlineResponseBytes,
        requestTimeoutMs: DA_TRANSPORT_LIMITS.requestTimeoutMs,
      },
      ledgerEntries: lookups.ledgerEntries,
    });
    requestHandlers.set(protocolId, handler);
  }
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
