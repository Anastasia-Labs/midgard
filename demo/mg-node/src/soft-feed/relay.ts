import {
  decodeSoftFeedEnvelope,
  SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
  softFeedGossipTopic,
  softFeedHeadState,
  softFeedOriginProtocol,
  SoftFeedReplay,
  softFeedReplayProtocol,
  verifySoftFeedEnvelope,
} from "@al-ft/midgard-core/soft-feed";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import {
  type GossipSub,
  gossipsub,
  StrictSign,
  TopicValidatorResult,
} from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p, type Libp2pOptions } from "libp2p";

import { readSoftFeedPage } from "./replay.js";

export const DEFAULT_RELAY_MESH_D = 16;
export const DEFAULT_RELAY_MESH_DLO = 8;
export const DEFAULT_RELAY_MESH_DHI = 64;
export const DEFAULT_RELAY_MESH_DOUT = 4;
export const DEFAULT_RELAY_HEARTBEAT_MS = 500;
export const DEFAULT_RELAY_MAX_CONNECTIONS = 512;
export const DEFAULT_RELAY_INBOUND_CONNECTION_THRESHOLD = 64;

export type SoftFeedRelayOptions = Readonly<{
  privateKey?: Libp2pOptions["privateKey"];
  /** 28-byte lowercase hex hub-oracle policy id binding this relay to one deployment. */
  hubOraclePolicyId: string;
  /** Libp2p listen multiaddrs for upstream sequencer and downstream `mg-node` peers. */
  listenMultiaddrs: readonly string[];
  /** Optional announced multiaddrs (for public/NAT deployments). */
  announceMultiaddrs?: readonly string[];
  /** Optional upstream sequencer or sibling relay multiaddrs to dial on startup. */
  upstreamPeers?: readonly string[];
  /** Optional static allowlist of 28-byte lowercase hex operator key hashes. */
  allowedOperatorKeys?: readonly string[];
  /** Optional reactive getter for the currently scheduled active operator key hash. */
  activeOperatorKey?: () => string | undefined;
  /** GossipSub mesh target degree for downstream fanout (default 16). */
  meshD?: number;
  meshDlo?: number;
  meshDhi?: number;
  meshDout?: number;
  heartbeatIntervalMs?: number;
  maxConnections?: number;
  /** Per-host inbound connections/sec ceiling for fleet reconnect bursts (default 64). */
  inboundConnectionThreshold?: number;
}>;

export type SoftFeedRelayStats = Readonly<{
  forwardedMessages: number;
  rejectedMessages: number;
  forwardedBytes: number;
  connectedPeers: number;
  topicSubscribers: number;
}>;

export type SoftFeedRelay = Readonly<{
  topic: string;
  peerId: string;
  multiaddrs: readonly string[];
  dial(peerMultiaddr: string): Promise<void>;
  stats(): SoftFeedRelayStats;
  close(): Promise<void>;
}>;

/**
 * Signature-verifying 2-tier GossipSub relay for the Midgard soft-confirmation
 * feed. Decouples active sequencer egress from public `mg-node` fleet size:
 * the sequencer publishes once to `D = 2..4` relays, and each relay validates
 * wire framing, deployment binding, and the Ed25519 signature BEFORE forwarding
 * (zero zstd decompression and zero full ledger/sequencer state required).
 */
export const startSoftFeedRelay = async (
  options: SoftFeedRelayOptions,
): Promise<SoftFeedRelay> => {
  const normalizedPolicyId = options.hubOraclePolicyId.trim().toLowerCase();
  const topic = softFeedGossipTopic(normalizedPolicyId);
  const allowedOperators =
    options.allowedOperatorKeys === undefined
      ? undefined
      : new Set(
          options.allowedOperatorKeys.map((k) => {
            const normalized = k.trim().toLowerCase();
            if (!/^[0-9a-f]{56}$/u.test(normalized)) {
              throw new Error(
                `Invalid soft-feed relay allowedOperatorKey (expected 56-hex vkh): ${k}`,
              );
            }
            return normalized;
          }),
        );

  const meshD = Math.max(2, options.meshD ?? DEFAULT_RELAY_MESH_D);
  const meshDlo = Math.max(
    1,
    Math.min(meshD, options.meshDlo ?? DEFAULT_RELAY_MESH_DLO),
  );
  const meshDhi = Math.max(meshD, options.meshDhi ?? DEFAULT_RELAY_MESH_DHI);
  const meshDout = Math.max(
    1,
    Math.min(meshDlo, options.meshDout ?? DEFAULT_RELAY_MESH_DOUT),
  );
  const heartbeatInterval = Math.max(
    50,
    options.heartbeatIntervalMs ?? DEFAULT_RELAY_HEARTBEAT_MS,
  );
  const maxConnections = Math.max(
    8,
    options.maxConnections ?? DEFAULT_RELAY_MAX_CONNECTIONS,
  );
  const inboundConnectionThreshold = Math.max(
    8,
    options.inboundConnectionThreshold ??
      DEFAULT_RELAY_INBOUND_CONNECTION_THRESHOLD,
  );

  const node = await createLibp2p({
    privateKey: options.privateKey,
    addresses: {
      listen: [...options.listenMultiaddrs],
      ...(options.announceMultiaddrs === undefined
        ? {}
        : { announce: [...options.announceMultiaddrs] }),
    },
    connectionManager: {
      maxConnections,
      inboundConnectionThreshold,
      maxIncomingPendingConnections: Math.max(32, inboundConnectionThreshold),
    },
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [
      yamux({ maxMessageSize: SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES }),
    ],
    services: {
      identify: identify(),
      pubsub: gossipsub({
        globalSignaturePolicy: StrictSign,
        allowPublishToZeroTopicPeers: true,
        allowedTopics: new Set([topic]),
        maxInboundDataLength: SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
        doPX: true,
        D: meshD,
        Dlo: meshDlo,
        Dhi: meshDhi,
        Dout: meshDout,
        heartbeatInterval,
      }),
    },
  });

  const origin = softFeedOriginProtocol(topic);
  const publishers = new Map<string, typeof node.peerId>();
  node.addEventListener("peer:identify", ({ detail }) => {
    if (detail.protocols.includes(origin))
      publishers.set(detail.peerId.toString(), detail.peerId);
  });
  node.addEventListener("peer:disconnect", ({ detail }) => {
    publishers.delete(detail.toString());
  });

  // Share a single repair across downstream subscribers. A restarted relay
  // can fill its cache over the existing outbound sequencer connection.
  let repair: Promise<void> | undefined;
  const replay: SoftFeedReplay = new SoftFeedReplay(
    async (signer, parent, after) => {
      if (allowedOperators && !allowedOperators.has(signer)) return;
      if (
        options.activeOperatorKey &&
        options.activeOperatorKey()?.trim().toLowerCase() !== signer
      )
        return;
      if (repair) return repair;
      repair = (async () => {
        for (const peer of publishers.values()) {
          let found = false;
          try {
            await readSoftFeedPage(
              node,
              peer,
              origin,
              signer,
              parent,
              after,
              async (wire) => {
                const envelope = decodeSoftFeedEnvelope(wire);
                if (
                  softFeedHeadState(envelope) !== undefined ||
                  envelope.parentHeaderHash.toString("hex") !== parent ||
                  verifySoftFeedEnvelope(envelope, normalizedPolicyId) !==
                    signer
                )
                  return false;
                replay.remember(signer, parent, envelope.seq, wire);
                found = true;
                return true;
              },
            );
            if (found) break;
          } catch {
            // A different connected sequencer may serve this parent.
          }
        }
      })().finally(() => {
        repair = undefined;
      });
      return repair;
    },
  );
  await node.handle(softFeedReplayProtocol(topic), replay.serve);
  const pubsub = node.services.pubsub as GossipSub;
  let forwardedMessages = 0;
  let rejectedMessages = 0;
  let forwardedBytes = 0;

  pubsub.topicValidators.set(topic, (_peer, message) => {
    try {
      const envelope = decodeSoftFeedEnvelope(message.data);
      const signerKeyHash = verifySoftFeedEnvelope(
        envelope,
        normalizedPolicyId,
      );
      if (signerKeyHash === null) {
        rejectedMessages += 1;
        return TopicValidatorResult.Reject;
      }
      if (
        allowedOperators !== undefined &&
        !allowedOperators.has(signerKeyHash)
      ) {
        rejectedMessages += 1;
        return TopicValidatorResult.Reject;
      }
      if (options.activeOperatorKey !== undefined) {
        const expected = options.activeOperatorKey()?.trim().toLowerCase();
        if (expected === undefined || signerKeyHash !== expected) {
          rejectedMessages += 1;
          return TopicValidatorResult.Ignore;
        }
      }
      // A head announces a batch cursor. It must never occupy that
      // batch's replay slot, even when the announcement arrives first.
      if (softFeedHeadState(envelope) === undefined)
        replay.remember(
          signerKeyHash,
          envelope.parentHeaderHash.toString("hex"),
          envelope.seq,
          message.data,
        );
      forwardedMessages += 1;
      forwardedBytes += message.data.byteLength;
      return TopicValidatorResult.Accept;
    } catch {
      rejectedMessages += 1;
      return TopicValidatorResult.Reject;
    }
  });

  pubsub.subscribe(topic);
  await node.start();

  for (const peer of options.upstreamPeers ?? []) {
    try {
      await node.dial(multiaddr(peer));
    } catch {
      // Upstream peer may come online later; GossipSub reconnects or caller redials.
    }
  }

  return Object.freeze({
    topic,
    peerId: node.peerId.toString(),
    multiaddrs: node.getMultiaddrs().map((ma) => ma.toString()),
    async dial(peerMultiaddr: string): Promise<void> {
      await node.dial(multiaddr(peerMultiaddr));
    },
    stats(): SoftFeedRelayStats {
      return {
        forwardedMessages,
        rejectedMessages,
        forwardedBytes,
        connectedPeers: node.getConnections().length,
        topicSubscribers: pubsub.getSubscribers(topic).length,
      };
    },
    async close(): Promise<void> {
      pubsub.topicValidators.delete(topic);
      pubsub.unsubscribe(topic);
      await node.stop();
      replay.close();
    },
  });
};
