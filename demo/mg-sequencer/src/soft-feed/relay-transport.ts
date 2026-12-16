import {
  SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
  softFeedGossipTopic,
  softFeedOriginProtocol,
  type SoftFeedReplay,
} from "@al-ft/midgard-core/soft-feed";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { type GossipSub, gossipsub, StrictSign } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p } from "libp2p";

export const DEFAULT_SOFT_FEED_RELAY_RECONNECT_MS = 5_000;
export const DEFAULT_SOFT_FEED_RELAY_DIAL_TIMEOUT_MS = 4_000;

export type SoftFeedRelayPublisherTransportOptions = Readonly<{
  hubOraclePolicyId: string;
  replay?: SoftFeedReplay;
  /**
   * Dedicated relay libp2p multiaddrs (with `/p2p/<peerId>`). The sequencer
   * dials ONLY these `D = 2..4` relay peers (no inbound listeners) so outbound
   * soft-feed bandwidth remains constant regardless of public `mg-node` fleet size.
   */
  relayPeers: readonly string[];
  /** Periodic reconnect interval in ms for disconnected relays (default 5,000 ms; 0 disables). */
  reconnectIntervalMs?: number;
  /** Per-peer dial timeout in ms (default 4,000 ms). */
  dialTimeoutMs?: number;
  heartbeatIntervalMs?: number;
  onDialError?: (peerMultiaddr: string, error: unknown) => void;
}>;

export type SoftFeedRelayPublisherTransportStats = Readonly<{
  relayPeerCount: number;
  connectedRelayPeers: number;
  topicSubscribers: number;
  publishedMessages: number;
  totalWireBytes: number;
  totalRecipientSends: number;
  maxRecipientsPerPublish: number;
}>;

export type SoftFeedRelayPublisherTransport = Readonly<{
  topic: string;
  peerId: string;
  relayPeers: readonly string[];
  connectedRelayPeerIds(): readonly string[];
  topicSubscriberPeerIds(): readonly string[];
  publish(
    topic: string,
    payload: Uint8Array,
  ): Promise<Readonly<{ recipients: readonly string[] }>>;
  stats(): SoftFeedRelayPublisherTransportStats;
  close(): Promise<void>;
}>;

const extractPeerId = (addr: string): string => {
  const parsed = multiaddr(addr);
  const p2p = parsed
    .getComponents()
    .find((component) => component.name === "p2p");
  if (p2p?.value === undefined || p2p.value.length === 0) {
    throw new Error(
      `soft-feed relay peer multiaddr must include /p2p/<peerId>: ${addr}`,
    );
  }
  return p2p.value;
};

/**
 * Starts a dedicated outbound-only libp2p GossipSub transport for publishing
 * soft-feed batches exclusively to configured relay peers (`D = 2..4`).
 * Accepts zero inbound connections from public `mg-node` subscribers so
 * sequencer egress stays flat regardless of RPC fleet size.
 */
export const startSoftFeedRelayPublisherTransport = async (
  options: SoftFeedRelayPublisherTransportOptions,
): Promise<SoftFeedRelayPublisherTransport> => {
  if (options.relayPeers.length === 0) {
    throw new Error(
      "startSoftFeedRelayPublisherTransport requires at least one relayPeer",
    );
  }
  const topic = softFeedGossipTopic(options.hubOraclePolicyId);
  const relayTargets = options.relayPeers.map((addr) => ({
    raw: addr,
    parsed: multiaddr(addr),
    peerId: extractPeerId(addr),
  }));
  const allowedRelayPeerIds = new Set(relayTargets.map((t) => t.peerId));
  if (allowedRelayPeerIds.size !== relayTargets.length) {
    throw new Error("soft-feed relayPeers must have distinct peer IDs");
  }

  const node = await createLibp2p({
    addresses: { listen: [] },
    connectionManager: {
      maxConnections: Math.max(8, relayTargets.length * 2),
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
        floodPublish: true,
        emitSelf: false,
        ...(options.heartbeatIntervalMs === undefined
          ? {}
          : { heartbeatInterval: options.heartbeatIntervalMs }),
      }),
    },
  });

  const pubsub = node.services.pubsub as GossipSub;
  if (options.replay)
    await node.handle(softFeedOriginProtocol(topic), options.replay.serve);
  await node.start();

  const dialTimeoutMs = Math.max(
    100,
    options.dialTimeoutMs ?? DEFAULT_SOFT_FEED_RELAY_DIAL_TIMEOUT_MS,
  );
  const closeController = new AbortController();
  let closed = false;
  let dialInFlight: Promise<void> | undefined;

  const dialMissingRelays = (): Promise<void> => {
    if (closed) return Promise.resolve();
    if (dialInFlight !== undefined) return dialInFlight;
    const connected = new Set(
      node.getConnections().map((conn) => conn.remotePeer.toString()),
    );
    dialInFlight = Promise.all(
      relayTargets.map(async (target) => {
        if (closed || connected.has(target.peerId)) return;
        try {
          await node.dial(target.parsed, {
            signal: AbortSignal.any([
              closeController.signal,
              AbortSignal.timeout(dialTimeoutMs),
            ]),
          });
        } catch (error) {
          if (!closed) options.onDialError?.(target.raw, error);
        }
      }),
    )
      .then(() => undefined)
      .finally(() => {
        dialInFlight = undefined;
      });
    return dialInFlight;
  };

  await dialMissingRelays();

  const reconnectMs =
    options.reconnectIntervalMs ?? DEFAULT_SOFT_FEED_RELAY_RECONNECT_MS;
  let reconnectTimer: NodeJS.Timeout | undefined;
  if (reconnectMs > 0) {
    reconnectTimer = setInterval(() => {
      if (!closed) void dialMissingRelays();
    }, reconnectMs);
    reconnectTimer.unref?.();
  }

  let publishedMessages = 0;
  let totalWireBytes = 0;
  let totalRecipientSends = 0;
  let maxRecipientsPerPublish = 0;

  return Object.freeze({
    topic,
    peerId: node.peerId.toString(),
    relayPeers: relayTargets.map((t) => t.raw),
    connectedRelayPeerIds(): readonly string[] {
      const ids = new Set<string>();
      for (const conn of node.getConnections()) {
        const peerId = conn.remotePeer.toString();
        if (allowedRelayPeerIds.has(peerId)) ids.add(peerId);
      }
      return [...ids];
    },
    topicSubscriberPeerIds(): readonly string[] {
      return pubsub.getSubscribers(topic).map((peerId) => peerId.toString());
    },
    async publish(
      targetTopic: string,
      payload: Uint8Array,
    ): Promise<Readonly<{ recipients: readonly string[] }>> {
      const result = await pubsub.publish(targetTopic, payload);
      const recipients = result.recipients.map((peerId) => peerId.toString());
      publishedMessages += 1;
      totalWireBytes += payload.byteLength;
      totalRecipientSends += recipients.length;
      if (recipients.length > maxRecipientsPerPublish) {
        maxRecipientsPerPublish = recipients.length;
      }
      return { recipients };
    },
    stats(): SoftFeedRelayPublisherTransportStats {
      return {
        relayPeerCount: relayTargets.length,
        connectedRelayPeers: this.connectedRelayPeerIds().length,
        topicSubscribers: pubsub.getSubscribers(topic).length,
        publishedMessages,
        totalWireBytes,
        totalRecipientSends,
        maxRecipientsPerPublish,
      };
    },
    async close(): Promise<void> {
      if (closed) return;
      closed = true;
      closeController.abort();
      if (reconnectTimer !== undefined) {
        clearInterval(reconnectTimer);
        reconnectTimer = undefined;
      }
      await dialInFlight?.catch(() => undefined);
      await node.stop();
    },
  });
};
