import {
  SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
  softFeedGossipTopic,
  verifyAndDecodeSoftFeedBatch,
} from "@al-ft/midgard-core/soft-feed";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { gossipsub, StrictSign } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p, type Libp2p } from "libp2p";

import type { MgNodeSoftOverlay } from "./overlay.js";

export const DEFAULT_MAX_QUEUED_SOFT_MESSAGES = 512;
export const DEFAULT_ACTIVE_OPERATOR_CACHE_TTL_MS = 10_000;

type PubsubService = Readonly<{
  subscribe(topic: string): void;
  unsubscribe(topic: string): void;
  getSubscribers?(topic: string): readonly unknown[];
  addEventListener(
    event: "message",
    listener: (event: CustomEvent<{ topic: string; data: Uint8Array }>) => void,
  ): void;
  removeEventListener(
    event: "message",
    listener: (event: CustomEvent<{ topic: string; data: Uint8Array }>) => void,
  ): void;
}>;

export type SoftFeedSubscriberOptions = Readonly<{
  hubOraclePolicyId: string;
  /** Sequencer or relay libp2p multiaddrs to dial for GossipSub mesh peering. */
  peers: readonly string[];
  overlay: MgNodeSoftOverlay;
  landedTipHeaderHash: () => string | undefined;
  /**
   * Async active-operator resolver (used as a reactive TTL-cached fallback when
   * `activeOperatorKeySync` is not provided).
   */
  activeOperatorKey?: () => Promise<string | undefined>;
  /**
   * Zero-await synchronous active-operator getter fed reactively from the L1
   * follower (preferred on the hot path).
   */
  activeOperatorKeySync?: () => string | undefined;
  /**
   * Cache TTL in ms for async `activeOperatorKey` lookups (default 10_000 ms).
   * Ignored when `activeOperatorKeySync` is provided.
   */
  activeOperatorKeyTtlMs?: number;
  /** Bounded inbound GossipSub payload queue depth (default 512). */
  maxQueuedMessages?: number;
  /** Optional GossipSub heartbeat interval in ms (defaults to library default). */
  heartbeatIntervalMs?: number;
  nowMs?: () => number;
  /** Optional shared `mg-node` libp2p host (with GossipSub enabled) to avoid spawning a second host. */
  existingHost?: Libp2p;
  listenMultiaddrs?: readonly string[];
}>;

export type SoftFeedSubscriberStats = Readonly<{
  receivedMessages: number;
  appliedMessages: number;
  droppedMessages: number;
  droppedByReason: Readonly<Record<string, number>>;
  totalWireBytes: number;
  totalUncompressedBytes: number;
  queuedCount: number;
  maxQueuedMessages: number;
  lastLagMs: number;
  operatorKeyLookups: number;
  connectedPeers: number;
  topicSubscribers: number;
}>;

export type SoftFeedSubscriber = Readonly<{
  topic: string;
  peerId: string;
  multiaddrs: readonly string[];
  /** Reactively pushes a new L1 active operator key into memory (zero hot-path await). */
  setActiveOperatorKey(operatorKey: string | undefined): void;
  /** Marks the cached active operator key stale so the next lookup refreshes it. */
  invalidateActiveOperatorKey(): void;
  /** Dials an additional relay/sequencer peer multiaddr. */
  dial(peerMultiaddr: string): Promise<void>;
  /** Live counters for drop, lag, queue depth, and compression telemetry. */
  stats(): SoftFeedSubscriberStats;
  close(): Promise<void>;
}>;

/**
 * Subscribes to `/midgard/<hubOraclePolicyId>/soft-feed/v1` over libp2p
 * GossipSub (`StrictSign`), verifies deployment + Ed25519 signature + active
 * operator + parent header BEFORE bounded async zstd decompression, and applies
 * valid deltas to `MgNodeSoftOverlay`.
 */
export const startMgNodeSoftFeedSubscriber = async (
  options: SoftFeedSubscriberOptions,
): Promise<SoftFeedSubscriber> => {
  const topic = softFeedGossipTopic(options.hubOraclePolicyId);
  const nowMs = options.nowMs ?? (() => Date.now());
  const maxQueuedMessages = Math.max(
    1,
    options.maxQueuedMessages ?? DEFAULT_MAX_QUEUED_SOFT_MESSAGES,
  );
  const activeOperatorKeyTtlMs = Math.max(
    0,
    options.activeOperatorKeyTtlMs ?? DEFAULT_ACTIVE_OPERATOR_CACHE_TTL_MS,
  );
  const ownsNode = options.existingHost === undefined;
  const node: Libp2p =
    options.existingHost ??
    (await createLibp2p({
      addresses: { listen: [...(options.listenMultiaddrs ?? [])] },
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
          ...(options.heartbeatIntervalMs === undefined
            ? {}
            : { heartbeatInterval: options.heartbeatIntervalMs }),
        }),
      },
    }));

  const pubsub = (node.services as { pubsub?: PubsubService }).pubsub;
  if (pubsub === undefined) {
    throw new Error(
      "Shared libp2p host must configure gossipsub service for soft-feed",
    );
  }

  // Reactive in-memory active-operator cache so the hot message loop avoids
  // per-message async DB/RPC lookups.
  let cachedOperatorKey: string | undefined;
  let cachePopulated = false;
  let cacheUpdatedAtMs = 0;
  let operatorKeyLookups = 0;
  let inFlightOperatorRefresh: Promise<string | undefined> | undefined;

  const refreshOperatorKey = async (): Promise<string | undefined> => {
    if (options.activeOperatorKey === undefined) return cachedOperatorKey;
    if (inFlightOperatorRefresh !== undefined) return inFlightOperatorRefresh;
    operatorKeyLookups += 1;
    const refresh = options
      .activeOperatorKey()
      .then((key) => {
        if (inFlightOperatorRefresh !== refresh) return cachedOperatorKey;
        const normalized = key?.toLowerCase();
        cachedOperatorKey = normalized;
        cachePopulated = true;
        cacheUpdatedAtMs = nowMs();
        options.overlay.onOperatorShiftChanged(normalized);
        return normalized;
      })
      .catch(() => cachedOperatorKey)
      .finally(() => {
        if (inFlightOperatorRefresh === refresh)
          inFlightOperatorRefresh = undefined;
      });
    inFlightOperatorRefresh = refresh;
    return refresh;
  };

  const resolveActiveOperatorKey = ():
    | string
    | undefined
    | Promise<string | undefined> => {
    if (options.activeOperatorKeySync !== undefined) {
      return options.activeOperatorKeySync()?.toLowerCase();
    }
    if (options.activeOperatorKey === undefined) {
      return cachedOperatorKey;
    }
    if (
      cachePopulated &&
      (activeOperatorKeyTtlMs === 0 ||
        nowMs() - cacheUpdatedAtMs < activeOperatorKeyTtlMs)
    ) {
      return cachedOperatorKey;
    }
    return refreshOperatorKey();
  };

  // Prime cache once on startup so the very first GossipSub batch hits memory.
  if (
    options.activeOperatorKeySync === undefined &&
    options.activeOperatorKey !== undefined
  ) {
    await refreshOperatorKey();
  }

  let receivedMessages = 0;
  let appliedMessages = 0;
  let droppedMessages = 0;
  const droppedByReason = new Map<string, number>();
  let totalWireBytes = 0;
  let totalUncompressedBytes = 0;
  let lastLagMs = 0;
  let applyChain: Promise<void> = Promise.resolve();
  let queuedCount = 0;

  const recordDrop = (reason: string, recordOnOverlay = true): void => {
    droppedMessages += 1;
    droppedByReason.set(reason, (droppedByReason.get(reason) ?? 0) + 1);
    if (recordOnOverlay) {
      options.overlay.recordExternalDrop(reason);
    }
  };

  const onMessage = (
    event: CustomEvent<{ topic: string; data: Uint8Array }>,
  ) => {
    if (event.detail.topic !== topic) return;
    receivedMessages += 1;
    const raw = event.detail.data;
    totalWireBytes += raw.byteLength;
    if (queuedCount >= maxQueuedMessages) {
      recordDrop("queue_full");
      return;
    }
    queuedCount += 1;
    applyChain = applyChain.then(async () => {
      try {
        const opMaybePromise = resolveActiveOperatorKey();
        const activeOperatorKey =
          opMaybePromise instanceof Promise
            ? await opMaybePromise
            : opMaybePromise;
        const landedTipHeaderHash = options.landedTipHeaderHash();
        // Fail closed before verifying/decompressing untrusted payloads when
        // pre-sync state has not yet learned the active operator or landed tip.
        if (activeOperatorKey === undefined) {
          recordDrop("not_active_operator");
          return;
        }
        if (landedTipHeaderHash === undefined) {
          recordDrop("parent_header_mismatch");
          return;
        }
        // Pre-decompression verification: bad signatures, wrong deployments,
        // wrong operators, or mismatched parents are rejected before zstd runs.
        const decoded = await verifyAndDecodeSoftFeedBatch(raw, {
          expectedHubOraclePolicyId: options.hubOraclePolicyId,
          expectedActiveOperatorKey: activeOperatorKey,
          expectedParentHeaderHash: landedTipHeaderHash,
        });
        if (!decoded.ok) {
          recordDrop(decoded.reason);
          return;
        }
        totalUncompressedBytes += decoded.uncompressedBytes;
        const applied = options.overlay.applyVerifiedBatch(decoded, {
          hubOraclePolicyId: options.hubOraclePolicyId,
          // Rollback and operator rotation can run while zstd is in flight.
          // Let the overlay apply its existing checks to the current view.
          landedTipHeaderHash: options.landedTipHeaderHash(),
          activeOperatorKey:
            options.activeOperatorKeySync === undefined
              ? cachedOperatorKey
              : options.activeOperatorKeySync(),
        });
        if (applied.accepted) {
          appliedMessages += 1;
          lastLagMs = Math.max(
            0,
            nowMs() - Number(decoded.batch.publishedAtMs),
          );
        } else {
          // Overlay already incremented its own rejection/drop counters.
          recordDrop(applied.reason, false);
        }
      } catch {
        recordDrop("subscriber_error");
      } finally {
        queuedCount -= 1;
      }
    });
  };

  pubsub.addEventListener("message", onMessage);
  pubsub.subscribe(topic);

  if (ownsNode) await node.start();
  for (const peer of options.peers) {
    try {
      await node.dial(multiaddr(peer));
    } catch {
      // Peer may still be starting; GossipSub reconnects or caller can redial.
    }
  }

  return Object.freeze({
    topic,
    peerId: node.peerId.toString(),
    multiaddrs: node.getMultiaddrs().map((ma) => ma.toString()),
    setActiveOperatorKey(operatorKey: string | undefined): void {
      inFlightOperatorRefresh = undefined;
      const normalized = operatorKey?.toLowerCase();
      cachedOperatorKey = normalized;
      cachePopulated = true;
      cacheUpdatedAtMs = nowMs();
      options.overlay.onOperatorShiftChanged(normalized);
    },
    invalidateActiveOperatorKey(): void {
      inFlightOperatorRefresh = undefined;
      cachedOperatorKey = undefined;
      cachePopulated = false;
      cacheUpdatedAtMs = 0;
    },
    async dial(peerMultiaddr: string): Promise<void> {
      await node.dial(multiaddr(peerMultiaddr));
    },
    stats(): SoftFeedSubscriberStats {
      const reasons: Record<string, number> = {};
      for (const [reason, count] of droppedByReason) reasons[reason] = count;
      return {
        receivedMessages,
        appliedMessages,
        droppedMessages,
        droppedByReason: reasons,
        totalWireBytes,
        totalUncompressedBytes,
        queuedCount,
        maxQueuedMessages,
        lastLagMs,
        operatorKeyLookups,
        connectedPeers: node.getConnections().length,
        topicSubscribers: pubsub.getSubscribers?.(topic).length ?? 0,
      };
    },
    close: async () => {
      pubsub.removeEventListener("message", onMessage);
      pubsub.unsubscribe(topic);
      await applyChain.catch(() => undefined);
      if (ownsNode) await node.stop();
    },
  });
};
