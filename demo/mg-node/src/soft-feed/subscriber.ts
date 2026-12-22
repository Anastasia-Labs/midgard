import {
  SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
  SOFT_FEED_HEAD_INTERVAL_MS,
  softFeedGossipTopic,
  softFeedReplayProtocol,
  verifyAndDecodeSoftFeedMessage,
} from "@al-ft/midgard-core/soft-feed";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { gossipsub, StrictSign } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p, type Libp2p } from "libp2p";

import {
  SOFT_FEED_GOSSIP_MAX_AGE_MS,
  SOFT_FEED_GOSSIP_MAX_FUTURE_MS,
} from "./overlay.helpers.js";
import type { MgNodeSoftOverlay } from "./overlay.js";
import { readSoftFeedPage } from "./replay.js";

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
  /** Asks a peer for batches signed on the new landed parent. */
  resync(): void;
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

  let closed = false;
  const apply = async (raw: Uint8Array, replay: boolean): Promise<boolean> => {
    const op = resolveActiveOperatorKey();
    const activeOperatorKey = op instanceof Promise ? await op : op;
    const landedTipHeaderHash = options.landedTipHeaderHash();
    if (activeOperatorKey === undefined || landedTipHeaderHash === undefined) {
      recordDrop(
        activeOperatorKey === undefined
          ? "not_active_operator"
          : "parent_header_mismatch",
      );
      return false;
    }
    const decoded = await verifyAndDecodeSoftFeedMessage(raw, {
      expectedHubOraclePolicyId: options.hubOraclePolicyId,
      expectedActiveOperatorKey: activeOperatorKey,
      expectedParentHeaderHash: landedTipHeaderHash,
    });
    if (!decoded.ok) {
      recordDrop(decoded.reason);
      return false;
    }
    if (closed) return false;
    const currentParent = options.landedTipHeaderHash();
    const currentOperator =
      options.activeOperatorKeySync === undefined
        ? cachedOperatorKey
        : options.activeOperatorKeySync()?.toLowerCase();
    if (!replay) {
      const signedAt = Number(
        "envelope" in decoded
          ? decoded.envelope.publishedAtMs
          : decoded.batch.publishedAtMs,
      );
      const now = nowMs();
      if (signedAt < now - SOFT_FEED_GOSSIP_MAX_AGE_MS) {
        recordDrop("timestamp_too_old");
        return false;
      }
      if (signedAt > now + SOFT_FEED_GOSSIP_MAX_FUTURE_MS) {
        recordDrop("timestamp_in_future");
        return false;
      }
    }
    if ("rejections" in decoded) {
      if (replay || currentOperator !== decoded.signerKeyHash) return false;
      options.overlay.refusals.record(decoded.rejections);
      return true;
    }
    if ("head" in decoded) {
      if (
        replay ||
        currentParent !== landedTipHeaderHash ||
        currentOperator !== decoded.signerKeyHash
      )
        return false;
      const { seq } = decoded.envelope;
      options.overlay.observeHead(
        currentParent,
        currentOperator,
        seq,
        decoded.head,
      );
      if (decoded.head === "live" && seq > options.overlay.sequence)
        catchUp(false);
      return true;
    }
    totalUncompressedBytes += decoded.uncompressedBytes;
    // Gossip and replay may overlap. The overlay remains the single writer,
    // rechecking the current parent and signer after asynchronous decompression.
    if (replay && decoded.batch.seq <= options.overlay.sequence) return true;
    const applied = options.overlay.applyVerifiedBatch(decoded, {
      hubOraclePolicyId: options.hubOraclePolicyId,
      landedTipHeaderHash: currentParent,
      activeOperatorKey: currentOperator,
    });
    if (!applied.accepted) {
      recordDrop(applied.reason, false);
      if (!replay && applied.reason === "sequence_gap") catchUp(false);
      return false;
    }
    appliedMessages++;
    lastLagMs = Math.max(0, nowMs() - Number(decoded.batch.publishedAtMs));
    return true;
  };

  const peers = new Set(options.peers);
  let recovering: Promise<void> | undefined;
  const recover = async () => {
    const signer = await resolveActiveOperatorKey();
    const parent = options.landedTipHeaderHash();
    if (parent === undefined || signer === undefined) return;
    for (const address of peers) {
      try {
        let more = true;
        while (!closed && more && parent === options.landedTipHeaderHash()) {
          const after = options.overlay.sequence;
          more = await readSoftFeedPage(
            node,
            multiaddr(address),
            softFeedReplayProtocol(topic),
            signer,
            parent,
            after,
            async (wire) => {
              if (closed || parent !== options.landedTipHeaderHash())
                return false;
              totalWireBytes += wire.length;
              return apply(wire, true);
            },
          );
          if (options.overlay.sequence <= after) break;
        }
      } catch {
        // Another configured peer may hold the missing prefix.
      }
    }
  };
  // A landing during a recovery leaves that recovery on the old parent.
  let landed = false;
  // While the next batch cannot be applied, each later gossip message would
  // fetch it again. Only the idle check and a landing retry it.
  function catchUp(retryStalled = true) {
    if (closed || recovering || peers.size === 0) return;
    if (!retryStalled && options.overlay.stalledReason !== undefined) return;
    landed = false;
    recovering = recover().finally(() => {
      recovering = undefined;
      if (landed) catchUp();
    });
  }

  const onMessage = (
    event: CustomEvent<{ topic: string; data: Uint8Array }>,
  ) => {
    if (event.detail.topic !== topic) return;
    receivedMessages++;
    const raw = event.detail.data;
    totalWireBytes += raw.byteLength;
    if (queuedCount >= maxQueuedMessages) {
      recordDrop("queue_full");
      return;
    }
    queuedCount++;
    applyChain = applyChain.then(async () => {
      try {
        await apply(raw, false);
      } catch {
        recordDrop("subscriber_error");
      } finally {
        queuedCount--;
      }
    });
  };

  pubsub.addEventListener("message", onMessage);
  pubsub.subscribe(topic);
  if (ownsNode) await node.start();
  const connect = async () => {
    const connected = new Set(
      node.getConnections().map((c) => c.remotePeer.toString()),
    );
    await Promise.all(
      [...peers].map(async (address) => {
        try {
          const addr = multiaddr(address);
          const id = addr.getComponents().find((c) => c.name === "p2p")?.value;
          if (!closed && (!id || !connected.has(id)))
            await node.dial(addr, { signal: AbortSignal.timeout(4_000) });
        } catch {
          // Redial on the next idle check, including a peer absent at startup.
        }
      }),
    );
    // Gossip may be partitioned or filtered while replay still works, so a
    // view that has heard no live head for three intervals asks its peers.
    const { current, headAgeMs } = options.overlay.status();
    if (
      !current ||
      headAgeMs === null ||
      headAgeMs > 3 * SOFT_FEED_HEAD_INTERVAL_MS
    )
      catchUp();
  };
  await connect();
  const reconnect = setInterval(() => {
    void connect();
  }, 5_000);
  reconnect.unref();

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
    resync(): void {
      landed = true;
      catchUp();
    },
    async dial(peerMultiaddr: string): Promise<void> {
      await node.dial(multiaddr(peerMultiaddr));
      peers.add(peerMultiaddr);
      catchUp();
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
      closed = true;
      clearInterval(reconnect);
      pubsub.removeEventListener("message", onMessage);
      pubsub.unsubscribe(topic);
      await applyChain.catch(() => undefined);
      await recovering;
      if (ownsNode) await node.stop();
    },
  });
};
