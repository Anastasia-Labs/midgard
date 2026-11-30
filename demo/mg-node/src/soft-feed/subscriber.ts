import {
  decodeSoftFeedBatchCbor,
  SOFT_FEED_MAX_MESSAGE_BYTES,
  softFeedGossipTopic,
} from "@al-ft/midgard-core/soft-feed";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { gossipsub, StrictSign } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p } from "libp2p";

import type { MgNodeSoftOverlay, SoftFeedApplyResult } from "./overlay.js";

export type SoftFeedSubscriberOptions = Readonly<{
  hubOraclePolicyId: string;
  /** Sequencer/peer libp2p multiaddrs to dial for GossipSub mesh peering. */
  peers: readonly string[];
  overlay: MgNodeSoftOverlay;
  landedTipHeaderHash: () => string | undefined;
  activeOperatorKey: () => Promise<string | undefined>;
  listenMultiaddrs?: readonly string[];
  onBatchResult?: (result: SoftFeedApplyResult) => void;
}>;

export type SoftFeedSubscriber = Readonly<{
  topic: string;
  peerId: string;
  multiaddrs: readonly string[];
  dialPeer(peerMultiaddr: string): Promise<void>;
  close(): Promise<void>;
}>;

/**
 * Subscribes to `/midgard/<hubOraclePolicyId>/soft-feed/v1` over libp2p
 * GossipSub (`StrictSign`), verifies every signed batch against L1 active
 * operator + landed tip, and applies valid deltas to `MgNodeSoftOverlay`.
 */
export const startMgNodeSoftFeedSubscriber = async (
  options: SoftFeedSubscriberOptions,
): Promise<SoftFeedSubscriber> => {
  const topic = softFeedGossipTopic(options.hubOraclePolicyId);
  const node = await createLibp2p({
    addresses: { listen: [...(options.listenMultiaddrs ?? [])] },
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [yamux({ maxMessageSize: SOFT_FEED_MAX_MESSAGE_BYTES })],
    services: {
      identify: identify(),
      pubsub: gossipsub({
        globalSignaturePolicy: StrictSign,
        allowPublishToZeroTopicPeers: true,
        allowedTopics: new Set([topic]),
        maxInboundDataLength: SOFT_FEED_MAX_MESSAGE_BYTES,
      }),
    },
  });

  // Serialize async active-operator checks so incoming batches apply in arrival order.
  let applyChain: Promise<void> = Promise.resolve();

  const onMessage = (
    event: CustomEvent<{ topic: string; data: Uint8Array }>,
  ) => {
    if (event.detail.topic !== topic) return;
    const raw = event.detail.data;
    applyChain = applyChain.then(async () => {
      try {
        const batch = decodeSoftFeedBatchCbor(raw);
        const activeOperatorKey = await options.activeOperatorKey();
        const result = options.overlay.applyBatch(batch, {
          hubOraclePolicyId: options.hubOraclePolicyId,
          landedTipHeaderHash: options.landedTipHeaderHash(),
          activeOperatorKey,
        });
        options.onBatchResult?.(result);
      } catch {
        options.onBatchResult?.({
          accepted: false,
          reason: "invalid_tx_delta",
        });
      }
    });
  };

  node.services.pubsub.addEventListener("message", onMessage);
  node.services.pubsub.subscribe(topic);

  await node.start();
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
    dialPeer: async (peerMultiaddr: string) => {
      await node.dial(multiaddr(peerMultiaddr));
    },
    close: async () => {
      node.services.pubsub.removeEventListener("message", onMessage);
      node.services.pubsub.unsubscribe(topic);
      await applyChain.catch(() => undefined);
      await node.stop();
    },
  });
};
