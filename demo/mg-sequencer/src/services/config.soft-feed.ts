/**
 * `SOFT_FEED_RELAY_PEERS`: optional comma-separated libp2p multiaddrs
 * (each ending in `/p2p/<peerId>`) of dedicated Tier-1 soft-feed relay nodes
 * (`D = 2..4` recommended). When configured, `mg-sequencer` publishes
 * soft-confirmation batches exclusively to these relays over an outbound-only
 * libp2p host so sequencer egress stays constant regardless of public `mg-node`
 * fleet size. Empty (default) publishes over the shared node libp2p host.
 */
import { l2PeerListConfig } from "./config.l2-tx-peers.js";

export const SOFT_FEED_RELAY_PEERS_MAX = 16;

export const softFeedRelayPeersConfig = l2PeerListConfig(
  "SOFT_FEED_RELAY_PEERS",
  SOFT_FEED_RELAY_PEERS_MAX,
);
