/**
 * `SOFT_FEED_RELAY_PEERS`: optional comma-separated libp2p multiaddrs
 * (each ending in `/p2p/<peerId>`) of dedicated Tier-1 soft-feed relay nodes
 * (`D = 2..4` recommended). When configured, `mg-sequencer` publishes
 * soft-confirmation batches exclusively to these relays over an outbound-only
 * libp2p host so sequencer egress stays constant regardless of public `mg-node`
 * fleet size. Empty (default) publishes over the shared node libp2p host.
 */
import { Config } from "effect";

import { parseL2PeerMultiaddr } from "../l2-peer/libp2p-transport.js";

export const SOFT_FEED_RELAY_PEERS_MAX = 16;

export const softFeedRelayPeersConfig = Config.string(
  "SOFT_FEED_RELAY_PEERS",
).pipe(
  Config.withDefault(""),
  Config.mapAttempt((input) => {
    if (input.trim().length === 0) return [] as readonly string[];
    const peers = input
      .split(",")
      .map((peer) => parseL2PeerMultiaddr(peer.trim())?.multiaddr);
    if (
      peers.length > SOFT_FEED_RELAY_PEERS_MAX ||
      peers.some((peer) => peer === undefined) ||
      new Set(peers).size !== peers.length
    ) {
      throw new Error(
        `SOFT_FEED_RELAY_PEERS needs 1 to ${SOFT_FEED_RELAY_PEERS_MAX.toString()} distinct libp2p multiaddrs with /p2p/<peerId>, comma separated`,
      );
    }
    return peers as readonly string[];
  }),
);
