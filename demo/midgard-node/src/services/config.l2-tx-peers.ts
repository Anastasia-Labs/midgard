/**
 * `L2_TX_PEERS`: the libp2p multiaddrs (including `/p2p/<peerId>`) of the other
 * operators' nodes that this node shares its accepted L2 transactions with
 * (`fibers/l2-tx-peer-forwarder.ts`), comma separated. Empty (the default)
 * turns sharing off.
 */
import { Config } from "effect";

import { parseL2PeerMultiaddr } from "../l2-peer/libp2p-transport.js";

/** At most this many peers; a curated operator set is small. */
export const L2_TX_PEERS_MAX = 16;

export const l2TxPeersConfig = Config.string("L2_TX_PEERS").pipe(
  Config.withDefault(""),
  Config.mapAttempt((input) => {
    if (input.trim().length === 0) return [] as readonly string[];
    const peers = input
      .split(",")
      .map((peer) => parseL2PeerMultiaddr(peer.trim())?.multiaddr);
    if (
      peers.length > L2_TX_PEERS_MAX ||
      peers.some((peer) => peer === undefined) ||
      new Set(peers).size !== peers.length
    ) {
      throw new Error(
        `L2_TX_PEERS needs 1 to ${L2_TX_PEERS_MAX.toString()} distinct libp2p multiaddrs with /p2p/<peerId>, comma separated`,
      );
    }
    return peers as readonly string[];
  }),
);
