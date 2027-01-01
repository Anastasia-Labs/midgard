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

export const l2PeerListConfig = (name: string, max: number) =>
  Config.string(name).pipe(
    Config.withDefault(""),
    Config.mapAttempt((input) => {
      if (input.trim().length === 0) return [] as readonly string[];
      const peers = input
        .split(",")
        .map((peer) => parseL2PeerMultiaddr(peer.trim())?.multiaddr);
      if (
        peers.length > max ||
        peers.some((peer) => peer === undefined) ||
        new Set(peers).size !== peers.length
      ) {
        throw new Error(
          `${name} needs 1 to ${max.toString()} distinct libp2p multiaddrs with /p2p/<peerId>, comma separated`,
        );
      }
      return peers as readonly string[];
    }),
  );

export const l2TxPeersConfig = l2PeerListConfig("L2_TX_PEERS", L2_TX_PEERS_MAX);
