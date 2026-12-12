import {
  DaBlobGossipTopic,
  daBlobGossipTopicId,
} from "@al-ft/midgard-core/da-blob";
import {
  type DaBlobRef,
  encodeDaBlobOffer,
} from "@al-ft/midgard-core/da-messages";
import type { GossipSub } from "@libp2p/gossipsub";
import type { Connection } from "@libp2p/interface";

import type { DaFirstHopConnectionEvent } from "./blob-client.connections.js";
import { DaFirstHop } from "./blob-client.first-hop.js";
import {
  type DaBlobHaveSender,
  openDaBlobHaveSender,
} from "./blob-net.blob-have.js";
import type { DaTimer } from "./blob-net.kept-connection.js";

export type DaFirstHopNet = ReturnType<typeof daFirstHopNet>;

/**
 * The client's first-hop peers on the wire: which are ready, the offers and
 * manifests it publishes, and the blob ids it announces to them.
 *
 * A connected first-hop member is ready once the client's own gossip stream
 * to it is open and its subscriptions to the offer and manifest topics are
 * known: before both, gossipsub sends it nothing that is published. Only a
 * ready peer is announced blobs or counted by the first-hop rule.
 */
export const daFirstHopNet = (input: {
  readonly pubsub: GossipSub;
  readonly deploymentFingerprint: Buffer;
  readonly timer: DaTimer;
  /** Hears each peer as it becomes ready. */
  readonly onReady: (peer: string) => void;
}) => {
  const { pubsub, deploymentFingerprint } = input;
  const offersTopic = daBlobGossipTopicId(
    deploymentFingerprint,
    DaBlobGossipTopic.blobOffers,
  );
  const manifestsTopic = daBlobGossipTopicId(
    deploymentFingerprint,
    DaBlobGossipTopic.blockManifests,
  );
  const firstHop = new DaFirstHop(input.timer);
  const placed = new Map<string, Connection>();
  const gossipOpen = new WeakSet<Connection>();
  const senders = new Map<string, DaBlobHaveSender>();
  let stopped = false;

  // Gossip delivery is not guaranteed, and a publish that fails is a lost
  // message: a lost offer needs nothing, since the manifest names the blob,
  // and a manifest is published again until threshold.
  const publish = (topic: string, bytes: Uint8Array): Promise<void> =>
    pubsub.publish(topic, bytes).then(
      () => undefined,
      () => undefined,
    );

  const announceTo = (
    peers: readonly string[],
    blobIds: readonly Uint8Array[],
  ) => {
    for (const peer of peers) {
      senders.get(peer)?.announce(blobIds);
    }
  };

  const subscribed = (topic: string, peer: string) =>
    pubsub.getSubscribers(topic).some((id) => id.toString() === peer);

  const checkReady = (peer: string) => {
    const connection = placed.get(peer);
    if (
      stopped ||
      connection === undefined ||
      firstHop.has(peer) ||
      !gossipOpen.has(connection) ||
      !subscribed(offersTopic, peer) ||
      !subscribed(manifestsTopic, peer)
    ) {
      return;
    }
    firstHop.add(peer);
    senders.set(peer, openDaBlobHaveSender(connection, deploymentFingerprint));
    input.onReady(peer);
  };

  return {
    /** Ready peers. */
    get peers(): string[] {
      return firstHop.peers;
    },
    publishManifest: (manifest: Uint8Array) =>
      publish(manifestsTopic, manifest),
    /** Announces blobs to the given peers without starting their clocks:
     * a recovery announcement. */
    announceTo,
    /** Offers new blobs and announces each by the first-hop rule. */
    offerAndAnnounce: async (refs: readonly DaBlobRef[]) => {
      await publish(
        offersTopic,
        encodeDaBlobOffer({ deploymentFingerprint, blobs: refs }),
      );
      const byPeer = new Map<string, Uint8Array[]>();
      for (const ref of refs) {
        for (const peer of firstHop.announce()) {
          const ids = byPeer.get(peer);
          if (ids === undefined) byPeer.set(peer, [ref.blobId]);
          else ids.push(ref.blobId);
        }
      }
      for (const [peer, blobIds] of byPeer) {
        senders.get(peer)!.announce(blobIds);
      }
    },
    /** The peer requested something from the client. */
    requested: (peer: string) => {
      firstHop.requested(peer);
    },
    onConnectionChange: (event: DaFirstHopConnectionEvent) => {
      const peer = event.member.id.toString();
      if (event.status === "connected") {
        placed.set(peer, event.connection);
        checkReady(peer);
        return;
      }
      placed.delete(peer);
      firstHop.remove(peer);
      senders.delete(peer);
    },
    /** Gossipsub has taken its outbound stream on `connection` into use. */
    onGossipOpen: (connection: Connection) => {
      gossipOpen.add(connection);
      checkReady(connection.remotePeer.toString());
    },
    onSubscriptionChange: (peer: string) => {
      checkReady(peer);
    },
    /** Each first-hop member connected, whether it is ready and whether it
     * is behind. */
    health: () =>
      [...placed.keys()].map((peerId) => ({
        peerId,
        connected: firstHop.has(peerId),
        behind: firstHop.isBehind(peerId),
      })),
    stop: () => {
      stopped = true;
      firstHop.stop();
    },
  };
};
