// A producer for member tests, built from the shared protocol functions: it
// serves blobs on `blob-by-id`, offers and announces them, publishes
// manifests and collects attestations. It is not the sequencer's client.
import { DaBlobGossipTopic, daBlobId } from "@al-ft/midgard-core/da-blob";
import {
  type DaBlobRef,
  type DaBlockAttestation,
  decodeDaBlockAttestation,
  encodeDaBlobOffer,
  encodeDaBlockManifest,
  encodeDaBlockProposal,
} from "@al-ft/midgard-core/da-messages";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  type DaBlobHaveSender,
  daGossipsubOptions,
  openDaBlobHaveSender,
  serveDaBlobById,
  serveDaBlobHave,
} from "@al-ft/midgard-da/blob-net";
import { decodeHeaderCbor } from "@al-ft/midgard-sdk/core";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { type GossipSub, gossipsub } from "@libp2p/gossipsub";
import { type Identify, identify } from "@libp2p/identify";
import { peerIdFromString } from "@libp2p/peer-id";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p, type Libp2p } from "libp2p";

import {
  FINGERPRINT,
  notify,
  topic,
  untilSubscribed,
} from "./member-network-waits.js";
import { hex, type Peer } from "./member-networks.js";

/** A member as the producer reaches it. */
export type ReachableMember = {
  readonly peer: Peer;
  readonly node: Libp2p<{ pubsub: GossipSub }>;
};

export type ReceivedAttestation = DaBlockAttestation & {
  readonly bytes: Buffer;
};

export type TestProducer = {
  readonly peer: Peer;
  /** Its libp2p node, to dial a member's protocols. */
  readonly node: Libp2p<{ identify: Identify; pubsub: GossipSub }>;
  /** `blob-by-id` requests served, per blob id. */
  readonly served: Map<string, number>;
  /** Attestations received, in order, each with its message bytes. */
  readonly attestations: ReceivedAttestation[];
  /** The ids of each `blob-have` frame members sent it, in order. */
  readonly haves: Buffer[][];
  /** Serves `blobs` from now on. */
  hold(blobs: readonly Uint8Array[]): void;
  /** Dials each member it has no open connection to, and waits until
   * gossip flows both ways. */
  connect(members: readonly ReachableMember[]): Promise<void>;
  offer(blobs: readonly Uint8Array[]): Promise<void>;
  /** Announces the blobs' ids on `blob-have` to each member. */
  announce(
    members: readonly ReachableMember[],
    blobs: readonly Uint8Array[],
  ): void;
  /** Publishes a manifest of `header` over `blobs`, or naming `refs` when
   * given; returns its bytes. */
  manifest(
    header: Uint8Array,
    blobs: readonly Uint8Array[],
    refs?: readonly DaBlobRef[],
    blockTimeMs?: bigint,
  ): Promise<Buffer>;
  stop(): Promise<void>;
};

const refsOf = (blobs: readonly Uint8Array[]) =>
  blobs.map((blob) => ({ blobId: daBlobId(blob), byteLength: blob.length }));

export const startTestProducer = async (peer: Peer): Promise<TestProducer> => {
  const node = await createLibp2p<{ identify: Identify; pubsub: GossipSub }>({
    privateKey: peer.privateKey,
    addresses: { listen: [`/ip4/127.0.0.1/tcp/${peer.port.toString()}`] },
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [
      yamux({
        maxInboundStreams: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
        maxOutboundStreams: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
        maxMessageSize: DA_TRANSPORT_LIMITS.maxChunkBytes,
      }),
    ],
    services: {
      identify: identify(),
      pubsub: gossipsub(daGossipsubOptions(FINGERPRINT)),
    },
  });
  const held = new Map<string, Uint8Array>();
  const served = new Map<string, number>();
  await serveDaBlobById(node, FINGERPRINT, (blobId) => {
    served.set(hex(blobId), (served.get(hex(blobId)) ?? 0) + 1);
    return Promise.resolve(held.get(hex(blobId)));
  });
  // Members announce what they hold to every connection.
  const haves: Buffer[][] = [];
  await serveDaBlobHave(node, FINGERPRINT, (_peer, blobIds) => {
    haves.push(blobIds);
    notify();
  });
  const attestations: ReceivedAttestation[] = [];
  const { pubsub } = node.services;
  pubsub.subscribe(topic(DaBlobGossipTopic.attestations));
  pubsub.addEventListener("message", (event) => {
    if (event.detail.topic === topic(DaBlobGossipTopic.attestations)) {
      const bytes = Buffer.from(event.detail.data);
      attestations.push({ ...decodeDaBlockAttestation(bytes), bytes });
      notify();
    }
  });
  const senders = new Map<string, DaBlobHaveSender>();
  const publish = (name: DaBlobGossipTopic, data: Uint8Array) =>
    pubsub.publish(topic(name), data).then(() => undefined);

  return {
    peer,
    node,
    served,
    attestations,
    haves,
    hold: (blobs) => {
      for (const blob of blobs) {
        held.set(hex(daBlobId(blob)), blob);
      }
    },
    connect: async (members) => {
      await Promise.all(
        members.map(async (member) => {
          const open = node
            .getConnections(peerIdFromString(member.peer.peerId))
            .some((connection) => connection.status === "open");
          if (!open) {
            const connection = await node.dial(multiaddr(member.peer.address));
            senders.set(
              member.peer.peerId,
              openDaBlobHaveSender(connection, FINGERPRINT),
            );
          }
          await Promise.all([
            untilSubscribed(
              pubsub,
              DaBlobGossipTopic.blockManifests,
              member.peer.peerId,
            ),
            untilSubscribed(
              pubsub,
              DaBlobGossipTopic.blobOffers,
              member.peer.peerId,
            ),
            untilSubscribed(
              member.node.services.pubsub,
              DaBlobGossipTopic.attestations,
              peer.peerId,
            ),
          ]);
        }),
      );
    },
    offer: (blobs) =>
      publish(
        DaBlobGossipTopic.blobOffers,
        encodeDaBlobOffer({
          deploymentFingerprint: Buffer.from(FINGERPRINT, "hex"),
          blobs: refsOf(blobs),
        }),
      ),
    announce: (members, blobs) => {
      for (const member of members) {
        senders
          .get(member.peer.peerId)!
          .announce(blobs.map((blob) => daBlobId(blob)));
      }
    },
    manifest: async (
      header,
      blobs,
      refs = refsOf(blobs),
      blockTimeMs = decodeHeaderCbor(header).endTime,
    ) => {
      const bytes = encodeDaBlockManifest({
        deploymentFingerprint: Buffer.from(FINGERPRINT, "hex"),
        header,
        blobs: refs,
      });
      await publish(
        DaBlobGossipTopic.blockManifests,
        encodeDaBlockProposal(bytes, blockTimeMs),
      );
      return bytes;
    },
    stop: async () => {
      await node.stop();
    },
  };
};
