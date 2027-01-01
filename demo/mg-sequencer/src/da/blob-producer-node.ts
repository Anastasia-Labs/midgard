import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import type { DaBlobClientMember } from "@al-ft/midgard-da/blob-client";
import { daGossipsubOptions } from "@al-ft/midgard-da/blob-net";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { type GossipSub, gossipsub } from "@libp2p/gossipsub";
import { type Identify, identify } from "@libp2p/identify";
import { peerIdFromString } from "@libp2p/peer-id";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p, type Libp2p } from "libp2p";

import { loadAndValidateProducerIdentity } from "./libp2p-producer.create-da-libp2p-retained-payload-request-handlers.js";
import type { DaProducerPublicationManifest } from "./libp2p-producer.parse-committee-peers.js";

type DaNodeServices = { identify: Identify; pubsub: GossipSub };

export const daBlobProducerMembers = (
  producer: DaProducerPublicationManifest,
): DaBlobClientMember[] =>
  producer.committeePeers.map((peer) => ({
    id: peerIdFromString(peer.peerId),
    addresses: peer.multiaddrs.map((address) => multiaddr(address)),
    signerIndex: peer.signerIndex,
  }));

export const createDaBlobProducerNode = async (
  producer: DaProducerPublicationManifest,
): Promise<Libp2p<DaNodeServices>> => {
  const identity = await loadAndValidateProducerIdentity(producer);
  return createLibp2p<DaNodeServices>({
    privateKey: identity.privateKey,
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
      pubsub: gossipsub(daGossipsubOptions(producer.deploymentFingerprint)),
    },
  });
};
