import type { DaBlockAttestation } from "@al-ft/midgard-core/da-messages";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  daGossipsubOptions,
  hangUpOnLostGossipStream,
  keepDaConnection,
} from "@al-ft/midgard-da/blob-net";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { type GossipSub, gossipsub } from "@libp2p/gossipsub";
import { type Identify, identify } from "@libp2p/identify";
import type { PrivateKey } from "@libp2p/interface";
import { peerIdFromPrivateKey, peerIdFromString } from "@libp2p/peer-id";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p, type Libp2p } from "libp2p";

import { createDaConnectionGater } from "../da/libp2p/DaConnectionGater.js";
import type { DaPeerRegistry } from "../da/libp2p/DaPeerRegistry.js";
import {
  exchangeMemberBlobs,
  type LandedBlobHandlers,
  type ManifestRequestResult,
  type MemberBlobOptions,
  type MemberBlobs,
  type MemberNetworkClock,
} from "./member-network.blob-requests.js";
import {
  acceptMemberGossip,
  type MemberGossipOptions,
} from "./member-network.gossip.js";

export type {
  LandedBlobHandlers,
  ManifestRequestResult,
  MemberBlobOptions,
  MemberBlobs,
  MemberGossipOptions,
  MemberNetworkClock,
};

export type MemberNetworkServices = {
  readonly identify: Identify;
  readonly pubsub: GossipSub;
};

export type MemberNetworkOptions = MemberGossipOptions &
  MemberBlobOptions & {
    readonly privateKey: PrivateKey;
    /** The committee, the member among them, and the producers. */
    readonly registry: DaPeerRegistry;
    readonly deploymentFingerprint: string;
    readonly listenMultiaddrs: readonly string[];
    readonly announceMultiaddrs: readonly string[];
    /** Defaults to `performance.now` and `setTimeout`. */
    readonly clock?: MemberNetworkClock;
  };

export type MemberNetwork = MemberBlobs & {
  readonly node: Libp2p<MemberNetworkServices>;
  /** Publishes the member's own attestation on `attestations`. */
  publishAttestation(attestation: DaBlockAttestation): Promise<void>;
  /** Stops keeping connections, aborts the open requests, cancels the
   * timer and stops the node. */
  stop(): Promise<void>;
};

const systemClock: MemberNetworkClock = {
  now: () => performance.now(),
  timer: (callback, delayMs) => {
    const timeout = setTimeout(callback, delayMs);
    return () => {
      clearTimeout(timeout);
    };
  },
};

/**
 * Starts a committee member's libp2p node: TCP, Noise and Yamux behind the
 * registry's gater, the three gossip topics, and the blob data plane. The
 * member keeps a connection to each member with a higher signer index and
 * only accepts the others; it dials no producer and discovers no one.
 */
export const startMemberNetwork = async (
  options: MemberNetworkOptions,
): Promise<MemberNetwork> => {
  const { registry, deploymentFingerprint } = options;
  const clock = options.clock ?? systemClock;
  const self = peerIdFromPrivateKey(options.privateKey);
  const local = registry.getByPeerId(self)?.signerIndex;
  if (local === undefined) {
    throw new Error(
      `DA libp2p peer ${self.toString()} is not a committee member in the registry`,
    );
  }
  const node = await createLibp2p<MemberNetworkServices>({
    start: false,
    privateKey: options.privateKey,
    addresses: {
      listen: [...options.listenMultiaddrs],
      announce: [...options.announceMultiaddrs],
    },
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [
      yamux({
        maxInboundStreams: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
        maxOutboundStreams: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
        maxMessageSize: DA_TRANSPORT_LIMITS.maxChunkBytes,
      }),
    ],
    connectionGater: createDaConnectionGater(registry),
    services: {
      identify: identify(),
      pubsub: gossipsub(daGossipsubOptions(deploymentFingerprint)),
    },
  });
  hangUpOnLostGossipStream(node);
  const blobs = await exchangeMemberBlobs(
    node,
    deploymentFingerprint,
    clock,
    options,
  );
  await node.start();
  const publishAttestation = acceptMemberGossip(
    node.services.pubsub,
    registry,
    deploymentFingerprint,
    options,
  );
  const kept = registry
    .entries()
    .filter(
      (entry) => entry.signerIndex !== undefined && entry.signerIndex > local,
    )
    .map((entry) =>
      keepDaConnection(
        node,
        {
          id: peerIdFromString(entry.peerId),
          addresses: entry.multiaddrs.map((address) => multiaddr(address)),
        },
        () => undefined,
        clock.timer,
      ),
    );

  return {
    ...blobs,
    node,
    publishAttestation,
    stop: async () => {
      for (const keeper of kept) {
        keeper.stop();
      }
      blobs.stop();
      await node.stop();
    },
  };
};
