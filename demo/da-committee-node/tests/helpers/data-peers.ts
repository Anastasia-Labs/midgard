// A peer that holds blocks as another committee member does for backfill:
// it serves `blob-by-id` and `manifest-by-header` from what the test gives
// it, counts the requests it answers, and can hold back some blob answers.
// It is built from the shared protocol functions and dials the member.
import { DaBlobGossipTopic, daBlobId } from "@al-ft/midgard-core/da-blob";
import {
  type DaBlobRef,
  encodeDaBlockManifest,
} from "@al-ft/midgard-core/da-messages";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  type DaBlobHaveSender,
  daGossipsubOptions,
  openDaBlobHaveSender,
  serveDaBlobById,
  serveDaManifestByHeader,
} from "@al-ft/midgard-da/blob-net";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { gossipsub } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { blake2b } from "@noble/hashes/blake2.js";
import { createLibp2p } from "libp2p";

import { Gate, type RunningMember } from "./committee-members.js";

/** A member a data peer dials: its peer and its running network. */
type DialedMember = Readonly<{
  seat: Pick<RunningMember["seat"], "peer">;
  member: Pick<RunningMember["member"], "network">;
}>;
import {
  FINGERPRINT,
  notify,
  topic,
  untilConnections,
} from "./member-network-waits.js";
import { hex, type Peer } from "./member-networks.js";

export type DataPeer = {
  readonly peer: Peer;
  /** `manifest-by-header` requests answered, per header hash. */
  readonly manifestRequests: Map<string, number>;
  /** `blob-by-id` requests answered, per blob id. */
  readonly blobRequests: Map<string, number>;
  /** Answers for the blobs `withhold` named wait while it is shut. */
  readonly withheld: Gate;
  /** Serves `blobs`, and a manifest of `header` over them; returns the
   * manifest's bytes. */
  holdBlock(header: Uint8Array, blobs: readonly Uint8Array[]): Buffer;
  /** Serves `refs` as the manifest of `header`, whatever it holds. */
  serveManifest(header: Uint8Array, refs: readonly DaBlobRef[]): Buffer;
  /** Serves `blobs` on `blob-by-id`. */
  holdBlobs(blobs: readonly Uint8Array[]): void;
  /** Answers for these blobs wait on `withheld`, which is shut. */
  withhold(blobs: readonly Uint8Array[]): void;
  /** Dials `member` and waits until the member's network has the
   * connection. */
  connect(member: DialedMember): Promise<void>;
  /** Announces the blobs' ids to `member`. */
  announce(member: RunningMember, blobs: readonly Uint8Array[]): void;
  stop(): Promise<void>;
};

export const refsOf = (blobs: readonly Uint8Array[]): DaBlobRef[] =>
  blobs.map((blob) => ({ blobId: daBlobId(blob), byteLength: blob.length }));

export const startDataPeer = async (peer: Peer): Promise<DataPeer> => {
  const node = await createLibp2p({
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
  // A member hangs up a connection whose gossip stream it lost; a peer
  // subscribed to nothing keeps none open.
  node.services.pubsub.subscribe(topic(DaBlobGossipTopic.attestations));
  const blobs = new Map<string, Uint8Array>();
  const manifests = new Map<string, Buffer>();
  const withholding = new Set<string>();
  const withheld = new Gate();
  const manifestRequests = new Map<string, number>();
  const blobRequests = new Map<string, number>();
  const count = (counts: Map<string, number>, key: string) => {
    counts.set(key, (counts.get(key) ?? 0) + 1);
    notify();
  };
  await serveDaBlobById(node, FINGERPRINT, async (blobId) => {
    count(blobRequests, hex(blobId));
    if (withholding.has(hex(blobId))) {
      await withheld.pass();
    }
    return blobs.get(hex(blobId));
  });
  await serveDaManifestByHeader(node, FINGERPRINT, (headerHash) => {
    count(manifestRequests, hex(headerHash));
    return Promise.resolve(manifests.get(hex(headerHash)));
  });
  const senders = new Map<string, DaBlobHaveSender>();

  const holdBlobs = (held: readonly Uint8Array[]) => {
    for (const blob of held) {
      blobs.set(hex(daBlobId(blob)), blob);
    }
  };
  const serveManifest = (header: Uint8Array, refs: readonly DaBlobRef[]) => {
    const bytes = encodeDaBlockManifest({
      deploymentFingerprint: Buffer.from(FINGERPRINT, "hex"),
      header,
      blobs: refs,
    });
    manifests.set(hex(blake2b(header, { dkLen: 28 })), bytes);
    return bytes;
  };
  return {
    peer,
    manifestRequests,
    blobRequests,
    withheld,
    holdBlock: (header, held) => {
      holdBlobs(held);
      return serveManifest(header, refsOf(held));
    },
    serveManifest,
    holdBlobs,
    withhold: (held) => {
      withheld.shut();
      for (const blob of held) {
        withholding.add(hex(daBlobId(blob)));
      }
    },
    connect: async ({ seat, member }) => {
      const connection = await node.dial(multiaddr(seat.peer.address));
      senders.set(
        seat.peer.peerId,
        openDaBlobHaveSender(connection, FINGERPRINT),
      );
      await untilConnections(member.network!.node, peer.peerId, 1);
    },
    announce: ({ seat }, announced) => {
      senders
        .get(seat.peer.peerId)!
        .announce(announced.map((blob) => daBlobId(blob)));
    },
    stop: async () => {
      withheld.open();
      await node.stop();
    },
  };
};
