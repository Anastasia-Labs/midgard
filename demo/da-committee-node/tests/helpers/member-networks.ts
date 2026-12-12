// Real libp2p members on loopback, and test producers and faulty peers built
// from the shared protocol functions.
import { randomBytes } from "node:crypto";

import {
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  DaBlobGossipTopic,
  daBlobId,
  DaBlobProtocol,
  daBlobProtocolId,
} from "@al-ft/midgard-core/da-blob";
import { identityFromSeedHex } from "@al-ft/midgard-core/da-libp2p-identity";
import {
  type DaBlobOffer,
  DaBlobProtocolFrames,
  type DaBlockAttestation,
  type DaBlockManifest,
  decodeDaBlobByIdRequest,
  encodeDaBlobByIdResponse,
  encodeDaBlobOffer,
} from "@al-ft/midgard-core/da-messages";
import {
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  type DaBlobHaveSender,
  daGossipsubOptions,
  openDaBlobHaveSender,
  serveDaBlobHave,
} from "@al-ft/midgard-da/blob-net";
import { freeLoopbackPort } from "@al-ft/midgard-test-support/free-port";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import {
  type GossipSub,
  gossipsub,
  type TopicValidatorResult,
} from "@libp2p/gossipsub";
import { type Identify, identify } from "@libp2p/identify";
import type { PrivateKey, Stream } from "@libp2p/interface";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p, type Libp2p } from "libp2p";
import { afterEach } from "vitest";

import { DaPeerRegistry } from "../../src/da/libp2p/DaPeerRegistry.js";
import {
  type MemberNetwork,
  startMemberNetwork,
} from "../../src/net/member-network.js";
import {
  FINGERPRINT,
  handClock,
  notify,
  topic,
  untilMeshed,
  untilSubscribed,
} from "./member-network-waits.js";

export type Peer = {
  readonly peerId: string;
  readonly privateKey: PrivateKey;
  readonly port: number;
  readonly address: string;
};

let nextSeed = 1;

export const newPeer = async (): Promise<Peer> => {
  const identity = await identityFromSeedHex(
    (nextSeed++).toString(16).padStart(64, "0"),
  );
  const port = await freeLoopbackPort();
  return {
    peerId: identity.peerId,
    privateKey: identity.privateKey,
    port,
    address: `/ip4/127.0.0.1/tcp/${port.toString()}/p2p/${identity.peerId}`,
  };
};

/** Members get signer indexes in order; `others` have no role. */
export const registryOf = (
  members: readonly Peer[],
  producers: readonly Peer[] = [],
  others: readonly Peer[] = [],
): DaPeerRegistry =>
  new DaPeerRegistry([
    ...members.map((peer, signerIndex) => ({
      peerId: peer.peerId,
      signerIndex,
      roles: ["committee" as const],
      multiaddrs: [peer.address],
      bootstrap: false,
    })),
    ...[...producers, ...others].map((peer) => ({
      peerId: peer.peerId,
      roles: producers.includes(peer) ? ["producer" as const] : [],
      multiaddrs: [peer.address],
      bootstrap: false,
    })),
  ]);

export const newBlob = (): { readonly id: Buffer; readonly bytes: Buffer } => {
  const bytes = randomBytes(4_096);
  return { id: daBlobId(bytes), bytes };
};

/** A member as the rest of the node would drive it: every offered blob it
 * lacks is wanted, and every whole copy is written and checked at once. */
export type TestMember = {
  readonly peer: Peer;
  readonly network: MemberNetwork;
  readonly clock: ReturnType<typeof handClock>;
  readonly blobs: Map<string, Buffer>;
  /** Each copy handed over, with the member's clock at that moment. */
  readonly arrivals: { readonly blob: string; readonly at: number }[];
  readonly offers: { readonly offer: DaBlobOffer; readonly from: string }[];
  readonly manifests: {
    readonly manifest: DaBlockManifest;
    readonly from: string;
  }[];
  readonly attestations: DaBlockAttestation[];
  /** Each verdict of this member's topic validators. */
  readonly verdicts: {
    readonly topic: string;
    readonly data: Uint8Array;
    readonly verdict: TopicValidatorResult;
  }[];
};

export type TestPeer = {
  readonly peer: Peer;
  readonly node: Libp2p<{ identify: Identify; pubsub: GossipSub }>;
  /** The `blob-by-id` streams opened to it. */
  readonly requests: Stream[];
  /** The ids of each `blob-have` frame sent to it. */
  readonly haves: Buffer[][];
  /** Dials `member` once, and resolves once its own gossip stream to the
   * member is open: gossipsub drops what it publishes before that. */
  connect(member: TestMember): Promise<void>;
  /** Sends ids on its one `blob-have` stream to `member`. */
  announce(member: TestMember, blobIds: readonly Uint8Array[]): Promise<void>;
};

export const hex = (bytes: Uint8Array): string =>
  Buffer.from(bytes).toString("hex");

type Blob = ReturnType<typeof newBlob>;

/** A `blob-by-id` answer with the bytes of the given blobs. */
export const serves =
  (blobs: readonly Blob[]) =>
  (blobId: Buffer): Promise<Uint8Array | undefined> =>
    Promise.resolve(blobs.find((blob) => blob.id.equals(blobId))?.bytes);

/** A `blob-by-id` answer that never comes. */
export const silent = (): Promise<Uint8Array | undefined> =>
  new Promise(() => undefined);

/** Connects `producer` to `member` and publishes an offer of `blobs` once
 * the producer knows the member's subscription. */
export const publishOffer = async (
  producer: TestPeer,
  member: TestMember,
  blobs: readonly Blob[],
): Promise<void> => {
  await producer.connect(member);
  const { pubsub } = producer.node.services;
  await untilSubscribed(
    pubsub,
    DaBlobGossipTopic.blobOffers,
    member.peer.peerId,
  );
  await pubsub.publish(
    topic(DaBlobGossipTopic.blobOffers),
    encodeDaBlobOffer({
      deploymentFingerprint: Buffer.from(FINGERPRINT, "hex"),
      blobs: blobs.map((blob) => ({
        blobId: blob.id,
        byteLength: blob.bytes.length,
      })),
    }),
  );
};

/** Starts members and test peers, and stops them all after each test. */
export const memberNetworks = () => {
  let stops: (() => unknown)[] = [];
  afterEach(async () => {
    const stopping = stops;
    stops = [];
    await Promise.all(stopping.map((stop) => stop()));
  });

  const startMember = async (
    peer: Peer,
    registry: DaPeerRegistry,
    inManifestWindow: (header: Uint8Array) => boolean = () => true,
  ): Promise<TestMember> => {
    const clock = handClock();
    const blobs = new Map<string, Buffer>();
    const seen: Omit<TestMember, "peer" | "network" | "clock" | "blobs"> = {
      arrivals: [],
      offers: [],
      manifests: [],
      attestations: [],
      verdicts: [],
    };
    const wantAll = (refs: DaBlobOffer["blobs"]) => {
      for (const ref of refs) {
        if (!blobs.has(hex(ref.blobId))) {
          network.want(ref.blobId);
        }
      }
    };
    // No message or blob arrives before the network has started.
    const network: MemberNetwork = await startMemberNetwork({
      privateKey: peer.privateKey,
      registry,
      deploymentFingerprint: FINGERPRINT,
      listenMultiaddrs: [`/ip4/127.0.0.1/tcp/${peer.port.toString()}`],
      announceMultiaddrs: [peer.address],
      inManifestWindow,
      heldBlobIds: () => [...blobs.keys()].map((id) => Buffer.from(id, "hex")),
      readBlob: (blobId) => Promise.resolve(blobs.get(hex(blobId))),
      readManifest: () => Promise.resolve(undefined),
      onOffer: (offer, from) => {
        seen.offers.push({ offer, from });
        wantAll(offer.blobs);
        notify();
      },
      onManifest: (manifest, _bytes, from) => {
        seen.manifests.push({ manifest, from });
        wantAll(manifest.blobs);
        notify();
      },
      onAttestation: (attestation) => {
        seen.attestations.push(attestation);
        notify();
      },
      onBlob: (blobId, blob) => {
        blobs.set(hex(blobId), blob);
        seen.arrivals.push({ blob: hex(blobId), at: clock.now() });
        network.written(blobId);
        network.checked(blobId);
        notify();
      },
      clock: clock.clock,
    });
    stops.push(() => network.stop());
    const { pubsub } = network.node.services;
    for (const name of Object.values(DaBlobGossipTopic)) {
      const validate = pubsub.topicValidators.get(topic(name))!;
      pubsub.topicValidators.set(topic(name), async (relay, message) => {
        const verdict = await validate(relay, message);
        seen.verdicts.push({ topic: topic(name), data: message.data, verdict });
        notify();
        return verdict;
      });
    }
    return { peer, network, clock, blobs, ...seen };
  };

  /** Starts the members highest signer index first, so that each one's
   * dials find the others listening, and waits until every member is in
   * every other's mesh for offers and manifests. */
  const startCommittee = async (
    members: readonly Peer[],
    registry: DaPeerRegistry,
    inManifestWindow?: (header: Uint8Array) => boolean,
  ): Promise<TestMember[]> => {
    const started: TestMember[] = [];
    for (const peer of [...members].reverse()) {
      started.unshift(await startMember(peer, registry, inManifestWindow));
    }
    await Promise.all(
      started.flatMap((member) =>
        [DaBlobGossipTopic.blobOffers, DaBlobGossipTopic.blockManifests].map(
          (name) =>
            untilMeshed(
              member.network.node.services.pubsub,
              name,
              started
                .filter((other) => other !== member)
                .map((other) => other.peer.peerId),
            ),
        ),
      ),
    );
    return started;
  };

  /** A peer that serves `blob-by-id` with `respond` and announces on
   * `blob-have`; with the producer role it publishes offers. */
  const startTestPeer = async (
    peer: Peer,
    respond: (blobId: Buffer) => Promise<Uint8Array | undefined>,
  ): Promise<TestPeer> => {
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
    stops.push(() => node.stop());
    const requests: Stream[] = [];
    await node.handle(
      daBlobProtocolId(FINGERPRINT, DaBlobProtocol.blobById),
      async (stream) => {
        requests.push(stream);
        notify();
        const blobId = decodeDaBlobByIdRequest(
          await readSingleDaStreamFrame(
            stream,
            DaBlobProtocolFrames.blobByIdRequest,
          ),
        );
        const blob = await respond(blobId);
        await writeDaStreamFrame(
          stream,
          encodeDaBlobByIdResponse(
            blob === undefined
              ? { status: "not_found" }
              : { status: "found", value: blob },
          ),
          { ...DaBlobProtocolFrames.blobByIdResponse, close: true },
        );
      },
      { maxInboundStreams: DA_PEER_MAX_REQUESTS_IN_FLIGHT },
    );
    const haves: Buffer[][] = [];
    await serveDaBlobHave(node, FINGERPRINT, (_member, blobIds) => {
      haves.push(blobIds);
      notify();
    });
    // A peer that subscribes to nothing sends nothing on its gossip stream,
    // so a member could not show that the stream is open.
    node.services.pubsub.subscribe(topic(DaBlobGossipTopic.attestations));
    const senders = new Map<string, DaBlobHaveSender>();
    const connect = async (member: TestMember) => {
      if (!senders.has(member.peer.peerId)) {
        const connection = await node.dial(multiaddr(member.peer.address));
        senders.set(
          member.peer.peerId,
          openDaBlobHaveSender(connection, FINGERPRINT),
        );
      }
      await untilSubscribed(
        member.network.node.services.pubsub,
        DaBlobGossipTopic.attestations,
        peer.peerId,
      );
    };
    return {
      peer,
      node,
      requests,
      haves,
      connect,
      announce: async (member, blobIds) => {
        await connect(member);
        senders.get(member.peer.peerId)!.announce(blobIds);
      },
    };
  };

  return { startMember, startCommittee, startTestPeer };
};
