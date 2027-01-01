import { randomBytes } from "node:crypto";

import {
  DA_REDIAL_DELAYS_MS,
  DaBlobGossipTopic,
} from "@al-ft/midgard-core/da-blob";
import {
  type DaBlockAttestation,
  decodeDaBlockAttestation,
} from "@al-ft/midgard-core/da-messages";
import {
  keepDaConnection,
  openDaBlobHaveSender,
} from "@al-ft/midgard-da/blob-net";
import { freeLoopbackPort } from "@al-ft/midgard-test-support/free-port";
import { streamClosed } from "@al-ft/midgard-test-support/libp2p-nodes";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { identify } from "@libp2p/identify";
import { peerIdFromString } from "@libp2p/peer-id";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p } from "libp2p";
import { describe, expect, it } from "vitest";

import {
  FINGERPRINT,
  notify,
  until,
  untilConnections,
  untilMeshed,
  untilSubscribed,
} from "./helpers/member-network-waits.js";
import {
  hex,
  memberNetworks,
  newBlob,
  newPeer,
  publishOffer,
  registryOf,
  serves,
  silent,
  type TestMember,
  type TestPeer,
} from "./helpers/member-networks.js";

const { startCommittee, startTestPeer } = memberNetworks();

const attestation = (): DaBlockAttestation => ({
  headerHash: randomBytes(28),
  signerIndex: 0,
  signature: randomBytes(64),
});

/** The attestations `peer` has heard. */
const attestationsHeard = (peer: TestPeer): DaBlockAttestation[] => {
  const heard: DaBlockAttestation[] = [];
  peer.node.services.pubsub.addEventListener("message", ({ detail }) => {
    heard.push(decodeDaBlockAttestation(detail.data));
    notify();
  });
  return heard;
};

/** Resolves once `member`'s gossip stream to `peer` is open: the member
 * sends its subscriptions on it, and publishes on it from then on. */
const untilHearsAttestations = async (member: TestMember, peer: TestPeer) => {
  await untilSubscribed(
    peer.node.services.pubsub,
    DaBlobGossipTopic.attestations,
    member.peer.peerId,
  );
  await untilSubscribed(
    member.network.node.services.pubsub,
    DaBlobGossipTopic.attestations,
    peer.peer.peerId,
  );
};

describe("connections", () => {
  it("redials from the lower signer index on its clock, and gossip and announcements flow again", async () => {
    const peers = [await newPeer(), await newPeer()];
    const producer = await newPeer();
    const [m0, m1] = await startCommittee(peers, registryOf(peers, [producer]));
    const blob = newBlob();
    const p = await startTestPeer(producer, serves([blob]));
    await p.connect(m1);
    const toM0 = peerIdFromString(m0.peer.peerId);
    const toM1 = peerIdFromString(m1.peer.peerId);

    await m1.network.node.hangUp(toM0);
    await until(() => m0.clock.pending().length > 0);
    expect(m0.clock.pending()).toEqual([DA_REDIAL_DELAYS_MS[0]]);
    // The higher index keeps no connection to the lower: it has no timer
    // set, so no time on its clock makes it dial.
    expect(m1.clock.pending()).toEqual([]);
    m1.clock.advance(60_000);

    m0.clock.advance(DA_REDIAL_DELAYS_MS[0]);
    await untilConnections(m0.network.node, m1.peer.peerId, 1);
    await untilConnections(m1.network.node, m0.peer.peerId, 1);
    expect(
      m0.network.node.getConnections(toM1).map((open) => open.direction),
    ).toEqual(["outbound"]);
    expect(
      m1.network.node.getConnections(toM0).map((open) => open.direction),
    ).toEqual(["inbound"]);

    // Gossip: the producer's offer reaches the first member through the
    // second. Announcements: the second member's copy reaches the first.
    await untilMeshed(
      m1.network.node.services.pubsub,
      DaBlobGossipTopic.blobOffers,
      [m0.peer.peerId],
    );
    await publishOffer(p, m1, [blob]);
    await until(() => m0.offers.length > 0);
    await p.announce(m1, [blob.id]);
    await until(() => m0.blobs.has(hex(blob.id)));
    expect(m0.blobs.get(hex(blob.id))!.equals(blob.bytes)).toBe(true);
    expect(p.requests).toHaveLength(1);
  });

  it("hangs up a peer's older connection when it opens another, and asks on the new one", async () => {
    const [member, producer] = [await newPeer(), await newPeer()];
    const [m0] = await startCommittee(
      [member],
      registryOf([member], [producer]),
    );
    const blob = newBlob();
    const p = await startTestPeer(producer, silent);
    await p.announce(m0, [blob.id]);
    m0.network.want(blob.id);
    await until(() => p.requests.length === 1);

    const second = await p.node.dial(multiaddr(m0.peer.address), {
      force: true,
    });
    await streamClosed(p.requests[0]);
    await untilConnections(m0.network.node, producer.peerId, 1);
    openDaBlobHaveSender(second, FINGERPRINT).announce([blob.id]);
    await until(() => p.requests.length === 2);
    expect(second.streams).toContain(p.requests[1]);
  });

  // Gossipsub keeps one stream to a peer, whatever the peer's connections.
  it("still sends a producer attestations after its DA preflight has come and gone", async () => {
    const [member, producer] = [await newPeer(), await newPeer()];
    const [m0] = await startCommittee(
      [member],
      registryOf([member], [producer]),
    );
    const p = await startTestPeer(producer, silent);
    const heard = attestationsHeard(p);
    const kept = keepDaConnection(
      p.node,
      [multiaddr(m0.peer.address)],
      () => undefined,
    );
    await untilHearsAttestations(m0, p);

    // The preflight has the producer's identity and no gossip.
    const preflight = await createLibp2p({
      privateKey: producer.privateKey,
      transports: [tcp()],
      connectionEncrypters: [noise()],
      streamMuxers: [yamux()],
      services: { identify: identify() },
    });
    const identified = new Promise((resolve) => {
      m0.network.node.addEventListener("peer:identify", resolve, {
        once: true,
      });
    });
    await preflight.dial(multiaddr(m0.peer.address));
    await identified;
    await preflight.stop();

    await untilHearsAttestations(m0, p);
    const sent = attestation();
    await m0.network.publishAttestation(sent);
    await until(() => heard.length > 0);
    expect(heard).toEqual([sent]);
    kept.stop();
  });

  it("sends attestations to a producer that is back before its lost connection has closed", async () => {
    const [member, producer] = [await newPeer(), await newPeer()];
    const [m0] = await startCommittee(
      [member],
      registryOf([member], [producer]),
    );
    const lost = await startTestPeer(producer, silent);
    await lost.connect(m0);

    const back = await startTestPeer(
      { ...producer, port: await freeLoopbackPort() },
      silent,
    );
    const heard = attestationsHeard(back);
    await back.node.dial(multiaddr(m0.peer.address));
    await untilConnections(m0.network.node, producer.peerId, 1);
    await untilHearsAttestations(m0, back);
    const sent = attestation();
    await m0.network.publishAttestation(sent);
    await until(() => heard.length > 0);
    expect(heard).toEqual([sent]);
  });
});
