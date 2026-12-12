import {
  DA_REDIAL_DELAYS_MS,
  DaBlobGossipTopic,
} from "@al-ft/midgard-core/da-blob";
import { openDaBlobHaveSender } from "@al-ft/midgard-da/blob-net";
import { peerIdFromString } from "@libp2p/peer-id";
import { multiaddr } from "@multiformats/multiaddr";
import { describe, expect, it } from "vitest";

import {
  FINGERPRINT,
  until,
  untilClosed,
  untilConnections,
  untilMeshed,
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
} from "./helpers/member-networks.js";

const { startCommittee, startTestPeer } = memberNetworks();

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

  it("uses a second connection from a peer as soon as it opens", async () => {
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
    // The first connection stays open, but the request on it ends.
    await untilClosed(p.requests[0]);
    openDaBlobHaveSender(second, FINGERPRINT).announce([blob.id]);
    await until(() => p.requests.length === 2);
    expect(second.streams).toContain(p.requests[1]);
  });

  it("keeps what a peer announced on its newest connection when an older one closes", async () => {
    const [member, producer] = [await newPeer(), await newPeer()];
    const [m0] = await startCommittee(
      [member],
      registryOf([member], [producer]),
    );
    const [wanted, later] = [newBlob(), newBlob()];
    const p = await startTestPeer(producer, serves([wanted, later]));
    await p.connect(m0);
    const [first] = p.node.getConnections(peerIdFromString(m0.peer.peerId));
    const second = await p.node.dial(multiaddr(m0.peer.address), {
      force: true,
    });
    await untilConnections(m0.network.node, producer.peerId, 2);
    m0.network.want(wanted.id);
    // One frame carries both ids, so once the member has the blob it wants,
    // it has taken in the other as well.
    openDaBlobHaveSender(second, FINGERPRINT).announce([wanted.id, later.id]);
    await until(() => m0.blobs.has(hex(wanted.id)));

    // The peer announces nothing when its older connection closes.
    await first.close();
    await untilConnections(m0.network.node, producer.peerId, 1);
    m0.network.want(later.id);
    await until(() => m0.blobs.has(hex(later.id)));
    expect(p.requests).toHaveLength(2);
  });

  it("falls back to an older open connection when the newest closes, and announces again on it", async () => {
    const [member, relay, producer] = [
      await newPeer(),
      await newPeer(),
      await newPeer(),
    ];
    const [m0] = await startCommittee(
      [member],
      registryOf([relay, member], [producer]),
    );
    const held = newBlob();
    m0.blobs.set(hex(held.id), held.bytes);
    const source = await startTestPeer(producer, serves([]));
    await source.connect(m0);
    const p = await startTestPeer(relay, serves([]));
    await p.connect(m0);
    const second = await p.node.dial(multiaddr(m0.peer.address), {
      force: true,
    });
    // The member tells the peer what it holds on each connection it uses.
    await until(() => p.haves.length === 2);

    // It falls back to the first, and tells the peer again on it.
    await second.close();
    await until(() => p.haves.length === 3);
    // A producer supplies blobs but has no inbound announcement protocol.
    expect(source.haves).toEqual([]);
  });
});
