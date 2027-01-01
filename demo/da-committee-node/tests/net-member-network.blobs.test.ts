import {
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  DA_READER_REQUEST_LIMIT_MS,
  DA_SUSPECT_AFTER_MS,
} from "@al-ft/midgard-core/da-blob";
import { serveDaManifestByHeader } from "@al-ft/midgard-da/blob-net";
import { streamClosed } from "@al-ft/midgard-test-support/libp2p-nodes";
import { describe, expect, it } from "vitest";

import {
  FINGERPRINT,
  notify,
  until,
  untilCaughtUp,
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

/** Three members, a producer and one peer with no role. */
const committee = async () => {
  const members = [await newPeer(), await newPeer(), await newPeer()];
  const [producer, other] = [await newPeer(), await newPeer()];
  return {
    members: await startCommittee(
      members,
      registryOf(members, [producer], [other]),
    ),
    producer,
    other,
  };
};

describe("blob requests between members", () => {
  it("brings a blob the producer announces to one member to every member", async () => {
    const { members, producer } = await committee();
    const [m0] = members;
    const blob = newBlob();
    const p = await startTestPeer(producer, serves([blob]));

    await publishOffer(p, m0, [blob]);
    await p.announce(m0, [blob.id]);
    await until(() =>
      members.every((member) => member.blobs.has(hex(blob.id))),
    );

    for (const member of members) {
      expect(member.blobs.get(hex(blob.id))!.equals(blob.bytes)).toBe(true);
      expect(member.offers.map(({ from }) => from)).toEqual([producer.peerId]);
    }
    // Only the first member asked the producer; the others asked members.
    expect(p.requests).toHaveLength(1);
  });

  it("asks elsewhere one 5 s step after a peer that never answers was asked", async () => {
    const { members, producer, other } = await committee();
    const [m0, m1, m2] = members;
    const blob = newBlob();
    const s = await startTestPeer(other, silent);
    await s.announce(m0, [blob.id]);
    const p = await startTestPeer(producer, serves([blob]));

    await publishOffer(p, m1, [blob]);
    await until(() => s.requests.length === 1);
    expect(m0.clock.pending()).toEqual([DA_SUSPECT_AFTER_MS]);
    await p.announce(m1, [blob.id]);
    await until(() => m2.blobs.has(hex(blob.id)));
    // Both other members have told the first that they hold the blob: only
    // time passing can make it ask one of them.
    for (const member of [m1, m2]) {
      await untilCaughtUp(member.network.node, m0.peer.peerId);
    }
    expect(m0.arrivals).toEqual([]);

    m0.clock.advance(DA_SUSPECT_AFTER_MS);
    await until(() => m0.blobs.has(hex(blob.id)));
    expect(m0.arrivals).toEqual([
      { blob: hex(blob.id), at: DA_SUSPECT_AFTER_MS },
    ]);
    expect(s.requests).toHaveLength(1);
  });

  it("releases a manifest request place when the peer stays silent", async () => {
    const {
      members: [member],
      other,
    } = await committee();
    const peer = await startTestPeer(other, silent);
    let serving = 0;
    await serveDaManifestByHeader(peer.node, FINGERPRINT, () => {
      serving += 1;
      notify();
      return silent();
    });
    await peer.connect(member);
    const ask = () =>
      member.network.requestManifest(other.peerId, Buffer.alloc(28));
    const pending = Array.from({ length: DA_PEER_MAX_REQUESTS_IN_FLIGHT }, ask);
    await until(() => serving === pending.length);
    expect(ask()).toBeUndefined();
    expect(member.clock.pending()).toContain(DA_READER_REQUEST_LIMIT_MS);
    member.clock.advance(DA_READER_REQUEST_LIMIT_MS);
    await expect(Promise.all(pending)).resolves.toEqual(
      pending.map(() => ({ status: "error" })),
    );
    expect(ask()).toBeDefined();
  });

  it("never again asks a peer that served wrong bytes for a blob, and the blob still arrives", async () => {
    const { members, producer, other } = await committee();
    const [m0, m1] = members;
    const [blob, decoy] = [newBlob(), newBlob()];
    const asked: string[] = [];
    // The liar answers every request with the decoy's bytes.
    const l = await startTestPeer(other, (blobId) => {
      asked.push(hex(blobId));
      return Promise.resolve(decoy.bytes);
    });
    await l.announce(m0, [blob.id]);
    const p = await startTestPeer(producer, serves([blob, decoy]));

    await publishOffer(p, m1, [blob, decoy]);
    await until(() => l.requests.length === 1);
    // The member has handled the wrong bytes before the liar says the blob
    // again.
    await streamClosed(l.requests[0]);
    await untilCaughtUp(l.node, m0.peer.peerId);
    // Said again in one message with the decoy, which the liar does hold:
    // once the decoy arrives, the member has heard the blob again too.
    await l.announce(m0, [blob.id, decoy.id]);
    await until(() => m0.blobs.has(hex(decoy.id)));
    await p.announce(m1, [blob.id]);
    await until(() => m0.blobs.has(hex(blob.id)));

    expect(asked).toEqual([hex(blob.id), hex(decoy.id)]);
    expect(m0.blobs.get(hex(blob.id))!.equals(blob.bytes)).toBe(true);
  });

  it("repeats a slow peer's request elsewhere without aborting it, and keeps the first whole copy", async () => {
    const { members, producer, other } = await committee();
    const [m0, m1] = members;
    const blob = newBlob();
    const w = await startTestPeer(other, silent);
    await w.announce(m0, [blob.id]);
    const p = await startTestPeer(producer, serves([blob]));

    await publishOffer(p, m1, [blob]);
    await until(() => w.requests.length === 1);
    m0.clock.advance(DA_SUSPECT_AFTER_MS);
    m0.clock.advance(60_000);
    // A round trip of the slow peer's own on the same connection: had the
    // member reset the request, the reset would have arrived first.
    await untilCaughtUp(w.node, m0.peer.peerId);
    expect(w.requests[0].status).toBe("open");

    await p.announce(m1, [blob.id]);
    await until(() => m0.blobs.has(hex(blob.id)));
    // The copy from the other member came first: the slow request ends.
    await streamClosed(w.requests[0]);
    expect(m0.arrivals).toEqual([
      { blob: hex(blob.id), at: DA_SUSPECT_AFTER_MS + 60_000 },
    ]);
    expect(w.requests).toHaveLength(1);
  });
});
