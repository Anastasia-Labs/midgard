import { DaBlobGossipTopic } from "@al-ft/midgard-core/da-blob";
import {
  type DaBlockAttestation,
  type DaBlockManifest,
  encodeDaBlobOffer,
  encodeDaBlockAttestation,
  encodeDaBlockManifest,
  encodeDaBlockProposal,
} from "@al-ft/midgard-core/da-messages";
import { TopicValidatorResult } from "@libp2p/gossipsub";
import { describe, expect, it } from "vitest";

import {
  FINGERPRINT,
  topic,
  until,
  untilSubscribed,
} from "./helpers/member-network-waits.js";
import {
  memberNetworks,
  newBlob,
  newPeer,
  registryOf,
  serves,
  type TestMember,
  type TestPeer,
} from "./helpers/member-networks.js";

const { startCommittee, startTestPeer } = memberNetworks();

const fingerprint = Buffer.from(FINGERPRINT, "hex");
const blob = newBlob();
const refs = [{ blobId: blob.id, byteLength: blob.bytes.length }];
const offer = (byteLength: number): Buffer =>
  encodeDaBlobOffer({
    deploymentFingerprint: fingerprint,
    blobs: [{ blobId: blob.id, byteLength }],
  });
const manifest = (header: Buffer): Buffer =>
  encodeDaBlockProposal(
    encodeDaBlockManifest({
      deploymentFingerprint: fingerprint,
      header,
      blobs: refs,
    } satisfies DaBlockManifest),
    BigInt(header[0]!),
  );
// The window refuses a header that starts with 0xff.
const inManifestWindow = (time: bigint) => time !== 0xffn;
const attestationBy = (signerIndex: number): DaBlockAttestation => ({
  headerHash: Buffer.alloc(28, 7),
  signerIndex,
  signature: Buffer.alloc(64, signerIndex),
});
const attestation = (signerIndex: number): Buffer =>
  encodeDaBlockAttestation(attestationBy(signerIndex));

const verdictsOn = (member: TestMember, data: Uint8Array) =>
  member.verdicts
    .filter((seen) => Buffer.from(seen.data).equals(data))
    .map((seen) => seen.verdict);

/** Publishes once each side of `peer` and `member` knows the other's
 * subscriptions. */
const publish = async (
  peer: TestPeer,
  member: TestMember,
  name: DaBlobGossipTopic,
  data: Uint8Array,
) => {
  await peer.connect(member);
  const { pubsub } = peer.node.services;
  await untilSubscribed(pubsub, name, member.peer.peerId);
  await pubsub.publish(topic(name), data);
};

describe("member gossip", () => {
  it("delivers and relays only offers and manifests a producer publishes, manifests in the window, and attestations from their signer", async () => {
    const peers = [await newPeer(), await newPeer(), await newPeer()];
    const [producer, stranger] = [await newPeer(), await newPeer()];
    const members = await startCommittee(
      peers,
      registryOf(peers, [producer], [stranger]),
      inManifestWindow,
    );
    const [m0, m1, m2] = members;
    // Both reach the committee only through the first member.
    const p = await startTestPeer(producer, serves([blob]));
    const x = await startTestPeer(stranger, serves([blob]));
    await Promise.all([p.connect(m0), x.connect(m0)]);

    const strangerOffer = offer(1);
    const strangerManifest = manifest(Buffer.alloc(32, 1));
    const lateManifest = manifest(Buffer.alloc(32, 0xff));
    const junk = Buffer.from([0x80]);
    const refused = [strangerOffer, strangerManifest, lateManifest, junk];
    await publish(x, m0, DaBlobGossipTopic.blobOffers, strangerOffer);
    await publish(x, m0, DaBlobGossipTopic.blockManifests, strangerManifest);
    await publish(p, m0, DaBlobGossipTopic.blockManifests, lateManifest);
    await publish(p, m0, DaBlobGossipTopic.blobOffers, junk);
    await until(() => refused.every((data) => verdictsOn(m0, data).length > 0));
    for (const data of refused) {
      expect(verdictsOn(m0, data)).toEqual([TopicValidatorResult.Reject]);
    }

    const goodOffer = offer(blob.bytes.length);
    const goodManifest = manifest(Buffer.alloc(32, 2));
    await publish(p, m0, DaBlobGossipTopic.blobOffers, goodOffer);
    await publish(p, m0, DaBlobGossipTopic.blockManifests, goodManifest);
    await until(() =>
      members.every(
        (member) => member.offers.length > 0 && member.manifests.length > 0,
      ),
    );

    for (const member of members) {
      expect(member.offers.map(({ from }) => from)).toEqual([producer.peerId]);
      expect(
        member.manifests.map(({ manifest: delivered, from }) => [
          Buffer.from(delivered.header).equals(Buffer.alloc(32, 2)),
          from,
        ]),
      ).toEqual([[true, producer.peerId]]);
    }
    // The first member relayed nothing it refused: what it relays after
    // reaches the others on the same streams, so a refused message would
    // have been judged first.
    for (const member of [m1, m2]) {
      for (const data of refused) {
        expect(verdictsOn(member, data)).toEqual([]);
      }
      expect(verdictsOn(member, goodOffer)).toEqual([
        TopicValidatorResult.Accept,
      ]);
    }

    // The first member is signer 0: as signer 1 it is refused.
    await Promise.all(
      [m1, m2].map((member) =>
        untilSubscribed(
          m0.network.node.services.pubsub,
          DaBlobGossipTopic.attestations,
          member.peer.peerId,
        ),
      ),
    );
    await m0.network.publishAttestation(attestationBy(1));
    await until(() =>
      [m1, m2].every((member) => verdictsOn(member, attestation(1)).length > 0),
    );
    await m0.network.publishAttestation(attestationBy(0));
    await until(() =>
      [m1, m2].every((member) => member.attestations.length > 0),
    );
    for (const member of [m1, m2]) {
      expect(verdictsOn(member, attestation(1))).toEqual([
        TopicValidatorResult.Reject,
      ]);
      expect(
        member.attestations.map((delivered) =>
          Buffer.from(encodeDaBlockAttestation(delivered)),
        ),
      ).toEqual([attestation(0)]);
    }
  });
});
