import {
  generateKeyPairSync,
  type KeyObject,
  randomBytes,
  sign,
} from "node:crypto";

import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import {
  DA_SEAL_ATTEMPT_DEADLINE_MS,
  daBlobId,
  type DaEntry,
  daFirstHopPeerCount,
} from "@al-ft/midgard-core/da-blob";
import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import {
  decodeDaBlockAttestation,
  encodeDaBlockAttestation,
} from "@al-ft/midgard-core/da-messages";
import { describe, expect, it } from "vitest";

import { CommitteeDaBackend } from "../src/adapters/committee.js";
import {
  daBlobClientCommitProof,
  type DaBlobClientProof,
} from "../src/blob-client.js";
import { committeeAttestationMessage } from "../src/engine/committee-commitment.js";
import {
  block,
  type DaClientRig,
  daClientRig,
  DEPLOYMENT_IDENTITY,
  GEOMETRY,
  headerHashOf,
  hex,
  signerIndices,
  TOPICS,
  transaction,
} from "./helpers/da-client-rig.js";

const SIZE = 7;
const THRESHOLD = 5;
/** Members 0 to 3: the client dials members in signer order. */
const FIRST_HOP = daFirstHopPeerCount(SIZE, THRESHOLD);
const VERIFIER_SCRIPT_HASH = "cd".repeat(28);

const withdrawal: DaEntry = {
  kind: "withdrawal",
  key: Buffer.alloc(8, 1),
  value: Buffer.alloc(8, 2),
};

const rig = daClientRig();

/** The rig once its first-hop peers are ready and forward to the client
 * what the other members attest. */
const readyRig = async () => {
  const net = await rig.start({ size: SIZE, threshold: THRESHOLD });
  const firstHop = net.members.slice(0, FIRST_HOP);
  await net.untilReady(firstHop.map((member) => member.peerId));
  await net.untilMeshed(firstHop);
  expect(net.firstHop().map((member) => member.signerIndex)).toEqual([
    0, 1, 2, 3,
  ]);
  return net;
};

/** The attestations the client's node receives, from now on. */
const attestationsAt = (net: DaClientRig) => {
  const received: {
    readonly headerHash: string;
    readonly signerIndex: number;
    readonly data: Buffer;
  }[] = [];
  const watchers = new Set<() => void>();
  net.clientNode.services.pubsub.addEventListener("message", (event) => {
    if (event.detail.topic !== TOPICS.attestations) {
      return;
    }
    const attestation = decodeDaBlockAttestation(event.detail.data);
    received.push({
      headerHash: hex(attestation.headerHash),
      signerIndex: attestation.signerIndex,
      data: Buffer.from(event.detail.data),
    });
    for (const watcher of [...watchers]) {
      watcher();
    }
  });
  const until = (ready: () => boolean) =>
    new Promise<void>((resolve) => {
      const check = () => {
        if (ready()) {
          watchers.delete(check);
          resolve();
        }
      };
      watchers.add(check);
      check();
    });
  return { received, until };
};

describe("the DA client's seal", () => {
  it("seals blocks of several blobs at threshold, uploading each blob twice, with members it has no connection to signing", async () => {
    const net = await readyRig();
    // Six transactions of 400 kB close into three blobs of two before the
    // seal; the seal cuts one more for the unseen one and the entry.
    const early = Array.from({ length: 6 }, () => transaction(400_000));
    await net.client.accept(early);
    await net.client.mark();
    const four = block([...early, transaction(1_000)], [withdrawal]);
    const one = block([transaction(1_000)]);

    const sealedAt = performance.now();
    const timed = (sealing: Promise<DaBlobClientProof>) =>
      sealing.then((proof) => ({ proof, ms: performance.now() - sealedAt }));
    const [fourSealed, oneSealed] = await Promise.all([
      timed(net.client.seal(four)),
      timed(net.client.seal(one)),
    ]);
    console.info(
      `seal to threshold with no faults: ${fourSealed.ms.toFixed(0)} ms for 4 blobs, ${oneSealed.ms.toFixed(0)} ms for 1 blob`,
    );

    const fourBlobs = (await net.checkProof(fourSealed.proof)).blobs;
    const oneBlobs = (await net.checkProof(oneSealed.proof)).blobs;
    expect(fourBlobs).toHaveLength(4);
    expect(oneBlobs).toHaveLength(1);

    const blobs = [...fourBlobs, ...oneBlobs];
    await Promise.all(
      net.members.map((member) => member.untilHolds(blobs.map(daBlobId))),
    );
    await Promise.all(
      net.members.map((member) =>
        member.until(
          () =>
            member.signed(headerHashOf(four)) &&
            member.signed(headerHashOf(one)),
        ),
      ),
    );
    const uploaded = net.members.reduce(
      (sum, member) => sum + member.fetchedFrom(net.clientNode.peerId),
      0,
    );
    const data = blobs.reduce((sum, blob) => sum + blob.length, 0);
    expect(uploaded / data).toBe(2);
    expect(net.client.health()).toMatchObject({
      outstandingBlobs: 0,
      recoveryRounds: 0,
    });
    expect(net.clock.now).toBe(0);
  });

  it("makes the commit proof of a one-blob block that CommitteeDaBackend.publish makes", async () => {
    const net = await readyRig();
    const sealed = block([transaction(1_000)]);

    const proof = await net.client.seal(sealed);

    const [blob] = (await net.checkProof(proof)).blobs;
    const indices = signerIndices(proof.packedWitnesses);
    const backend = new CommitteeDaBackend({
      deploymentIdentity: DEPLOYMENT_IDENTITY,
      verifierScriptHash: VERIFIER_SCRIPT_HASH,
      responseGeometry: GEOMETRY,
      libp2p: {
        peers: indices.map((index) => ({ peerId: index.toString() })),
        submitPayload: (peer, request) =>
          Promise.resolve({
            accepted: true,
            signatureWitness: Buffer.concat([
              Buffer.of(Number(peer.peerId)),
              sign(
                null,
                committeeAttestationMessage(request.availabilityCommitment),
                net.keys[Number(peer.peerId)]!.privateKey,
              ),
            ]),
          }),
        fetchPayload: () => Promise.resolve(null),
      },
      l1Read: { readCommitContext: () => Promise.resolve(net.context) },
      verifyEmbeddedHeader: false,
    });
    const expected = await backend.publish({
      headerHash: proof.headerHash,
      payloadEnvelopeCbor: blob!,
    });

    const actual = daBlobClientCommitProof(proof, VERIFIER_SCRIPT_HASH);
    const layout = {
      refInputIndexOf: (ref: { readonly txHash: string }) =>
        ref.txHash === net.context.daParamsOutRef.txHash ? 0 : 1,
    };
    expect(actual.daCommitment.equals(expected.daCommitment)).toBe(true);
    expect(actual.encodeVerifierRedeemer(layout)).toBe(
      expected.encodeVerifierRedeemer(layout),
    );
    expect(actual.extraRefInputs).toEqual(expected.extraRefInputs);
    expect(actual.verifierScriptHash).toBe(expected.verifierScriptHash);
  });

  it("reaches threshold for a seal made as the client starts, with no time passing", async () => {
    const net = await rig.start({ size: SIZE, threshold: THRESHOLD });
    const [first, others] = [
      net.members.slice(0, FIRST_HOP),
      net.members.slice(FIRST_HOP),
    ];
    // The members past the first hop attest only once the first hop forwards
    // to the client: a message forwarded before a peer is meshed never
    // reaches it, which is gossipsub's timing, not the client's.
    for (const member of others) {
      member.hold("attest");
    }

    const sealing = net.client.seal(block([transaction(1_000)]));
    await net.untilMeshed(first);
    for (const member of others) {
      member.release("attest");
    }
    const proof = await sealing;

    await net.checkProof(proof);
    expect(net.clock.now).toBe(0);
    expect(net.client.health().recoveryRounds).toBe(0);
  });

  it("reaches threshold when two members never sign, from the three it has no connection to", async () => {
    const net = await readyRig();
    net.members[0]!.off("attest");
    net.members[1]!.off("attest");

    const proof = await net.client.seal(block([transaction(1_000)]));

    await net.checkProof(proof);
    expect(signerIndices(proof.packedWitnesses)).toEqual([2, 3, 4, 5, 6]);
  });

  it("rejects as retryable at the deadline when three never sign, keeps the row, and a reseal publishes the same manifest and cuts nothing", async () => {
    const net = await readyRig();
    const [late, never, nor] = net.members.slice(4);
    late!.hold("attest");
    never!.off("attest");
    nor!.off("attest");
    const sealed = block([transaction(1_000)]);
    const headerHash = headerHashOf(sealed);

    const first = net.client.seal(sealed);
    await Promise.all(
      net.members
        .slice(0, 4)
        .map((member) => member.until(() => member.signed(headerHash))),
    );
    net.clock.advance(DA_SEAL_ATTEMPT_DEADLINE_MS);
    await expect(first).rejects.toMatchObject({
      code: "quorum_not_reached",
      retryable: true,
    });
    expect(net.sealed.puts).toEqual([hex(headerHash)]);
    // Recovery rounds published the manifest again while the clock moved.
    const manifests = net.publishedOn(TOPICS.manifests);
    const offers = net.publishedOn(TOPICS.offers).length;

    const second = net.client.seal(sealed);
    await net.untilPublished(TOPICS.manifests, manifests.length + 1);
    const again = net.publishedOn(TOPICS.manifests)[manifests.length]!;
    expect(again.data.equals(manifests[0]!.data)).toBe(true);
    expect(again.pending).toEqual([]);
    expect(net.publishedOn(TOPICS.offers)).toHaveLength(offers);
    expect(net.sealed.puts).toHaveLength(1);

    late!.release("attest");
    const proof = await second;
    await net.checkProof(proof);
    expect(signerIndices(proof.packedWitnesses)).toEqual([0, 1, 2, 3, 4]);
  });

  it("does not count another header's attestation, an index outside the committee, a wrong signature or a signer twice", async () => {
    const net = await readyRig();
    const seen = attestationsAt(net);
    const [late, never, nor] = net.members.slice(4);
    late!.hold("attest");
    never!.off("attest");
    nor!.off("attest");
    const sealed = block([transaction(1_000)]);
    const headerHash = headerHashOf(sealed);
    let settled = false;
    const sealing = net.client.seal(sealed).finally(() => {
      settled = true;
    });
    await seen.until(() =>
      [0, 1, 2, 3].every((index) =>
        seen.received.some(
          (one) =>
            one.headerHash === hex(headerHash) && one.signerIndex === index,
        ),
      ),
    );

    const { commitment } = buildDaCommitmentV1({
      deploymentIdentity: DEPLOYMENT_IDENTITY,
      headerHash: hex(headerHash),
      blobs: await net.sealedBlobs(headerHash),
      geometry: GEOMETRY,
    });
    const attestation = (
      named: Uint8Array,
      signerIndex: number,
      key: KeyObject,
    ) =>
      encodeDaBlockAttestation({
        headerHash: named,
        signerIndex,
        signature: sign(null, committeeAttestationMessage(commitment), key),
      });
    const bad = [
      // Member 5's good signature for this block, naming another header.
      attestation(computeHash28(randomBytes(64)), 5, net.keys[5]!.privateKey),
      // An index past the last member.
      attestation(headerHash, SIZE, generateKeyPairSync("ed25519").privateKey),
      // Member 6's index with member 5's signature.
      attestation(headerHash, 6, net.keys[5]!.privateKey),
      // Member 0's attestation, which already counted.
      attestation(headerHash, 0, net.keys[0]!.privateKey),
    ];
    const count = (data: Buffer) =>
      seen.received.filter((one) => one.data.equals(data)).length;
    const before = bad.map(count);
    for (const data of bad) {
      await net.members[0]!.node.services.pubsub.publish(
        TOPICS.attestations,
        data,
      );
    }
    await seen.until(() => bad.every((data, at) => count(data) > before[at]!));
    expect(settled).toBe(false);

    late!.release("attest");
    const proof = await sealing;
    await net.checkProof(proof);
    expect(signerIndices(proof.packedWitnesses)).toEqual([0, 1, 2, 3, 4]);
  });

  it("refuses a second seal of a header in flight, and on stop rejects the seal and leaves no timer, connection or pubsub listener", async () => {
    const net = await readyRig();
    for (const member of net.members) {
      member.off("attest");
    }
    const pubsub = net.clientNode.services.pubsub;
    /** One event of each kind the client listens to: both listeners hear
     * them and do nothing with them. */
    const dispatch = () => {
      pubsub.safeDispatchEvent("message", {
        detail: { type: "unsigned", topic: "other", data: new Uint8Array() },
      });
      pubsub.safeDispatchEvent("subscription-change", {
        detail: { peerId: net.members[0]!.peerId, subscriptions: [] },
      });
    };
    const sealed = block([transaction(1_000)]);
    const sealing = net.client.seal(sealed);
    await net.untilPublished(TOPICS.manifests, 1);

    await expect(net.client.seal(sealed)).rejects.toMatchObject({
      code: "invalid_input",
    });
    const heard = net.heard();
    dispatch();
    expect(net.heard()).toBe(heard + 2);
    const aborted = expect(sealing).rejects.toMatchObject({ code: "aborted" });
    await net.client.stop();

    await aborted;
    expect(net.clock.pending()).toEqual([]);
    expect(net.clientNode.getConnections()).toEqual([]);
    dispatch();
    expect(net.heard()).toBe(heard + 2);
    await expect(net.client.seal(sealed)).rejects.toMatchObject({
      code: "aborted",
    });
  });
});
