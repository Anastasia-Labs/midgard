import { randomBytes } from "node:crypto";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { beforeAll, describe, expect, it, onTestFinished } from "vitest";

import { payloadWithEverySource } from "./helpers.da-blocks.transfers.js";
import { makePayloadFixture } from "./helpers.js";
import {
  finalize,
  headerAt,
  isWanted,
  landingBlockOf,
  type LandingChain,
  landingOf,
  nodeOf,
  randomLandingBlock,
  seatOn,
  startBackfillMember,
  testBlobsOf,
  untilHeld,
} from "./helpers/backfill-members.js";
import {
  blockOf,
  blockOverPayloadAt,
  reachable,
} from "./helpers/committee-members.js";
import { refsOf, startDataPeer } from "./helpers/data-peers.js";
import {
  countingSigner,
  expectGone,
  expectStored,
} from "./helpers/held-blocks.js";
import { until } from "./helpers/member-network-waits.js";
import { hex, newPeer, registryOf } from "./helpers/member-networks.js";
import { untilHeaderChecked } from "./helpers/member-steps.js";
import { startTestProducer } from "./helpers/test-producer.js";
import { openLandingChain } from "./l1-follower/landing-chain.js";

/** A member, a producer and data peers on real libp2p, each with a
 * database, take far longer than a unit test on a loaded machine. */
const TIMEOUT_MS = 120_000;

/** Small enough that the every-source payload spans several blobs. */
const ENTRIES_PER_BLOB = 3;

/** Above the landing chain's first prune boundary, so the member signs. */
const SIGNABLE_SLOT = 100_000n;

/** A member on `chain` with backfill, a producer, and `count` data peers
 * connected to it. */
const startOn = async (chain: LandingChain, count = 1) => {
  const memberPeer = await newPeer();
  const producerPeer = await newPeer();
  const dataPeers = await Promise.all(
    Array.from({ length: count }, () => newPeer()),
  );
  const registry = registryOf([memberPeer], [producerPeer], dataPeers);
  const data = await Promise.all(dataPeers.map(startDataPeer));
  const producer = await startTestProducer(producerPeer);
  onTestFinished(async () => {
    await producer.stop();
    await Promise.all(data.map((peer) => peer.stop()));
  });
  const seat = await seatOn(chain, memberPeer);
  // The headers backfill asks the network for a manifest of, as it asks.
  const asked: string[] = [];
  const member = await startBackfillMember(
    seat,
    registry,
    chain,
    {},
    {
      network: (network) => ({
        ...network,
        requestManifest: (peer, headerHash) => {
          asked.push(hex(headerHash));
          return network.requestManifest(peer, headerHash);
        },
      }),
    },
  );
  for (const peer of data) {
    await peer.connect(member);
  }
  return { seat, registry, member, data, producer, asked };
};

beforeAll(async () => {
  await ledgerEd25519SignatureReady();
});

describe("backfill", () => {
  it(
    "holds a block that landed while the member was down, from a peer that has it",
    async () => {
      const chain = await openLandingChain();
      const block = randomLandingBlock(1, 3);
      await chain.forward([nodeOf(block)]);
      const { member, data } = await startOn(chain);
      const [peer] = data;
      peer!.holdBlock(block.headerBytes, block.blobs);

      await member.tick();

      await untilHeld(member, block);
      expect(peer!.manifestRequests.get(hex(block.headerHash))).toBe(1);
      expectStored(member.seat.root, testBlobsOf(block.blobs));
    },
    TIMEOUT_MS,
  );

  it(
    "holds a block that landed while the member was too slow, from the blobs it has in pending/ and the rest",
    async () => {
      const chain = await openLandingChain();
      const { member, data, producer } = await startOn(chain);
      const [peer] = data;
      const block = await blockOverPayloadAt(
        await payloadWithEverySource(),
        ENTRIES_PER_BLOB,
        SIGNABLE_SLOT,
      );
      expect(block.blobs.length).toBeGreaterThan(2);
      const [first, ...rest] = block.blobs;
      // The producer serves one blob of the block, and has none of the rest.
      await producer.connect([reachable(member)]);
      producer.hold([first!]);
      producer.announce([reachable(member)], block.blobs);
      await producer.manifest(block.header, block.blobs);
      await until(
        () =>
          member.blobs.written.has(hex(daBlobId(first!))) &&
          rest.every((blob) => producer.served.has(hex(daBlobId(blob)))),
      );

      const landed = landingOf(block);
      await chain.forward([nodeOf(landed)]);
      peer!.holdBlock(block.header, block.blobs);
      await member.tick();
      await until(
        () => peer!.manifestRequests.get(hex(landed.headerHash)) === 1,
      );
      // A peer that holds the block announces its blobs, as a member does
      // when it writes them.
      peer!.announce(member, rest);

      await untilHeld(member, landed);
      expect(producer.served.get(hex(daBlobId(first!)))).toBe(1);
      expect(peer!.blobRequests.has(hex(daBlobId(first!)))).toBe(false);
      for (const blob of rest) {
        expect(peer!.blobRequests.get(hex(daBlobId(blob)))).toBe(1);
      }
    },
    TIMEOUT_MS,
  );

  it(
    "holds a block it was fetching when it stopped, once it starts again",
    async () => {
      const chain = await openLandingChain();
      const block = randomLandingBlock(1, 4);
      await chain.forward([nodeOf(block)]);
      const { seat, registry, member, data } = await startOn(chain);
      const [peer] = data;
      peer!.holdBlock(block.headerBytes, block.blobs);
      const [arrives, ...withheld] = block.blobs;
      peer!.withhold(withheld);
      await member.tick();
      await until(
        () =>
          member.blobs.written.has(hex(daBlobId(arrives!))) &&
          withheld.every((blob) => peer!.blobRequests.has(hex(daBlobId(blob)))),
      );

      await member.stop();
      peer!.withheld.open();
      const restarted = await startBackfillMember(seat, registry, chain);
      await peer!.connect(restarted);
      await restarted.tick();

      await untilHeld(restarted, block);
    },
    TIMEOUT_MS,
  );

  it(
    "holds a block the member refused that landed anyway",
    async () => {
      const chain = await openLandingChain();
      const { member, data, producer } = await startOn(chain);
      const [peer] = data;
      // The header of one payload over the blobs of another: the per-header
      // check refuses it.
      const header = await blockOverPayloadAt(
        await payloadWithEverySource(),
        ENTRIES_PER_BLOB,
        SIGNABLE_SLOT,
      );
      const blobs = await blockOverPayloadAt(
        (await makePayloadFixture(2)).payload,
        ENTRIES_PER_BLOB,
        SIGNABLE_SLOT,
      );
      const refused = blockOf(header.header, blobs.blobs);
      await producer.connect([reachable(member)]);
      producer.hold(refused.blobs);
      producer.announce([reachable(member)], refused.blobs);
      await producer.manifest(refused.header, refused.blobs);
      await untilHeaderChecked(member, 0);
      expect(member.member.rejections.count).toBe(1);

      const landed = landingOf(refused);
      await chain.forward([nodeOf(landed)]);
      peer!.holdBlock(refused.header, refused.blobs);
      await member.tick();

      await untilHeld(member, landed);
      expect((await member.held.lookup(landed.headerHash))?.signature).toBe(
        null,
      );
    },
    TIMEOUT_MS,
  );

  it(
    "replaces a block the member signed under another commitment once the landed row is final, and deletes the files only that block named",
    async () => {
      const chain = await openLandingChain();
      const { member, data, asked } = await startOn(chain);
      const [peer] = data;
      const header = headerAt(Number(SIGNABLE_SLOT));
      const shared = randomBytes(2_048);
      const signed = landingBlockOf(header, [randomBytes(2_048), shared]);
      const landed = landingBlockOf(header, [randomBytes(2_048), shared]);
      for (const blob of signed.blobs) {
        await member.blobs.writePending(daBlobId(blob), blob);
      }
      expect(
        (
          await member.held.hold(
            {
              headerHash: signed.headerHash,
              header: signed.headerBytes,
              commitment: signed.commitment,
              blockSlot: SIGNABLE_SLOT,
              blobs: refsOf(signed.blobs),
            },
            countingSigner().proof,
          )
        ).kind,
      ).toBe("held");
      await chain.forward([nodeOf(landed)]);
      peer!.holdBlock(landed.headerBytes, landed.blobs);

      // Not final: the signed block stands, and no manifest is asked for.
      await member.tick();
      expect(isWanted(member, landed)).toBe(true);
      expect(asked).toEqual([]);
      expect(
        (await member.held.lookup(landed.headerHash))?.commitment.equals(
          signed.commitment,
        ),
      ).toBe(true);

      await finalize(chain);
      await member.tick();

      await untilHeld(member, landed);
      expectGone(member.seat.root, testBlobsOf([signed.blobs[0]!]));
      expectStored(member.seat.root, testBlobsOf(landed.blobs));
    },
    TIMEOUT_MS,
  );
});
