import { randomBytes } from "node:crypto";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  DA_BLOB_MAX_BYTES,
  DA_BLOCK_MAX_BYTES,
  DA_HOLD_BACK_BLOBS,
  daBlobId,
} from "@al-ft/midgard-core/da-blob";
import * as SDK from "@al-ft/midgard-sdk/core";
import { beforeAll, describe, expect, it, onTestFinished } from "vitest";

import {
  headerAt,
  type LandingChain,
  nodeOf,
  randomLandingBlock,
  seatOn,
  startBackfillMember,
  testBlobsOf,
  untilHeld,
} from "./helpers/backfill-members.js";
import { reachable } from "./helpers/committee-members.js";
import { startDataPeer } from "./helpers/data-peers.js";
import { expectGone } from "./helpers/held-blocks.js";
import { until } from "./helpers/member-network-waits.js";
import { hex, newPeer, registryOf } from "./helpers/member-networks.js";
import { untilStepsRan } from "./helpers/member-steps.js";
import { startTestProducer } from "./helpers/test-producer.js";
import { openLandingChain } from "./l1-follower/landing-chain.js";

/** A member and its peers on real libp2p, each with a database, take far
 * longer than a unit test on a loaded machine. */
const TIMEOUT_MS = 120_000;

/** A member on `chain` with backfill, a producer, and `count` data peers
 * connected to it in the order backfill asks them. */
const startOn = async (
  chain: LandingChain,
  count: number,
  seen?: Parameters<typeof startBackfillMember>[4],
) => {
  const memberPeer = await newPeer();
  const producerPeer = await newPeer();
  const dataPeers = (
    await Promise.all(Array.from({ length: count }, () => newPeer()))
  ).sort((left, right) => (left.peerId < right.peerId ? -1 : 1));
  const registry = registryOf([memberPeer], [producerPeer], dataPeers);
  const data = await Promise.all(dataPeers.map(startDataPeer));
  const producer = await startTestProducer(producerPeer);
  onTestFinished(async () => {
    await producer.stop();
    await Promise.all(data.map((peer) => peer.stop()));
  });
  const member = await startBackfillMember(
    await seatOn(chain, memberPeer),
    registry,
    chain,
    {},
    seen,
  );
  for (const peer of data) {
    await peer.connect(member);
  }
  return { member, data, producer };
};

beforeAll(async () => {
  await ledgerEd25519SignatureReady();
});

describe("backfill", () => {
  it(
    "takes one fetch from a peer whose manifest does not commit to what landed, takes the next peer's on the next step, and deletes the first one's files",
    async () => {
      const chain = await openLandingChain();
      const block = randomLandingBlock(1, 2);
      await chain.forward([nodeOf(block)]);
      const { member, data } = await startOn(chain, 2);
      const [liar, honest] = data;
      const lie = [randomBytes(4_096), randomBytes(4_096)];
      liar!.holdBlock(block.headerBytes, lie);
      honest!.holdBlock(block.headerBytes, block.blobs);
      const headerHash = hex(block.headerHash);

      await member.tick();
      // The commitment over the lying blobs is built from their files.
      await until(() =>
        lie.every((blob) => member.blobs.found.has(hex(daBlobId(blob)))),
      );
      await untilStepsRan(member.member);
      expect(liar!.manifestRequests.get(headerHash)).toBe(1);
      expect(honest!.manifestRequests.size).toBe(0);

      await member.tick();

      await untilHeld(member, block);
      expect(honest!.manifestRequests.get(headerHash)).toBe(1);
      expect(liar!.manifestRequests.get(headerHash)).toBe(1);
      for (const blob of lie) {
        expect(liar!.blobRequests.get(hex(daBlobId(blob)))).toBe(1);
      }
      await until(() =>
        lie.every((blob) => member.held.unheld.includes(hex(daBlobId(blob)))),
      );
      expectGone(member.seat.root, testBlobsOf(lie));
    },
    TIMEOUT_MS,
  );

  it(
    "holds a one-blob block and a 64 MiB block through the same steps, with one block's files in memory and at most 32 blobs in hand",
    async () => {
      const chain = await openLandingChain();
      const small = randomLandingBlock(1);
      const large = randomLandingBlock(
        2,
        DA_BLOCK_MAX_BYTES / DA_BLOB_MAX_BYTES,
        DA_BLOB_MAX_BYTES,
      );
      await chain.forward([nodeOf(small), nodeOf(large)]);
      let inHand = 0;
      let mostInHand = 0;
      let inStep = 0;
      let mostInStep = 0;
      const { member, data } = await startOn(chain, 1, {
        network: (network) => ({
          ...network,
          receiveLanded: (handlers) => {
            network.receiveLanded({
              ...handlers,
              onBlob: (blobId, blob) => {
                inHand += 1;
                mostInHand = Math.max(mostInHand, inHand);
                handlers.onBlob(blobId, blob);
              },
            });
          },
          landedWritten: (blobId) => {
            inHand -= 1;
            network.landedWritten(blobId);
          },
          landedDropped: (blobId) => {
            inHand -= 1;
            network.landedDropped(blobId);
          },
        }),
        member: (running) => ({
          isNamed: running.isNamed,
          runBlockStep: (step) => {
            running.runBlockStep(async (pool) => {
              inStep += 1;
              mostInStep = Math.max(mostInStep, inStep);
              try {
                await step(pool);
              } finally {
                inStep -= 1;
              }
            });
          },
        }),
      });
      const [peer] = data;
      peer!.holdBlock(small.headerBytes, small.blobs);
      peer!.holdBlock(large.headerBytes, large.blobs);

      await member.tick();

      await untilHeld(member, small);
      await untilHeld(member, large);
      expect(mostInStep).toBe(1);
      expect(mostInHand).toBeGreaterThan(0);
      expect(mostInHand).toBeLessThanOrEqual(DA_HOLD_BACK_BLOBS);
      expect(member.blobs.mostInMemory).toBe(large.blobs.length);
    },
    TIMEOUT_MS,
  );

  it(
    "keeps a blob it wrote to pending/ for a landed block when the member releases the blob, and holds the block from that file",
    async () => {
      const chain = await openLandingChain();
      const block = randomLandingBlock(1, 2);
      await chain.forward([nodeOf(block)]);
      const { member, data, producer } = await startOn(chain, 1);
      const [peer] = data;
      const [written, withheld] = block.blobs;
      const writtenId = hex(daBlobId(written!));
      peer!.holdBlock(block.headerBytes, block.blobs);
      peer!.withhold([withheld!]);
      await member.tick();
      await until(
        () =>
          member.blobs.written.has(writtenId) &&
          peer!.blobRequests.has(hex(daBlobId(withheld!))),
      );

      // A manifest of the member's own names the blob, whose file the
      // member finds; the blob fails its checks, so the member refuses that
      // block and releases the blob.
      await producer.connect([reachable(member)]);
      await producer.manifest(SDK.encodeHeaderCbor(headerAt(200_000)), [
        written!,
      ]);
      await until(() => member.held.unheld.includes(writtenId));
      peer!.withheld.open();

      await untilHeld(member, block);
      expect(peer!.blobRequests.get(writtenId)).toBe(1);
      expect(member.failures).toEqual([]);
    },
    TIMEOUT_MS,
  );
});
