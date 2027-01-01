import { randomBytes } from "node:crypto";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import { blockOverPayload, encodeHeader } from "./helpers.da-blocks.js";
import { makePayloadFixture } from "./helpers.js";
import {
  blockOf,
  closeBuilder,
  newSeat,
  reachable,
  type RunningMember,
  startMember,
  type TestBlock,
} from "./helpers/committee-members.js";
import { until } from "./helpers/member-network-waits.js";
import { hex, newPeer, registryOf } from "./helpers/member-networks.js";
import { untilStepsRan } from "./helpers/member-steps.js";
import { startTestProducer } from "./helpers/test-producer.js";

/** A member on real libp2p with its own database, check workers and
 * builder takes longer than a unit test on a loaded machine. */
const MEMBER_TEST_TIMEOUT_MS = 60_000;

/** Large enough that a fixture's members fit in one blob. */
const ONE_BLOB = 1_000;

let stops: (() => Promise<unknown>)[] = [];

afterEach(async () => {
  const stopping = stops.reverse();
  stops = [];
  for (const stop of stopping) {
    await stop();
  }
});

beforeAll(() => ledgerEd25519SignatureReady());

/** A member and a producer connected to it. */
const startOne = async () => {
  const seat = await newSeat(await newPeer(), 0);
  stops.push(() => closeBuilder(seat.builder));
  const producerPeer = await newPeer();
  const running = await startMember(
    seat,
    registryOf([seat.peer], [producerPeer]),
  );
  stops.push(() => running.member.stop());
  const producer = await startTestProducer(producerPeer);
  stops.push(() => producer.stop());
  await producer.connect([reachable(running)]);
  return { running, producer };
};

/** The one-blob block of a one-transaction fixture, at `blockSlot`. */
const oneBlobBlock = async (blockSlot: bigint): Promise<TestBlock> => {
  const { payload } = await makePayloadFixture(1);
  const { header, blobs } = await blockOverPayload(payload, ONE_BLOB);
  return blockOf(
    encodeHeader({ ...header, endTime: blockSlot * 1000n + 999n }),
    blobs,
  );
};

/** Waits until the member opened `block`, checking the blobs it found on
 * file within that step. */
const untilOpened = async (
  running: RunningMember,
  block: TestBlock,
): Promise<void> => {
  await until(() => (running.held.lookups.get(hex(block.headerHash)) ?? 0) > 0);
  await untilStepsRan(running.member);
};

describe("a committee member's rejected blocks", () => {
  it(
    "counts a block its accounting refused for naming a blob that breaks a per-blob rule",
    async () => {
      const { running, producer } = await startOne();
      const block = await oneBlobBlock(1_000n);
      // Not a blob: its checks refuse it. The member found it on file.
      const bad = randomBytes(1_024);
      await running.blobs.writePending(daBlobId(bad), bad);
      const refused = blockOf(block.header, [bad]);

      await producer.manifest(refused.header, refused.blobs);
      await untilOpened(running, refused);

      expect(running.member.rejections).toEqual({
        count: 1,
        lastReason: "blob_refused",
      });
    },
    MEMBER_TEST_TIMEOUT_MS,
  );

  it(
    "counts a block its accounting refused for a blob whose length is not its manifest's",
    async () => {
      const { running, producer } = await startOne();
      const block = await oneBlobBlock(1_000n);
      const [blob] = block.blobs;
      await running.blobs.writePending(daBlobId(blob!), blob!);

      await producer.manifest(block.header, block.blobs, [
        { blobId: daBlobId(blob!), byteLength: blob!.length + 1 },
      ]);
      await untilOpened(running, block);

      expect(running.member.rejections).toEqual({
        count: 1,
        lastReason: "blob_length_mismatch",
      });
    },
    MEMBER_TEST_TIMEOUT_MS,
  );
});
