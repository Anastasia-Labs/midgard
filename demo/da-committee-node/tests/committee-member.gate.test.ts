import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { afterAll, beforeAll, describe, expect, it } from "vitest";

import {
  blockOverPayload,
  cutBlobs,
  encodeHeader,
  payloadEntries,
  withBody,
} from "./helpers.da-blocks.js";
import { payloadWithEverySource } from "./helpers.da-blocks.transfers.js";
import { makePayloadFixture } from "./helpers.js";
import {
  attestationsOf,
  blockOf,
  blockOverPayloadAt,
  type CountingBlobStore,
  expectValid,
  reachable,
  startTestCommittee,
  type TestCommittee,
  untilAttested,
} from "./helpers/committee-members.js";
import { until } from "./helpers/member-network-waits.js";
import { hex } from "./helpers/member-networks.js";

const COMMITTEE_SIZE = 7;

/** Seven members on real libp2p, each with its own database, blob root and
 * builder, take far longer than a unit test on a loaded machine. */
const COMMITTEE_TEST_TIMEOUT_MS = 120_000;

/** Large enough that a fixture's members fit in one blob. */
const ONE_BLOB = 1_000;

/** Small enough that the every-source payload spans several blobs. */
const ENTRIES_PER_BLOB = 3;

/** The scratch-root requests one per-header check sends its builder. */
const ROOTS_PER_BLOCK = 6;

let committee: TestCommittee;

beforeAll(async () => {
  await ledgerEd25519SignatureReady();
  committee = await startTestCommittee(COMMITTEE_SIZE);
});

afterAll(() => committee.stop());

describe("committee members on libp2p", () => {
  it(
    "each sign a one-blob block for the producer's own commitment, on a clock that never moves",
    async () => {
      const { members, producer, seats } = committee;
      const block = await blockOverPayloadAt(
        (await makePayloadFixture(1)).payload,
        ONE_BLOB,
        2_000n,
      );
      expect(block.blobs).toHaveLength(1);

      await committee.publish(block, block.blobs);

      expectValid(
        seats,
        block,
        await untilAttested(producer, block, COMMITTEE_SIZE),
      );
      expect(members.map(({ clock }) => clock.now())).toEqual(
        Array<number>(COMMITTEE_SIZE).fill(0),
      );
    },
    COMMITTEE_TEST_TIMEOUT_MS,
  );

  it(
    "each sign a block of several blobs, some made by the seal and never offered",
    async () => {
      const { producer, seats } = committee;
      const block = await blockOverPayloadAt(
        await payloadWithEverySource(),
        ENTRIES_PER_BLOB,
        2_001n,
      );
      expect(block.blobs.length).toBeGreaterThan(2);

      await committee.publish(block, block.blobs.slice(0, 1));

      expectValid(
        seats,
        block,
        await untilAttested(producer, block, COMMITTEE_SIZE),
      );
    },
    COMMITTEE_TEST_TIMEOUT_MS,
  );

  it(
    "asks the network once for a blob two blocks name and stores it once",
    async () => {
      const { members, producer, seats } = committee;
      const { header, blobs } = await blockOverPayload(
        (await makePayloadFixture(3)).payload,
        ONE_BLOB,
      );
      const first = blockOf(
        encodeHeader({ ...header, endTime: 2_002n * 1000n + 999n }),
        blobs,
      );
      const second = blockOf(
        encodeHeader({ ...header, endTime: 2_003n * 1000n + 999n }),
        blobs,
      );
      const id = hex(daBlobId(blobs[0]!));

      producer.hold(blobs);
      producer.announce(members.map(reachable), blobs);
      await producer.manifest(first.header, blobs);
      await producer.manifest(second.header, blobs);

      expectValid(
        seats,
        first,
        await untilAttested(producer, first, COMMITTEE_SIZE),
      );
      expectValid(
        seats,
        second,
        await untilAttested(producer, second, COMMITTEE_SIZE),
      );
      const served = members.reduce(
        (sum, { member }) => sum + (member.served.get(id) ?? 0),
        producer.served.get(id) ?? 0,
      );
      expect(served).toBe(COMMITTEE_SIZE);
      expect(
        members.map(({ blobs }) =>
          (blobs as CountingBlobStore).written.get(id),
        ),
      ).toEqual(Array<number>(COMMITTEE_SIZE).fill(1));
    },
    COMMITTEE_TEST_TIMEOUT_MS,
  );

  it(
    "answers a manifest again after signing with the same attestation, signing once",
    async () => {
      const { producer, seats } = committee;
      const block = await blockOverPayloadAt(
        (await makePayloadFixture(2)).payload,
        ONE_BLOB,
        2_004n,
      );
      const signsBefore = seats.map((seat) => seat.signs());
      await committee.publish(block);
      const first = await untilAttested(producer, block, COMMITTEE_SIZE);

      await producer.manifest(block.header, block.blobs);

      const again = (
        await untilAttested(producer, block, 2 * COMMITTEE_SIZE)
      ).slice(COMMITTEE_SIZE);
      const bySigner = (attestations: typeof first) =>
        [...attestations]
          .sort((a, b) => a.signerIndex - b.signerIndex)
          .map(({ bytes }) => bytes);
      expect(
        bySigner(again).every((bytes, index) =>
          bytes.equals(bySigner(first)[index]!),
        ),
      ).toBe(true);
      expect(
        seats.map((seat, index) => seat.signs() - signsBefore[index]!),
      ).toEqual(Array<number>(COMMITTEE_SIZE).fill(1));
    },
    COMMITTEE_TEST_TIMEOUT_MS,
  );

  it(
    "none signs a block one of whose entries changed after its header was built",
    async () => {
      const { members, producer, seats } = committee;
      const payload = await payloadWithEverySource();
      const { header } = await blockOverPayload(payload, ENTRIES_PER_BLOB);
      const [deposit, ...deposits] = payload.block_body.deposits;
      const changed = withBody(payload, {
        deposits: [[deposit![0], LucidData.to(8n)], ...deposits],
      });
      const forged = blockOf(
        encodeHeader({ ...header, endTime: 2_005n * 1000n + 999n }),
        await cutBlobs(payloadEntries(changed.block_body), ENTRIES_PER_BLOB),
      );
      const answered = members.map(({ seat }) => seat.builder.answered());

      await committee.publish(forged);
      // Each member's per-header check has its roots, then refuses.
      await until(() =>
        members.every(
          ({ seat }, index) =>
            seat.builder.answered() >= answered[index]! + ROOTS_PER_BLOCK,
        ),
      );
      const later = await blockOverPayloadAt(
        (await makePayloadFixture(4)).payload,
        ONE_BLOB,
        2_006n,
      );
      await committee.publish(later);
      expectValid(
        seats,
        later,
        await untilAttested(producer, later, COMMITTEE_SIZE),
      );

      expect(attestationsOf(producer, forged.headerHash)).toEqual([]);
      for (const { member, held } of members) {
        expect(await member.readManifest(forged.headerHash)).toBeUndefined();
        expect(await held.lookup(forged.headerHash)).toBeUndefined();
      }
    },
    COMMITTEE_TEST_TIMEOUT_MS,
  );
});
