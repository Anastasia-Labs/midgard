import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { DA_WANTED_HEADERS_MAX } from "@al-ft/midgard-core/da-blob";
import { afterAll, beforeAll, describe, expect, it } from "vitest";

import { LandingComparison } from "../src/l1/landing.js";
import { memberHealth } from "../src/member/health.js";
import { payloadWithEverySource } from "./helpers.da-blocks.transfers.js";
import { makePayloadFixture } from "./helpers.js";
import {
  blockOf,
  blockOverPayloadAt,
  startTestCommittee,
  type TestCommittee,
  untilAttested,
} from "./helpers/committee-members.js";
import { notify, until } from "./helpers/member-network-waits.js";
import { untilHeaderChecked } from "./helpers/member-steps.js";
import {
  AT_TIP,
  landingHeader,
  nodeOutput,
  openLandingChain,
} from "./l1-follower/landing-chain.js";

/** Two members on real libp2p, and a full wanted list, take far longer than
 * a unit test on a loaded machine. */
const TIMEOUT_MS = 120_000;

const ONE_BLOB = 1_000;
const ENTRIES_PER_BLOB = 3;

/** What the landing comparison's half of the health is read with when the
 * test is about the member's half, and the other way round. */
const NO_MEMBER = {
  lastAttestations: new Map<number, Buffer>(),
  rejections: { count: 0, lastReason: undefined },
  lastSignedAt: undefined,
};

let committee: TestCommittee;

beforeAll(async () => {
  await ledgerEd25519SignatureReady();
  committee = await startTestCommittee(2);
  // A member handles each gossip message before this listener hears it.
  for (const { member } of committee.members) {
    member.network!.node.services.pubsub.addEventListener("message", notify);
  }
});

afterAll(() => committee.stop());

describe("a member's health", () => {
  it(
    "counts the headers that landed and are not held, and says once the comparison stopped on a full list",
    async () => {
      const chain = await openLandingChain();
      const landing = new LandingComparison(chain.reads);
      const health = () => memberHealth(landing, NO_MEMBER).unheldHeaders;
      expect(health()).toEqual({ count: 0, comparisonStopped: false });

      await chain.forward([nodeOutput(landingHeader(1))]);
      await landing.step(AT_TIP);
      expect(health()).toEqual({ count: 1, comparisonStopped: false });

      await chain.forward(
        Array.from({ length: DA_WANTED_HEADERS_MAX }, (_, index) =>
          nodeOutput(landingHeader(index + 2)),
        ),
      );
      await landing.step(AT_TIP);
      expect(health()).toEqual({
        count: DA_WANTED_HEADERS_MAX,
        comparisonStopped: true,
      });
    },
    TIMEOUT_MS,
  );

  it(
    "keeps the last attestation seen from each other member, and when it last signed itself",
    async () => {
      const { members, producer } = committee;
      const [first] = members;
      const lastFrom = (signerIndex: number) =>
        memberHealth({ wantedCount: 0, listFull: false }, first!.member)
          .lastAttestations.get(signerIndex)
          ?.toString("hex");
      expect(lastFrom(1)).toBeUndefined();
      const signedAt = () =>
        memberHealth({ wantedCount: 0, listFull: false }, first!.member)
          .lastSignedAt;
      expect(signedAt()).toBeUndefined();
      const before = Date.now();

      for (const transactions of [1, 2]) {
        const block = await blockOverPayloadAt(
          (await makePayloadFixture(transactions)).payload,
          ONE_BLOB,
          2_000n + BigInt(transactions),
        );
        await committee.publish(block, block.blobs);
        await untilAttested(producer, block, 2);
        await until(() => lastFrom(1) === block.headerHash.toString("hex"));
      }
      expect(signedAt()!.getTime()).toBeGreaterThanOrEqual(before);
    },
    TIMEOUT_MS,
  );

  it(
    "counts the blocks the member refused at the per-header check, with the reason of the last",
    async () => {
      const { members } = committee;
      const [first] = members;
      const rejected = () =>
        memberHealth({ wantedCount: 0, listFull: false }, first!.member)
          .rejectedBlocks;
      const before = rejected().count;
      const answered = first!.seat.builder.answered();

      // The header of one payload over the blobs of another.
      const header = await blockOverPayloadAt(
        await payloadWithEverySource(),
        ENTRIES_PER_BLOB,
        3_000n,
      );
      const blobs = await blockOverPayloadAt(
        (await makePayloadFixture(3)).payload,
        ENTRIES_PER_BLOB,
        3_000n,
      );
      const refused = blockOf(header.header, blobs.blobs);
      await committee.publish(refused, refused.blobs);

      await untilHeaderChecked(first!, answered);
      expect(rejected()).toEqual({
        count: before + 1,
        lastReason: "root_mismatch",
      });
    },
    TIMEOUT_MS,
  );
});
