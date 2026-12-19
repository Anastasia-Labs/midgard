import {
  DA_BACKFILL_MAX_IN_FLIGHT,
  daBlobId,
} from "@al-ft/midgard-core/da-blob";
import { describe, expect, it, onTestFinished } from "vitest";

import {
  isWanted,
  type LandingChain,
  nodeOf,
  randomLandingBlock,
  seatOn,
  startBackfillMember,
  untilHeld,
} from "./helpers/backfill-members.js";
import { startDataPeer } from "./helpers/data-peers.js";
import { until } from "./helpers/member-network-waits.js";
import { hex, newPeer, registryOf } from "./helpers/member-networks.js";
import { openLandingChain } from "./l1-follower/landing-chain.js";

/** A member and a data peer on real libp2p, each with a database, take far
 * longer than a unit test on a loaded machine. */
const TIMEOUT_MS = 120_000;

/** A member on `chain` with backfill and one data peer connected to it. */
const startOn = async (chain: LandingChain) => {
  const memberPeer = await newPeer();
  const dataPeer = await newPeer();
  const registry = registryOf([memberPeer], [], [dataPeer]);
  const data = await startDataPeer(dataPeer);
  onTestFinished(() => data.stop());
  const member = await startBackfillMember(
    await seatOn(chain, memberPeer),
    registry,
    chain,
  );
  await data.connect(member);
  return { member, data };
};

describe("backfill's wanted headers", () => {
  it(
    "are worked on oldest first, at most 32 at once, and one whose rows are all spent is neither fetched nor counted",
    async () => {
      const chain = await openLandingChain();
      const spent = randomLandingBlock(1);
      const older = Array.from({ length: DA_BACKFILL_MAX_IN_FLIGHT }, (_, n) =>
        randomLandingBlock(n + 2),
      );
      const newest = randomLandingBlock(DA_BACKFILL_MAX_IN_FLIGHT + 2);
      const { txHashes } = await chain.forwardTxs([
        {
          inputs: [chain.chain.outsideInput()],
          outputs: [spent, ...older].map(nodeOf),
          nonce: chain.chain.nonce(),
        },
      ]);
      await chain.forward([], [{ txHash: txHashes[0]!, index: 0 }]);
      await chain.forward([nodeOf(newest)]);
      const { member, data } = await startOn(chain);
      const ready = older[0]!;
      data.holdBlock(ready.headerBytes, ready.blobs);
      data.withhold(ready.blobs);
      data.holdBlock(newest.headerBytes, newest.blobs);

      await member.tick();

      expect(member.landing.wantedCount).toBe(DA_BACKFILL_MAX_IN_FLIGHT + 2);
      await until(() => data.manifestRequests.size === older.length);
      expect([...data.manifestRequests.keys()].sort()).toEqual(
        older.map((block) => hex(block.headerHash)).sort(),
      );

      // One hold frees one slot without another tick. All the not_found
      // headers wait for a poll rather than using the slot to retry.
      data.withheld.open();
      await untilHeld(member, ready);
      await untilHeld(member, newest);
      expect(
        [...data.manifestRequests.values()].every((count) => count === 1),
      ).toBe(true);
    },
    TIMEOUT_MS,
  );

  it(
    "loses a header whose row went, and the fetch of it ends",
    async () => {
      const chain = await openLandingChain();
      const block = randomLandingBlock(1);
      await chain.forward([nodeOf(block)]);
      const { member, data } = await startOn(chain);
      data.holdBlock(block.headerBytes, block.blobs);
      data.withhold(block.blobs);
      const blobId = hex(daBlobId(block.blobs[0]!));
      await member.tick();
      await until(() => data.blobRequests.has(blobId));

      await chain.rollBack(1);
      await member.tick();

      expect(isWanted(member, block)).toBe(false);
      await until(() => member.held.unheld.includes(blobId));
      expect(await member.held.lookup(block.headerHash)).toBeUndefined();
    },
    TIMEOUT_MS,
  );

  it(
    "keeps a header no peer has the data of, and fetches it on a later step once a peer has it",
    async () => {
      const chain = await openLandingChain();
      const block = randomLandingBlock(1);
      await chain.forward([nodeOf(block)]);
      const { member, data } = await startOn(chain);

      await member.tick();
      await until(() => data.manifestRequests.has(hex(block.headerHash)));
      await member.tick();
      expect(isWanted(member, block)).toBe(true);

      data.holdBlock(block.headerBytes, block.blobs);
      await member.tick();

      await untilHeld(member, block);
    },
    TIMEOUT_MS,
  );
});
