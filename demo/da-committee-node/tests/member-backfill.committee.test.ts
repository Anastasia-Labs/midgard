import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { describe, it, onTestFinished } from "vitest";

import { makePayloadFixture } from "./helpers.js";
import {
  landingOf,
  nodeOf,
  seatOn,
  startBackfillMember,
  untilHeld,
} from "./helpers/backfill-members.js";
import {
  blockOverPayloadAt,
  closeBuilder,
  newSeat,
  publishBlock,
  reachable,
  type RunningMember,
  startMember,
  untilAttested,
} from "./helpers/committee-members.js";
import { untilConnections } from "./helpers/member-network-waits.js";
import { newPeer, type Peer, registryOf } from "./helpers/member-networks.js";
import { startTestProducer } from "./helpers/test-producer.js";
import { openLandingChain } from "./l1-follower/landing-chain.js";

const COMMITTEE_SIZE = 7;

/** Seven members on real libp2p, each with its own database, blob root and
 * builder, take far longer than a unit test on a loaded machine. */
const TIMEOUT_MS = 240_000;

/** Large enough that a fixture's members fit in one blob. */
const ONE_BLOB = 1_000;

/** Above every member's prune boundary, so each signs. */
const SIGNABLE_SLOT = 100_000n;

describe("a committee of seven", () => {
  it(
    "has the member that was down while three blocks landed hold all three with the landed commitments once it starts and steps",
    async () => {
      await ledgerEd25519SignatureReady();
      const chain = await openLandingChain();
      const peers: Peer[] = [];
      for (let index = 0; index < COMMITTEE_SIZE; index += 1) {
        peers.push(await newPeer());
      }
      const producerPeer = await newPeer();
      const registry = registryOf(peers, [producerPeer]);
      const producer = await startTestProducer(producerPeer);
      const up: RunningMember[] = [];
      onTestFinished(async () => {
        await producer.stop();
        await Promise.all(up.map(({ member }) => member.stop()));
        await Promise.all(up.map(({ seat }) => closeBuilder(seat.builder)));
      });
      // The member with signer index 0 is down. The others start highest
      // index first, so that each one's dials find the others listening.
      for (const [index, peer] of [...peers.entries()].slice(1).reverse()) {
        const member = await startMember(await newSeat(peer, index), registry);
        up.unshift(member);
        await producer.connect([reachable(member)]);
      }
      const blocks = [];
      for (let block = 1; block <= 3; block += 1) {
        blocks.push(
          await blockOverPayloadAt(
            (await makePayloadFixture(block)).payload,
            ONE_BLOB,
            SIGNABLE_SLOT + BigInt(block),
          ),
        );
      }
      for (const block of blocks) {
        await publishBlock(producer, up, block);
        await untilAttested(producer, block, COMMITTEE_SIZE - 1);
      }
      const landed = blocks.map(landingOf);
      await chain.forward(landed.map(nodeOf));

      const down = await startBackfillMember(
        await seatOn(chain, peers[0]!, 0),
        registry,
        chain,
      );
      // It dials every member with a higher signer index.
      for (const peer of peers.slice(1)) {
        await untilConnections(down.member.network!.node, peer.peerId, 1);
      }
      await down.tick();

      for (const block of landed) {
        await untilHeld(down, block);
      }
    },
    TIMEOUT_MS,
  );
});
