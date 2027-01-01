import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  daBlobId,
  DaBlobProtocol,
  daBlobProtocolId,
} from "@al-ft/midgard-core/da-blob";
import { DA_TRANSPORT_PROTOCOL_VERSION } from "@al-ft/midgard-core/da-transport";
import { peerIdFromString } from "@libp2p/peer-id";
import { beforeAll, describe, expect, it, onTestFinished } from "vitest";

import { makePayloadFixture } from "./helpers.js";
import {
  type LandingBlock,
  landingOf,
  nodeOf,
  randomLandingBlock,
} from "./helpers/backfill-members.js";
import { blockOverPayloadAt } from "./helpers/committee-members.js";
import { startDataPeer } from "./helpers/data-peers.js";
import { FINGERPRINT, until } from "./helpers/member-network-waits.js";
import { hex, newPeer, registryOf } from "./helpers/member-networks.js";
import { untilStepsRan } from "./helpers/member-steps.js";
import {
  paramsOutput,
  type RuntimeChain,
  type RuntimeChainOptions,
  startRuntimeChain,
} from "./helpers/runtime-chain.js";
import { startTestProducer } from "./helpers/test-producer.js";
import { SIM_K } from "./l1-follower/queue-sim-traffic.js";

/** A runtime with libp2p, a native builder and a database, and a producer,
 * take far longer than a unit test on a loaded machine. */
const TIMEOUT_MS = 120_000;

beforeAll(async () => {
  await ledgerEd25519SignatureReady();
});

/** A runtime, a producer connected to its member, and `others` peers the
 * registry names with no role. */
const startWithProducer = async (
  options: RuntimeChainOptions = {},
  others = 0,
) => {
  const memberPeer = await newPeer();
  const producerPeer = await newPeer();
  const otherPeers = await Promise.all(
    Array.from({ length: others }, () => newPeer()),
  );
  const registry = registryOf([memberPeer], [producerPeer], otherPeers);
  const node = await startRuntimeChain(memberPeer, registry, options);
  const producer = await startTestProducer(producerPeer);
  onTestFinished(() => producer.stop());
  const reachable = {
    peer: memberPeer,
    node: node.runtime.member.network!.node,
  };
  await producer.connect([reachable]);
  return { ...node, memberPeer, otherPeers, producer, reachable };
};

type Started = Awaited<ReturnType<typeof startWithProducer>>;

/** Hands the runtime a status and waits for the DA parameters read it
 * started to have given its verdict. */
const statusRead = async (node: RuntimeChain): Promise<void> => {
  const before = node.paramsReads();
  await node.status();
  await until(() => node.paramsReads() > before);
};

/** The producer serves, announces and offers the block's blobs, then
 * publishes its manifest. */
const publish = async (node: Started, block: LandingBlock): Promise<void> => {
  node.producer.hold(block.blobs);
  node.producer.announce([node.reachable], block.blobs);
  await node.producer.offer(block.blobs);
  await node.producer.manifest(block.headerBytes, block.blobs);
};

/** One blob of a valid payload: every entry in one blob. */
const ONE_BLOB = 1_000;

/** A block whose blobs and roots pass the member's checks, at `slot`. */
const validBlock = async (slot: number): Promise<LandingBlock> =>
  landingOf(
    await blockOverPayloadAt(
      (await makePayloadFixture(1)).payload,
      ONE_BLOB,
      BigInt(slot),
    ),
  );

/** A valid block in the manifest window: just past the follower's tip. */
const nextBlock = (node: RuntimeChain): Promise<LandingBlock> =>
  validBlock(node.chain.tip.point.slot + 1);

const attestedFor = (node: Started, block: LandingBlock): boolean =>
  node.producer.attestations.some((attestation) =>
    block.headerHash.equals(attestation.headerHash),
  );

describe("the committee runtime", () => {
  it(
    "checks, holds and attests a block a producer offers, and publishes the attestation",
    async () => {
      const node = await startWithProducer();
      await node.land([paramsOutput()]);
      await statusRead(node);
      const block = await nextBlock(node);

      await publish(node, block);

      await until(() => attestedFor(node, block));
      expect(node.producer.attestations).toHaveLength(1);
      expect(node.producer.attestations[0]!.signerIndex).toBe(0);
      const held = await node.runtime.held.lookup(block.headerHash);
      expect(held?.commitment.equals(block.commitment)).toBe(true);
    },
    TIMEOUT_MS,
  );

  it(
    "refuses a manifest whose header is past the manifest window of the follower's tip",
    async () => {
      const node = await startWithProducer();
      await node.land([paramsOutput()]);
      await statusRead(node);
      // One second slots: the window reaches 960 slots past the tip.
      const outside = await validBlock(node.chain.tip.point.slot + 961);
      const inside = await nextBlock(node);

      await publish(node, outside);
      await publish(node, inside);

      // The producer's messages arrive in order: the first was judged by
      // the time the second is attested.
      await until(() => attestedFor(node, inside));
      expect(attestedFor(node, outside)).toBe(false);
      expect(node.held().lookups.get(hex(outside.headerHash))).toBeUndefined();
    },
    TIMEOUT_MS,
  );

  it(
    "forgets a block it is still collecting once the follower's prune boundary passes its slot",
    async () => {
      const node = await startWithProducer();
      await node.land([paramsOutput()]);
      await statusRead(node);
      // Its blob is never served, so it is never checked.
      const block = randomLandingBlock(node.chain.tip.point.slot + 1);
      const blobId = daBlobId(block.blobs[0]!);
      // Nobody serves its blob: the member names it while it collects.
      await node.producer.manifest(block.headerBytes, block.blobs);
      await until(() => node.held().lookups.has(hex(block.headerHash)));
      await untilStepsRan(node.runtime.member);
      expect(node.runtime.member.isNamed(blobId)).toBe(true);

      await node.advance(12);
      const pruned = await node.prune();
      expect(pruned.prunedThroughSlot).toBeGreaterThanOrEqual(
        Number(block.header.endTime / 1000n),
      );
      await node.status();

      expect(node.runtime.member.isNamed(blobId)).toBe(false);
    },
    TIMEOUT_MS,
  );

  it(
    "keeps a checked block unsigned while the L1 DA parameters differ, and signs it once they match",
    async () => {
      const node = await startWithProducer();
      const {
        refs: [differing],
      } = await node.land([paramsOutput({ threshold: 3 })]);
      await statusRead(node);
      expect((await node.runtime.readiness()).reasons).toContain(
        "l1_da_params_mismatch: on-chain DA threshold does not match committee node config",
      );
      const block = await nextBlock(node);
      const answered = node.builder().answered();

      await publish(node, block);
      await until(() => node.builder().answered() > answered);
      await untilStepsRan(node.runtime.member);
      expect(node.producer.attestations).toEqual([]);
      expect(await node.runtime.held.lookup(block.headerHash)).toBeUndefined();

      await node.land([paramsOutput()], [differing!]);
      await statusRead(node);

      await until(() => attestedFor(node, block));
      expect(
        (await node.runtime.held.lookup(block.headerHash))?.commitment.equals(
          block.commitment,
        ),
      ).toBe(true);
    },
    TIMEOUT_MS,
  );

  it(
    "backfills a landed header it does not hold, through its own tick",
    async () => {
      const node = await startWithProducer({}, 1);
      const block = randomLandingBlock(node.chain.tip.point.slot + 1);
      const data = await startDataPeer(node.otherPeers[0]!);
      onTestFinished(() => data.stop());
      data.holdBlock(block.headerBytes, block.blobs);
      await data.connect({
        seat: { peer: node.memberPeer },
        member: node.runtime.member,
      });
      await node.land([nodeOf(block)]);
      // Final: the prune boundary passes the row.
      await node.advance(SIM_K + 1);
      await node.prune();
      await node.status();

      await node.runtime.runTick();

      await until(() =>
        node
          .held()
          .holds.some(
            (hold) =>
              hold.headerHash === hex(block.headerHash) && hold.kind === "held",
          ),
      );
      const held = await node.runtime.held.lookup(block.headerHash);
      expect(held?.commitment.equals(block.commitment)).toBe(true);
      expect(data.manifestRequests.get(hex(block.headerHash))).toBe(1);
    },
    TIMEOUT_MS,
  );

  it(
    "serves no proof-artifact protocol on its member's node",
    async () => {
      const node = await startWithProducer();
      const member = peerIdFromString(node.memberPeer.peerId);
      // The connection negotiates a member protocol.
      const served = await node.producer.node.dialProtocol(
        member,
        daBlobProtocolId(FINGERPRINT, DaBlobProtocol.blobById),
      );
      await served.close();

      for (const protocol of [
        "proof-bundle-by-header",
        "trace-step-by-index",
        "event-to-step-by-event",
      ]) {
        await expect(
          node.producer.node.dialProtocol(
            member,
            `/midgard/${FINGERPRINT}/da/${protocol}/${DA_TRANSPORT_PROTOCOL_VERSION}`,
          ),
        ).rejects.toThrow();
      }
    },
    TIMEOUT_MS,
  );
});
