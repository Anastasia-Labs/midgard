import { existsSync } from "node:fs";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { beforeAll, describe, expect, it, onTestFinished } from "vitest";

import { makePayloadFixture } from "./helpers.js";
import { randomLandingBlock } from "./helpers/backfill-members.js";
import { blockOverPayloadAt } from "./helpers/committee-members.js";
import {
  BACKFILL,
  storePath,
  type TestBlob,
  testBlob,
  testBlock,
} from "./helpers/held-blocks.js";
import { until } from "./helpers/member-network-waits.js";
import { hex, newPeer, registryOf } from "./helpers/member-networks.js";
import { untilStepsRan } from "./helpers/member-steps.js";
import { paramsOutput, startRuntimeChain } from "./helpers/runtime-chain.js";
import { startTestProducer } from "./helpers/test-producer.js";
import { SIM_K } from "./l1-follower/queue-sim-traffic.js";

const TIMEOUT_MS = 120_000;

/**
 * Slots so long that the retention horizon (15 days, the shortest
 * `retention_days`, over 1.5 maturity periods) is two of them: a block is
 * past it three slots below the prune boundary.
 */
const LONG_SLOT_MS = 1_000_000_000;

/** Below the simulated chain's origin: past the horizon at the first prune. */
const EXPIRED_SLOT = 40_000n;

beforeAll(async () => {
  await ledgerEd25519SignatureReady();
});

describe("the committee runtime's block retention", () => {
  it(
    "deletes a block past the retention horizon with its files, keeping a file the member still names",
    async () => {
      const memberPeer = await newPeer();
      const producerPeer = await newPeer();
      const node = await startRuntimeChain(
        memberPeer,
        registryOf([memberPeer], [producerPeer]),
        { slotLength: LONG_SLOT_MS },
      );
      const producer = await startTestProducer(producerPeer);
      onTestFinished(() => producer.stop());
      await producer.connect([
        { peer: memberPeer, node: node.runtime.member.network!.node },
      ]);
      const { blobs, held } = node.runtime;
      const holdExpired = async (blob: TestBlob) => {
        await blobs.writePending(blob.id, blob.bytes);
        const block = testBlock([blob], EXPIRED_SLOT);
        expect((await held.hold(block, BACKFILL)).kind).toBe("held");
        return block;
      };
      const unnamed = testBlob();
      // A blob of a valid payload: the member's per-blob check passes it,
      // so the block naming it does not fail on it.
      const [bytes] = (
        await blockOverPayloadAt(
          (await makePayloadFixture(1)).payload,
          1_000,
          1n,
        )
      ).blobs;
      const named: TestBlob = { id: daBlobId(bytes!), bytes: bytes! };
      const gone = await holdExpired(unnamed);
      const kept = await holdExpired(named);
      // A block the member collects names the kept block's blob, and one
      // nobody serves: it stays named.
      await node.land([paramsOutput()]);
      await node.status();
      const collecting = randomLandingBlock(node.chain.tip.point.slot);
      await producer.manifest(
        collecting.headerBytes,
        [named.bytes, ...collecting.blobs],
        undefined,
        (BigInt(node.chain.tip.point.slot) + 1n) * BigInt(LONG_SLOT_MS) - 1n,
      );
      await until(() => node.held().lookups.has(hex(collecting.headerHash)));
      await untilStepsRan(node.runtime.member);
      expect(node.runtime.member.isNamed(named.id)).toBe(true);

      await node.advance(SIM_K + 2);
      await node.prune();

      expect(await held.lookup(gone.headerHash)).toBeUndefined();
      expect(await held.lookup(kept.headerHash)).toBeUndefined();
      expect(existsSync(storePath(node.root, unnamed.id))).toBe(false);
      expect(existsSync(storePath(node.root, named.id))).toBe(true);
    },
    TIMEOUT_MS,
  );
});
