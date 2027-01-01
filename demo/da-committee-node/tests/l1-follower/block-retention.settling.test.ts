import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { holdsUndecodedQueueRow } from "../../src/l1/block-retention.js";
import { landingHeader, nodeOutput } from "./landing-chain.js";
import { queueOutput, SIM_K } from "./queue-sim-traffic.js";
import { openRetentionChain, SHORT_PERIODS } from "./retention-chain.js";

describe("settling", () => {
  it("deletes the block of a header that never landed once its block_slot is at or below the boundary, and not while it is above", async () => {
    const member = await openRetentionChain();
    const slot = member.chain.nextSlot();
    const atBoundary = landingHeader(slot);
    const above = landingHeader(slot + 1);
    await member.sign(atBoundary);
    await member.sign(above);
    // The block at `slot` is the boundary once k blocks follow it.
    await member.forwardEmpty(1 + SIM_K);

    const step = await member.prune();
    expect(step.prunedThroughSlot).toBe(slot);
    expect(step.deleted.committee_blocks).toBe(1);
    expect(await member.block(atBoundary)).toBe("gone");
    expect(member.file(atBoundary)).toBe(false);
    expect(await member.blobRows(atBoundary)).toBe(0);
    expect(await member.block(above)).toBe("unsettled");
    expect(member.file(above)).toBe(true);

    const next = await member.advance(1);
    expect(next.prunedThroughSlot).toBeGreaterThan(slot);
    expect(next.deleted.committee_blocks).toBe(1);
    expect(await member.block(above)).toBe("gone");
    expect(member.file(above)).toBe(false);
  });

  it("sets landed for a header the queue has a node row for once its block_slot is at or below the boundary, and keeps its block", async () => {
    const member = await openRetentionChain();
    const slot = member.chain.nextSlot();
    const atBoundary = landingHeader(slot);
    const above = landingHeader(slot + 1);
    await member.sign(atBoundary);
    await member.sign(above);
    // Both commits land at `slot`, at or before their headers' block_slot.
    const { refs } = await member.land([
      nodeOutput(atBoundary),
      nodeOutput(above),
    ]);
    await member.forwardEmpty(SIM_K);

    const step = await member.prune();
    expect(step.prunedThroughSlot).toBe(slot);
    expect(step.deleted.committee_blocks).toBe(0);
    expect(await member.block(atBoundary)).toBe("landed");
    expect(await member.block(above)).toBe("unsettled");

    // Spent once settled: the block stays, its header having landed.
    await member.forward([], refs);
    await member.advance(SIM_K + 1);
    expect(await member.block(atBoundary)).toBe("landed");
    expect(await member.block(above)).toBe("landed");
    expect(member.file(atBoundary)).toBe(true);
    expect(member.file(above)).toBe(true);
  });

  it("deletes the block of a header removed within its own validity range, before its block_slot reached the boundary", async () => {
    const member = await openRetentionChain();
    // The commit is valid up to the signed proposal’s slot, a few slots on.
    const blockSlot = member.chain.nextSlot() + 6;
    const removed = landingHeader(blockSlot);
    await member.sign(removed);
    const { refs } = await member.land([nodeOutput(removed)]);
    const removal = await member.forward([], refs);
    expect(removal).toBeLessThan(blockSlot);

    // A step per block, as at the tip: the boundary passes the removal
    // first, and the step that does deletes the spent node row.
    let step = await member.advance(1);
    while (step.prunedThroughSlot < blockSlot) {
      expect(await member.block(removed)).toBe("unsettled");
      step = await member.advance(1);
    }
    expect(await member.block(removed)).toBe("gone");
    expect(member.file(removed)).toBe(false);
  });
});

describe("a queue row the node cannot decode", () => {
  it("stops every delete while one is stored, still sets landed, and deletes again once it is gone", async () => {
    const member = await openRetentionChain({ periods: SHORT_PERIODS });
    const slot = member.chain.nextSlot();
    const neverLanded = landingHeader(slot);
    const landed = landingHeader(slot + 1);
    // Long past the horizon, with no queue row.
    const expired = landingHeader(1);
    await member.sign(neverLanded);
    await member.sign(landed);
    await member.hold(expired);
    const { refs } = await member.land([
      nodeOutput(landed),
      queueOutput(
        `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${"ab".repeat(28)}`,
        Buffer.from("00", "hex"),
      ),
    ]);
    const undecodable = refs[1]!;
    const [row] = await member
      .store()
      .transaction("read", (tx) =>
        tx.query(
          "SELECT kind FROM committee_queue_outputs WHERE tx_hash = ? AND output_index = ?",
          [undecodable.txHash, undecodable.index],
        ),
      );
    expect(row).toEqual({ kind: "invalid" });
    const undecoded = () =>
      member.store().transaction("read", holdsUndecodedQueueRow);
    expect(await undecoded()).toBe(true);

    let step = await member.advance(SIM_K + 1);
    expect(step.prunedThroughSlot).toBeGreaterThan(slot);
    expect(step.deleted.committee_blocks).toBe(0);
    expect(await member.block(neverLanded)).toBe("unsettled");
    expect(await member.block(landed)).toBe("landed");
    expect(await member.block(expired)).toBe("landed");
    expect(
      [neverLanded, landed, expired].map((header) => member.file(header)),
    ).toEqual([true, true, true]);

    // Spent, the row goes in the step whose boundary passes the spend,
    // after that step's hook has read it.
    const spent = await member.forward([], [undecodable]);
    do {
      step = await member.advance(1);
      expect(step.deleted.committee_blocks).toBe(0);
    } while (step.prunedThroughSlot < spent);
    expect(await undecoded()).toBe(false);

    step = await member.advance(1);
    expect(step.deleted.committee_blocks).toBe(2);
    expect(await member.block(neverLanded)).toBe("gone");
    expect(await member.block(expired)).toBe("gone");
    expect(member.file(neverLanded)).toBe(false);
    expect(member.file(expired)).toBe(false);
    // Its node row is in the queue.
    expect(await member.block(landed)).toBe("landed");
  });
});
