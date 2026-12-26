import { DA_EXPIRY_MAX_BLOCKS_PER_STEP } from "@al-ft/midgard-core/da-blob";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { describe, expect, it } from "vitest";

import { landingHeader, nodeOutput } from "./landing-chain.js";
import { queueOutput, rootDatum, SIM_K } from "./queue-sim-traffic.js";
import {
  openRetentionChain,
  SHORT_HORIZON_SLOTS,
  SHORT_PERIODS,
  watchedTx,
} from "./retention-chain.js";

const ROOT = SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME;

const range = (count: number, at: (index: number) => number): number[] =>
  Array.from({ length: count }, (_, index) => at(index));

describe("expiry", () => {
  it("keeps a landed block past the horizon while its header is in the queue or its exit is not final, and deletes it once the exit is final", async () => {
    // Two seconds to maturity puts the retention horizon four slots away.
    const member = await openRetentionChain({
      periods: { ...SHORT_PERIODS, maturityMs: 2_000 },
    });
    const slot = member.chain.nextSlot();
    const header = landingHeader(slot);
    await member.sign(header);
    const { refs } = await member.land([nodeOutput(header)]);
    let step = await member.advance(SIM_K + 5);
    expect(step.prunedThroughSlot - slot).toBeGreaterThan(4);
    expect(await member.block(header)).toBe("landed");

    const exit = await member.forward([], refs);
    step = await member.advance(1);
    while (step.prunedThroughSlot < exit) {
      expect(await member.block(header)).toBe("landed");
      expect(member.file(header)).toBe(true);
      step = await member.advance(1);
    }
    expect(step.deleted.committee_blocks).toBe(1);
    expect(await member.block(header)).toBe("gone");
    expect(member.file(header)).toBe(false);
    expect(await member.blobRows(header)).toBe(0);
  });

  it("keeps the block of a landed header a removal took out of the queue until it is past the horizon", async () => {
    const member = await openRetentionChain({ periods: SHORT_PERIODS });
    const slot = member.chain.nextSlot();
    const removed = landingHeader(slot);
    await member.sign(removed);
    const { refs } = await member.land([nodeOutput(removed)]);
    await member.advance(SIM_K + 1);
    expect(await member.block(removed)).toBe("landed");

    const removal = await member.forward([], refs);
    let finalBeforeHorizon = false;
    let step = await member.advance(1);
    while (step.prunedThroughSlot - slot < SHORT_HORIZON_SLOTS) {
      finalBeforeHorizon ||= step.prunedThroughSlot >= removal;
      expect(await member.block(removed)).toBe("landed");
      expect(member.file(removed)).toBe(true);
      step = await member.advance(1);
    }
    expect(finalBeforeHorizon).toBe(true);
    expect(step.deleted.committee_blocks).toBe(1);
    expect(await member.block(removed)).toBe("gone");
    expect(member.file(removed)).toBe(false);
  });

  it("keeps the confirmed header's block past the horizon while the root carries it", async () => {
    const member = await openRetentionChain({ periods: SHORT_PERIODS });
    const confirmed = landingHeader(1);
    await member.hold(confirmed);
    const { refs } = await member.land([
      queueOutput(ROOT, rootDatum(confirmed.headerHash, 0, null)),
    ]);
    await member.advance(SIM_K + 1);
    expect(await member.block(confirmed)).toBe("landed");

    // The next merge replaces the root.
    const merge = await member.forward(
      [queueOutput(ROOT, rootDatum(landingHeader(2).headerHash, 0, null))],
      refs,
    );
    let step = await member.advance(1);
    while (step.prunedThroughSlot < merge) {
      expect(await member.block(confirmed)).toBe("landed");
      step = await member.advance(1);
    }
    expect(await member.block(confirmed)).toBe("gone");
    expect(member.file(confirmed)).toBe(false);
  });

  // In 20 s slots: one day is 4,320 slots; 1.5 times 172,810 s is 12,960.75
  // slots. A block is past a period when the boundary slot's start is later
  // than the block's slot's last millisecond by more than the period.
  it.each([
    {
      longer: "retention_days",
      periods: { retentionDays: 1, maturityMs: 3_600_000, slotLength: 20_000 },
      pastSlots: 4_321,
    },
    {
      longer: "1.5 maturity periods",
      periods: {
        retentionDays: 1,
        maturityMs: 172_810_000,
        slotLength: 20_000,
      },
      pastSlots: 12_962,
    },
  ])(
    "deletes a block past both periods and keeps one that has passed only the shorter, a slot short of the longer: $longer",
    async ({ periods, pastSlots }) => {
      const member = await openRetentionChain({ periods });
      await member.forwardEmpty(SIM_K + 1);
      const boundary = (await member.prune()).prunedThroughSlot;
      const past = landingHeader(boundary - pastSlots);
      const short = landingHeader(boundary - pastSlots + 1);
      await member.hold(past);
      await member.hold(short);

      const step = await member.prune();
      expect(step.prunedThroughSlot).toBe(boundary);
      expect(step.deleted.committee_blocks).toBe(1);
      expect(await member.block(past)).toBe("gone");
      expect(member.file(past)).toBe(false);
      expect(await member.block(short)).toBe("landed");
      expect(member.file(short)).toBe(true);
    },
  );

  it("stops at the first block a queue row keeps, until a later step, and deletes the blocks behind it once that block goes", async () => {
    const member = await openRetentionChain({ periods: SHORT_PERIODS });
    const [older, kept, behind] = [1, 2, 3].map((slot) => landingHeader(slot));
    for (const header of [older!, kept!, behind!]) await member.hold(header);
    const { refs } = await member.land([
      queueOutput(ROOT, rootDatum(kept!.headerHash, 0, null)),
    ]);
    await member.advance(SIM_K + 1);
    expect(await member.block(older!)).toBe("gone");
    expect(await member.block(kept!)).toBe("landed");
    expect(await member.block(behind!)).toBe("landed");
    await member.advance(1);
    expect(await member.block(behind!)).toBe("landed");

    const merge = await member.forward(
      [queueOutput(ROOT, rootDatum(landingHeader(4).headerHash, 0, null))],
      refs,
    );
    let step = await member.advance(1);
    while (step.prunedThroughSlot < merge) step = await member.advance(1);
    expect(step.deleted.committee_blocks).toBe(2);
    expect(await member.block(kept!)).toBe("gone");
    expect(await member.block(behind!)).toBe("gone");
  });

  it("expires one bounded page of blocks per step", async () => {
    const member = await openRetentionChain({ periods: SHORT_PERIODS });
    const most = DA_EXPIRY_MAX_BLOCKS_PER_STEP;
    await member.insertBlocks(
      range(most + 1, (index) => index + 1),
      true,
    );
    await member.forwardEmpty(SIM_K + 1);
    expect((await member.prune()).deleted.committee_blocks).toBe(most);
    expect(await member.blockCount()).toBe(1);
    expect((await member.prune()).deleted.committee_blocks).toBe(1);
    expect(await member.blockCount()).toBe(0);
  });
});

describe("the work of a step", () => {
  /** Blocks not due, of each kind. */
  const NOT_DUE = 2_000;

  /**
   * One step over two blocks that never landed and two past the horizon,
   * beside `NOT_DUE` unsettled blocks above the boundary and `NOT_DUE`
   * landed ones short of the horizon when `crowded`: the rows the hook's
   * statements returned, the blocks it deleted and the blocks left.
   */
  const step = async (crowded: boolean) => {
    let rows = 0;
    const member = await openRetentionChain({
      periods: SHORT_PERIODS,
      wrap: (hook) => ({
        ...hook,
        apply: (context) =>
          hook.apply({
            ...context,
            tx: watchedTx(
              context.tx,
              () => undefined,
              (returned) => {
                rows += returned.length;
              },
            ),
          }),
      }),
    });
    await member.forwardEmpty(SIM_K + 1);
    const boundary = await member.retainedBoundary();
    await member.insertBlocks([boundary - 1, boundary], false);
    await member.insertBlocks([1, 2], true);
    if (crowded) {
      await member.insertBlocks(
        range(NOT_DUE, (index) => boundary + 1 + index),
        false,
      );
      await member.insertBlocks(
        range(NOT_DUE, (index) => boundary - (index % SHORT_HORIZON_SLOTS)),
        true,
      );
    }
    const result = await member.prune();
    expect(result.prunedThroughSlot).toBe(boundary);
    return {
      rows,
      deleted: result.deleted.committee_blocks,
      left: await member.blockCount(),
    };
  };

  it("reads rows only for the blocks that are due, however many are not", async () => {
    const alone = await step(false);
    const crowded = await step(true);
    expect(alone.rows).toBeGreaterThan(0);
    expect(crowded.rows).toBe(alone.rows);
    expect([alone.deleted, crowded.deleted]).toEqual([4, 4]);
    expect([alone.left, crowded.left]).toEqual([0, 2 * NOT_DUE]);
  });
});
