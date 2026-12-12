import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import { Stop, StoppingBlobStore } from "../helpers/held-blocks.js";
import { landingHeader, nodeOutput } from "./landing-chain.js";
import { SIM_K } from "./queue-sim-traffic.js";
import {
  openRetentionChain,
  SHORT_PERIODS,
  watchedTx,
} from "./retention-chain.js";

const UNSETTLED_FLOOR = "committee_blocks_unsettled";

describe("deleting files and rows", () => {
  it("deletes a block's files before its rows: a stop after a file goes leaves the rows, and the next step finishes", async () => {
    const member = await openRetentionChain({
      hookBlobs: ({ root }) =>
        new StoppingBlobStore(root, { removalsBeforeStop: 1 }),
    });
    const neverLanded = landingHeader(member.chain.nextSlot());
    await member.sign(neverLanded);
    await member.forwardEmpty(1 + SIM_K);

    await expect(member.prune()).rejects.toBeInstanceOf(Stop);
    expect(member.file(neverLanded)).toBe(false);
    expect(await member.block(neverLanded)).toBe("unsettled");
    expect(await member.blobRows(neverLanded)).toBe(1);

    expect((await member.prune()).deleted.committee_blocks).toBe(1);
    expect(await member.block(neverLanded)).toBe("gone");
    expect(await member.blobRows(neverLanded)).toBe(0);
  });

  it("deletes a blob three blocks share in the step that deletes all three", async () => {
    const member = await openRetentionChain({ periods: SHORT_PERIODS });
    const neverLanded = landingHeader(member.chain.nextSlot(), "shared");
    // Past the horizon, both in the step's first page of expired blocks.
    const expired = [landingHeader(1, "shared"), landingHeader(2, "shared")];
    await member.sign(neverLanded);
    for (const header of expired) await member.hold(header);
    expect(await member.blobRows(neverLanded)).toBe(3);
    await member.forwardEmpty(1 + SIM_K);

    expect((await member.prune()).deleted.committee_blocks).toBe(3);
    expect(await member.blobRows(neverLanded)).toBe(0);
    expect(member.file(neverLanded)).toBe(false);
  });

  it("keeps a shared file when only some of its blocks expire in one page", async () => {
    const member = await openRetentionChain({ periods: SHORT_PERIODS });
    const expired = [landingHeader(1, "shared"), landingHeader(2, "shared")];
    const young = landingHeader(member.chain.nextSlot(), "shared");
    for (const header of [...expired, young]) await member.hold(header);
    await member.forwardEmpty(1 + SIM_K);

    expect((await member.prune()).deleted.committee_blocks).toBe(2);
    expect(await member.blobRows(young)).toBe(1);
    expect(member.file(young)).toBe(true);
  });

  it("keeps the file of a blob a hold committed during the step names", async () => {
    let duringStep = async (): Promise<void> => undefined;
    const member = await openRetentionChain({
      wrap: (hook) => ({
        ...hook,
        apply: async (context) => {
          await duringStep();
          return hook.apply(context);
        },
      }),
    });
    const slot = member.chain.nextSlot();
    const deleted = landingHeader(slot, "shared");
    const held = landingHeader(slot + 100, "shared");
    await member.sign(deleted);
    await member.forwardEmpty(1 + SIM_K);
    duringStep = async () => {
      duringStep = async () => undefined;
      await member.sign(held);
    };

    expect((await member.prune()).deleted.committee_blocks).toBe(1);
    expect(await member.block(deleted)).toBe("gone");
    expect(await member.block(held)).toBe("unsettled");
    expect(await member.blobRows(held)).toBe(1);
    expect(member.file(held)).toBe(true);
  });

  it("keeps the file of a blob isNamed names, and deletes the block's rows", async () => {
    let named = Buffer.alloc(0);
    const member = await openRetentionChain({
      isNamed: (blobId) => blobId.equals(named),
    });
    const neverLanded = landingHeader(member.chain.nextSlot());
    named = Buffer.from(daBlobId(neverLanded.blob));
    await member.sign(neverLanded);
    await member.forwardEmpty(1 + SIM_K);

    expect((await member.prune()).deleted.committee_blocks).toBe(1);
    expect(await member.block(neverLanded)).toBe("gone");
    expect(await member.blobRows(neverLanded)).toBe(0);
    expect(member.file(neverLanded)).toBe(true);
  });
});

describe("the floor", () => {
  it("holds no boundary while the store is not replaying", async () => {
    const member = await openRetentionChain();
    const slot = member.chain.nextSlot();
    await member.sign(landingHeader(slot));
    await member.forwardEmpty(SIM_K + 3);
    const retained = await member.retainedBoundary();
    expect(retained).toBeGreaterThan(slot);

    const step = await member.prune();
    expect(step.prunedThroughSlot).toBe(retained);
    expect(step.floorLags).toEqual([]);
    expect(step.deleted.committee_blocks).toBe(1);
  });

  it("holds no boundary while rebuilding when every block is settled", async () => {
    const member = await openRetentionChain();
    await member.hold(landingHeader(1));
    await member.forwardEmpty(1 + SIM_K);
    await member.rebuild();
    const retained = await member.retainedBoundary();

    const step = await member.prune();
    expect(step.prunedThroughSlot).toBe(retained);
    expect(step.floorLags).toEqual([]);
  });

  it("holds the boundary at the oldest unsettled block while rebuilding, across a restart, so the header that landed keeps its block once the replay ends", async () => {
    const member = await openRetentionChain();
    const slot = member.chain.nextSlot();
    const landed = landingHeader(slot);
    const neverLanded = landingHeader(slot + 3);
    const backfilled = landingHeader(1);
    await member.sign(landed);
    await member.sign(neverLanded);
    await member.hold(backfilled);
    const { refs } = await member.land([nodeOutput(landed)]);
    // Spent above its block_slot: a boundary past the spend would drop the
    // node row while the hook is skipped.
    expect(await member.forward([], refs)).toBeGreaterThan(slot);
    await member.forwardEmpty(SIM_K + 2);

    await member.rebuild();
    const retained = await member.retainedBoundary();
    expect(retained).toBeGreaterThan(slot);
    const held = {
      prunedThroughSlot: slot,
      floorLags: [{ floor: UNSETTLED_FLOOR, lagSlots: retained - slot }],
    };
    expect(await member.prune()).toMatchObject(held);
    await member.restart();
    expect(await member.prune()).toMatchObject(held);
    expect(await member.block(landed)).toBe("unsettled");
    expect(await member.block(neverLanded)).toBe("unsettled");

    await member.endReplay();
    const step = await member.prune();
    expect(step.prunedThroughSlot).toBe(retained);
    expect(step.floorLags).toEqual([]);
    expect(step.deleted.committee_blocks).toBe(1);
    expect(await member.block(landed)).toBe("landed");
    expect(member.file(landed)).toBe(true);
    expect(await member.block(neverLanded)).toBe("gone");
    expect(member.file(neverLanded)).toBe(false);
    expect(await member.block(backfilled)).toBe("landed");
  });
});

describe("a step that stops", () => {
  /** The statements the hook makes in a step over the three blocks below. */
  const STEP_STATEMENTS = 9;

  type StopPoint = Readonly<
    { beforeStatement: number } | { afterHook: true } | { never: true }
  >;

  /**
   * A member holding a block whose header landed, one whose header never
   * did, both at or below the boundary, and one past the horizon; its first
   * prune step stops at `point`.
   */
  const openStopping = async (point: StopPoint) => {
    const seen = { statements: 0 };
    let first = true;
    const member = await openRetentionChain({
      periods: SHORT_PERIODS,
      wrap: (hook) => ({
        ...hook,
        apply: async (context) => {
          if (!first) return hook.apply(context);
          first = false;
          const deleted = await hook.apply({
            ...context,
            tx: watchedTx(context.tx, (statement) => {
              seen.statements = statement;
              if (
                "beforeStatement" in point &&
                statement === point.beforeStatement
              )
                throw new Stop(`stopped before statement ${statement}`);
            }),
          });
          if ("afterHook" in point) throw new Stop("stopped after the hook");
          return deleted;
        },
      }),
    });
    const slot = member.chain.nextSlot();
    const headers = {
      landed: landingHeader(slot),
      neverLanded: landingHeader(slot + 1),
      expired: landingHeader(1),
    };
    await member.sign(headers.landed);
    await member.sign(headers.neverLanded);
    await member.hold(headers.expired);
    await member.land([nodeOutput(headers.landed)]);
    await member.forwardEmpty(SIM_K + 1);
    return { member, seen, headers };
  };

  type Stopping = Awaited<ReturnType<typeof openStopping>>;

  const expectSettled = async ({ member, headers }: Stopping) => {
    expect(await member.block(headers.landed)).toBe("landed");
    expect(member.file(headers.landed)).toBe(true);
    expect(await member.block(headers.neverLanded)).toBe("gone");
    expect(await member.block(headers.expired)).toBe("gone");
    expect(member.file(headers.neverLanded)).toBe(false);
    expect(member.file(headers.expired)).toBe(false);
  };

  it("settles one block and deletes two in a step that does not stop", async () => {
    const stopping = await openStopping({ never: true });
    expect((await stopping.member.prune()).deleted.committee_blocks).toBe(2);
    expect(stopping.seen.statements).toBe(STEP_STATEMENTS);
    await expectSettled(stopping);
  });

  it.each<Readonly<{ at: string; point: StopPoint }>>([
    ...Array.from({ length: STEP_STATEMENTS }, (_, index) => ({
      at: `before statement ${(index + 1).toString()}`,
      point: { beforeStatement: index + 1 },
    })),
    { at: "after the hook", point: { afterHook: true } },
  ])(
    "leaves every block row as it was when the step stops $at, and a step after a restart finishes",
    async ({ point }) => {
      const stopping = await openStopping(point);
      const { member, headers } = stopping;
      await expect(member.prune()).rejects.toBeInstanceOf(Stop);
      expect(await member.block(headers.landed)).toBe("unsettled");
      expect(await member.block(headers.neverLanded)).toBe("unsettled");
      expect(await member.block(headers.expired)).toBe("landed");
      expect(await member.blobRows(headers.neverLanded)).toBe(1);
      expect(await member.blobRows(headers.expired)).toBe(1);
      expect(member.file(headers.landed)).toBe(true);
      if ("afterHook" in point)
        expect([
          member.file(headers.neverLanded),
          member.file(headers.expired),
        ]).toEqual([false, false]);

      await member.restart();
      expect((await member.prune()).deleted.committee_blocks).toBe(2);
      await expectSettled(stopping);
    },
  );
});
