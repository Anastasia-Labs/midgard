import { existsSync } from "node:fs";
import { readFile, rm } from "node:fs/promises";
import { join } from "node:path";

import { afterAll, afterEach, describe, expect, it } from "vitest";

import {
  drillDirectories,
  stackDrill,
} from "./honest-successor.stack-drill.test-support.js";
import {
  closeServers,
  faultHold,
  headerOn,
  honestOperator,
  operator2,
} from "./honest-successor.test-support.js";

afterAll(() =>
  Promise.all(
    drillDirectories.map((path) => rm(path, { recursive: true, force: true })),
  ),
);
afterEach(closeServers);

describe("stack successor after the committee attests at commit", () => {
  describe("a node waiting for a committed block's data", () => {
    it("does not count missing data as a refusal to extend a faulty block", async () => {
      const drill = await stackDrill();
      const port = drill.port();
      await port.afterFaultLanded();
      await drill.observedHold("awaiting_da");
      drill.appoints(operator2, 9);
      drill.appoints(honestOperator, 11);
      drill.removed(13);
      await expect(port.commit(drill.correction)).rejects.toThrow(
        /never reported landed_block_invalid/u,
      );
      expect(existsSync(join(drill.directory, "refusal.json"))).toBe(false);
    });

    it("keeps the exercised stage when our node also held the fault invalid", async () => {
      const drill = await stackDrill();
      const port = drill.port();
      await port.afterFaultLanded();
      await drill.observedHold("awaiting_da");
      drill.node.readyz = faultHold(drill.fault.headerHash);
      await drill.observedHold();
      drill.appoints(operator2, 9);
      drill.appoints(honestOperator, 11);
      drill.removed(13);
      drill.node.readyz = { ready: true, reasons: [] };
      await drill.commits(
        await headerOn(drill.predecessor.headerHash, honestOperator, 3n),
        [drill.sent[0]!.txId],
      );
      await expect(port.commit(drill.correction)).resolves.toMatchObject({
        stage: { successorStage: "exercised" },
      });
    });
  });

  describe("the tail of a committed fault", () => {
    const heldFault = async () => {
      const drill = await stackDrill({ startSlot: 13 });
      const port = drill.port();
      await port.afterFaultLanded();
      drill.appoints(operator2, 9);
      drill.node.readyz = faultHold(drill.fault.headerHash);
      await drill.observedHold();
      return { drill, port };
    };
    const successorCommitted = async (
      drill: Awaited<ReturnType<typeof stackDrill>>,
    ) => {
      drill.node.readyz = { ready: true, reasons: [] };
      const ours = await headerOn(
        drill.predecessor.headerHash,
        honestOperator,
        3n,
      );
      await drill.commits(ours, [drill.sent[0]!.txId]);
      return ours;
    };
    const faultTail = async (drill: Awaited<ReturnType<typeof stackDrill>>) =>
      JSON.parse(
        await readFile(join(drill.directory, "fault-tail.json"), "utf8"),
      ) as unknown;

    it("measures the operator shift from the hold through removal", async () => {
      const { drill, port } = await heldFault();
      drill.appoints(honestOperator, 14);
      drill.removed(20);
      const ours = await successorCommitted(drill);
      await expect(port.commit(drill.correction)).resolves.toMatchObject({
        successor: { headerHash: ours.headerHash },
        stage: { successorStage: "exercised" },
      });
      expect(await faultTail(drill)).toMatchObject({
        toMs: drill.at(20),
        ourShifts: [{ startTime: drill.at(14), endTime: drill.at(19) }],
        removal: {
          txHash: drill.correction.removalTxHash,
          slot: 20,
          atMs: drill.at(20),
        },
        measured: {
          faultCommitToConvictionMs: drill.at(20) - drill.at(10),
          faultCommitToOurNextShiftMs: drill.at(14) - drill.at(10),
        },
      });
    });

    it("records an attested fault removed before our first shift, with the watcher's removal as evidence", async () => {
      const { drill, port } = await heldFault();
      drill.removed(14);
      drill.appoints(honestOperator, 16);
      const ours = await successorCommitted(drill);
      const notReached = {
        successorStage: "not-reached-fault-removed-before-our-shift",
        successorStageEvidence: {
          removal: {
            txHash: drill.correction.removalTxHash,
            slot: 14,
            atMs: drill.at(14),
          },
          ourFirstShiftStartMs: drill.at(16),
          operator2ShiftEndMs: drill.at(14),
        },
      };
      await expect(port.commit(drill.correction)).resolves.toMatchObject({
        successor: { headerHash: ours.headerHash },
        stage: notReached,
      });
      expect(
        JSON.parse(
          await readFile(join(drill.directory, "refusal.json"), "utf8"),
        ),
      ).toMatchObject({ stage: notReached });
      expect(await faultTail(drill)).toMatchObject({
        ourShifts: [],
        measured: { faultCommitToConvictionMs: drill.at(14) - drill.at(10) },
      });
    });

    it("ends the tail where an attested fault left the queue, without the watcher's removal, and proves no removal", async () => {
      const { drill, port } = await heldFault();
      // Another transaction than the watcher's removal spent the attested
      // output at slot 14; our shift from slot 16 came after the fault left.
      drill.removed(14, { by: "cd".repeat(32) });
      drill.appoints(honestOperator, 16);
      await successorCommitted(drill);
      const failure = port.commit(drill.correction);
      await expect(failure).rejects.toThrow(
        /had no shift while the fault .* was the tail/u,
      );
      await expect(failure).rejects.toThrow(
        /no output of the fault spent by the watcher's removal/u,
      );
      expect(await faultTail(drill)).toMatchObject({
        toMs: drill.at(14),
        ourShifts: [],
        removal: null,
        measured: { faultCommitToConvictionMs: null },
      });
    });
  });
});
