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

/**
 * A drill whose fault (committed at slot 10) the watcher removed at slot 11,
 * inside operator-2's shift (slots 9 to 14), with our node holding it until
 * then unless `held` is false. `appointment` is what the removal did to the
 * scheduler.
 */
const removedInShift = async (
  appointment: (drill: Awaited<ReturnType<typeof stackDrill>>) => void,
  successorSlot = 13,
  held = true,
) => {
  const drill = await stackDrill();
  const port = drill.port(undefined, { removalAppointsOurOperator: true });
  await port.afterFaultLanded();
  if (held) {
    drill.node.readyz = faultHold(drill.fault.headerHash);
    await drill.observedHold();
  }
  drill.appoints(honestOperator, 1);
  drill.appoints(operator2, 9);
  drill.removed(11);
  appointment(drill);
  drill.node.readyz = { ready: true, reasons: [] };
  const ours = await headerOn(drill.predecessor.headerHash, honestOperator, 3n);
  await drill.commits(ours, [drill.sent[0]!.txId], successorSlot);
  return { drill, port, ours };
};

/** The removal's upper validity bound, slot 13, starts our shift. */
const appointsOurOperator = (drill: Awaited<ReturnType<typeof stackDrill>>) =>
  drill.appoints(honestOperator, 13, {
    slot: 11,
    txHash: drill.correction.removalTxHash,
  });

describe("a fault removed while its operator is scheduled", () => {
  it("passes when the removal itself appoints our operator and our node commits under that appointment, before operator-2's shift would have ended", async () => {
    const { drill, port, ours } = await removedInShift(appointsOurOperator);
    const appointed = {
      successorStage: "appointed-by-fault-removal",
      successorStageEvidence: {
        removal: {
          txHash: drill.correction.removalTxHash,
          slot: 11,
          atMs: drill.at(11),
        },
        appointment: { operator: honestOperator, startTime: drill.at(13) },
        operator2ShiftEndMs: drill.at(14),
        successorCommittedMs: drill.at(13),
      },
    };
    await expect(port.commit(drill.correction)).resolves.toEqual({
      successor: expect.objectContaining({ headerHash: ours.headerHash }),
      stage: appointed,
    });
    expect(
      JSON.parse(await readFile(join(drill.directory, "refusal.json"), "utf8")),
    ).toMatchObject({ successor: ours.headerHash, stage: appointed });
  });

  // The watcher can remove a fault before our node, which has no turn in
  // operator-2's shift, reports that it holds it.
  it("passes a fault the watcher removed before our node reported its hold", async () => {
    const { drill, port, ours } = await removedInShift(
      appointsOurOperator,
      13,
      false,
    );
    await expect(port.commit(drill.correction)).resolves.toMatchObject({
      successor: { headerHash: ours.headerHash },
      stage: { successorStage: "appointed-by-fault-removal" },
    });
  });

  it("fails when the removal left the scheduler alone and our operator was appointed by a later refresh", async () => {
    const { drill, port } = await removedInShift(
      (drill) => drill.appoints(honestOperator, 14),
      15,
    );
    await expect(port.commit(drill.correction)).rejects.toThrow(
      /did not hand the queue to our operator.*made no scheduler appointment/u,
    );
  });

  it("fails when the removal appoints another operator", async () => {
    const { drill, port } = await removedInShift((drill) =>
      drill.appoints("b1".repeat(28), 13, {
        slot: 11,
        txHash: drill.correction.removalTxHash,
      }),
    );
    await expect(port.commit(drill.correction)).rejects.toThrow(
      /did not hand the queue to our operator.*not our operator/u,
    );
  });

  it("fails when the scheduler moved again before our node's successor", async () => {
    const { drill, port } = await removedInShift((drill) => {
      drill.appoints(honestOperator, 13, {
        slot: 11,
        txHash: drill.correction.removalTxHash,
        spentAt: 12,
      });
      drill.appoints(honestOperator, 12);
    }, 13);
    await expect(port.commit(drill.correction)).rejects.toThrow(
      /did not hand the queue to our operator.*was spent at slot 12/u,
    );
  });

  it("fails when our node's successor landed only after operator-2's shift would have ended", async () => {
    const { drill, port } = await removedInShift(
      (drill) =>
        drill.appoints(honestOperator, 13, {
          slot: 11,
          txHash: drill.correction.removalTxHash,
        }),
      14,
    );
    await expect(port.commit(drill.correction)).rejects.toThrow(
      /did not hand the queue to our operator.*waited for the shift's end/u,
    );
  });

  it("fails when the removal landed after operator-2's shift ended", async () => {
    const drill = await stackDrill();
    const port = drill.port(undefined, { removalAppointsOurOperator: true });
    await port.afterFaultLanded();
    drill.node.readyz = faultHold(drill.fault.headerHash);
    await drill.observedHold();
    drill.appoints(operator2, 9);
    drill.appoints(honestOperator, 14);
    drill.removed(20);
    drill.node.readyz = { ready: true, reasons: [] };
    const ours = await headerOn(
      drill.predecessor.headerHash,
      honestOperator,
      3n,
    );
    await drill.commits(ours, [drill.sent[0]!.txId]);
    await expect(port.commit(drill.correction)).rejects.toThrow(
      /did not hand the queue to our operator.*not inside operator-2's shift/u,
    );
  });
});
