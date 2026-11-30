import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import {
  admitNonExistentInputForcedArtifact,
  nonExistentInputForcedArtifact,
} from "../src/non-existent-input/artifact.js";
import { prepareNonExistentInputWrongfulRejection } from "../src/non-existent-input/wrongful-rejection.js";
import { classifyCanonicalBlockViolations } from "../src/workflow/classification.classify-canonical-block-violations.js";
import { NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.detect-double-withdraws.js";
import { absentInputForcedReplayFixture } from "./support/absent-input-forced-replay-fixture.js";

const fixture = absentInputForcedReplayFixture({
  placement: "spend",
  sourceId: "test/non-existent-input-retained-da",
});

describe("nonExistentInput installed forced replay", () => {
  it("uses the forced event pre-state after an earlier forced spend", async () => {
    const { evidence, context, predecessor } = await fixture(true, 0n, true);
    expect(evidence.header.prevUtxosRoot).not.toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
    expect(
      (
        await NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY.replay(
          evidence,
          context,
        )
      ).detections,
    ).toHaveLength(0);
    await expect(
      prepareNonExistentInputWrongfulRejection({
        block: evidence,
        forcedIndex: 1,
        predecessor,
      }),
    ).rejects.toThrow(/honest/);
  });

  it.each([0n, -1n, 1n])(
    "classifies exact committed index %s and readmits after JSON restart",
    async (index) => {
      const { evidence, context, predecessor } = await fixture(true, index);
      const decision =
        await NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY.replay(
          evidence,
          context,
        );
      expect(decision.detections).toHaveLength(1);
      expect(decision.detections[0]!.violationId).toBe(
        "non-existent-input-wrongful-rejection",
      );
      const classification = await classifyCanonicalBlockViolations({
        evidence,
        detections: decision.detections,
        minimumConfirmationDepth: 1,
      });
      expect(classification.decision).toBe("fault_detected");
      const prepared = await prepareNonExistentInputWrongfulRejection({
        block: evidence,
        forcedIndex: 0,
        predecessor,
      });
      expect(
        await admitNonExistentInputForcedArtifact(
          JSON.parse(JSON.stringify(nonExistentInputForcedArtifact(prepared))),
        ),
      ).toEqual(prepared);
    },
  );
  it("refuses an honest missing-input rejection and missing prior ledger", async () => {
    const honest = await fixture(false, 0n);
    expect(
      (
        await NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY.replay(
          honest.evidence,
          honest.context,
        )
      ).detections,
    ).toHaveLength(0);
    await expect(
      prepareNonExistentInputWrongfulRejection({
        block: honest.evidence,
        forcedIndex: 0,
        predecessor: honest.predecessor,
      }),
    ).rejects.toThrow(/honest/);
    const wrong = await fixture(true, 0n);
    await expect(
      prepareNonExistentInputWrongfulRejection({
        block: wrong.evidence,
        forcedIndex: 0,
      }),
    ).rejects.toThrow(/predecessor/);
  });
});
