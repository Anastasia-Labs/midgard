import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import {
  admitNoReferenceInputForcedArtifact,
  noReferenceInputForcedArtifact,
} from "../src/no-reference-input/artifact.js";
import { prepareNoReferenceInputWrongfulRejection } from "../src/no-reference-input/wrongful-rejection.js";
import { classifyCanonicalBlockViolations } from "../src/workflow/classification.classify-canonical-block-violations.js";
import { NO_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.detect-double-withdraws.js";
import { absentInputForcedReplayFixture } from "./support/absent-input-forced-replay-fixture.js";

const fixture = absentInputForcedReplayFixture({
  placement: "reference",
  sourceId: "test/no-reference-input-retained-da",
});

describe("noReferenceInput installed forced replay", () => {
  it("uses the forced event pre-state after an earlier forced spend", async () => {
    const { evidence, context, predecessor } = await fixture(true, 0n, true);
    expect(evidence.header.prevUtxosRoot).not.toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
    expect(
      (
        await NO_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY.replay(
          evidence,
          context,
        )
      ).detections,
    ).toHaveLength(0);
    await expect(
      prepareNoReferenceInputWrongfulRejection({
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
        await NO_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY.replay(
          evidence,
          context,
        );
      expect(decision.detections).toHaveLength(1);
      expect(decision.detections[0]!.violationId).toBe(
        "no-reference-input-wrongful-rejection",
      );
      const classification = await classifyCanonicalBlockViolations({
        evidence,
        detections: decision.detections,
        minimumConfirmationDepth: 1,
      });
      expect(classification.decision).toBe("fault_detected");
      const prepared = await prepareNoReferenceInputWrongfulRejection({
        block: evidence,
        forcedIndex: 0,
        predecessor,
      });
      expect(
        await admitNoReferenceInputForcedArtifact(
          JSON.parse(JSON.stringify(noReferenceInputForcedArtifact(prepared))),
        ),
      ).toEqual(prepared);
    },
  );
  it("refuses an honest missing-input rejection and missing prior ledger", async () => {
    const honest = await fixture(false, 0n);
    expect(
      (
        await NO_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY.replay(
          honest.evidence,
          honest.context,
        )
      ).detections,
    ).toHaveLength(0);
    await expect(
      prepareNoReferenceInputWrongfulRejection({
        block: honest.evidence,
        forcedIndex: 0,
        predecessor: honest.predecessor,
      }),
    ).rejects.toThrow(/honest/);
    const wrong = await fixture(true, 0n);
    await expect(
      prepareNoReferenceInputWrongfulRejection({
        block: wrong.evidence,
        forcedIndex: 0,
      }),
    ).rejects.toThrow(/predecessor/);
  });
});
