import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import {
  admitNoReferenceInputForcedArtifact,
  noReferenceInputForcedArtifact,
} from "../src/no-reference-input/artifact.js";
import { prepareNoReferenceInputWrongfulRejection } from "../src/no-reference-input/wrongful-rejection.js";
import {
  admitNonExistentInputForcedArtifact,
  nonExistentInputForcedArtifact,
} from "../src/non-existent-input/artifact.js";
import { prepareNonExistentInputWrongfulRejection } from "../src/non-existent-input/wrongful-rejection.js";
import { classifyCanonicalBlockViolations } from "../src/workflow/classification.classify-canonical-block-violations.js";
import {
  NO_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY,
  NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY,
} from "../src/workflow/complete-replay.detect-double-withdraws.js";
import { absentInputForcedReplayFixture } from "./support/absent-input-forced-replay-fixture.js";

describe.each([
  {
    name: "noReferenceInput",
    placement: "reference" as const,
    sourceId: "test/no-reference-input-retained-da",
    violationId: "no-reference-input-wrongful-rejection",
    replay: NO_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY,
    prepare: prepareNoReferenceInputWrongfulRejection,
    artifact: noReferenceInputForcedArtifact,
    admit: admitNoReferenceInputForcedArtifact,
  },
  {
    name: "nonExistentInput",
    placement: "spend" as const,
    sourceId: "test/non-existent-input-retained-da",
    violationId: "non-existent-input-wrongful-rejection",
    replay: NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY,
    prepare: prepareNonExistentInputWrongfulRejection,
    artifact: nonExistentInputForcedArtifact,
    admit: admitNonExistentInputForcedArtifact,
  },
])(
  "$name installed forced replay",
  ({ placement, sourceId, violationId, replay, prepare, artifact, admit }) => {
    const fixture = absentInputForcedReplayFixture({ placement, sourceId });

    it("uses the forced event pre-state after an earlier forced spend", async () => {
      const { evidence, context, predecessor } = await fixture(true, 0n, true);
      expect(evidence.header.prevUtxosRoot).not.toBe(
        SDK.EMPTY_MERKLE_TREE_ROOT,
      );
      expect((await replay.replay(evidence, context)).detections).toHaveLength(
        0,
      );
      await expect(
        prepare({ block: evidence, forcedIndex: 1, predecessor }),
      ).rejects.toThrow(/honest/);
    });

    it.each([0n, -1n, 1n])(
      "classifies exact committed index %s and readmits after JSON restart",
      async (index) => {
        const { evidence, context, predecessor } = await fixture(true, index);
        const decision = await replay.replay(evidence, context);
        expect(decision.detections).toHaveLength(1);
        expect(decision.detections[0]!.violationId).toBe(violationId);
        const classification = await classifyCanonicalBlockViolations({
          evidence,
          detections: decision.detections,
          minimumConfirmationDepth: 1,
        });
        expect(classification.decision).toBe("fault_detected");
        const prepared = await prepare({
          block: evidence,
          forcedIndex: 0,
          predecessor,
        });
        expect(
          await admit(JSON.parse(JSON.stringify(artifact(prepared as never)))),
        ).toEqual(prepared);
      },
    );

    it("refuses an honest missing-input rejection and missing prior ledger", async () => {
      const honest = await fixture(false, 0n);
      expect(
        (await replay.replay(honest.evidence, honest.context)).detections,
      ).toHaveLength(0);
      await expect(
        prepare({
          block: honest.evidence,
          forcedIndex: 0,
          predecessor: honest.predecessor,
        }),
      ).rejects.toThrow(/honest/);
      const wrong = await fixture(true, 0n);
      await expect(
        prepare({ block: wrong.evidence, forcedIndex: 0 }),
      ).rejects.toThrow(/predecessor/);
    });
  },
);
