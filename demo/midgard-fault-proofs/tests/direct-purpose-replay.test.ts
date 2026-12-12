import { expect, it } from "vitest";

import { canonicalBlockEvidenceFromVerifiedPayload } from "../src/evidence/canonical-block-evidence.js";
import { createCompleteCanonicalReplayUnion } from "../src/workflow/complete-replay.create-complete-canonical-replay-union.js";
import {
  MISSING_REDEEMER_COMPLETE_CANONICAL_REPLAY,
  UNUSED_SCRIPT_WITNESS_COMPLETE_CANONICAL_REPLAY,
} from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import { authenticatedHeaderObservation } from "./helpers/canonical-block-evidence-fixture.js";
import {
  buildMissingRedeemerBlock,
  plutusScript,
} from "./support/missing-redeemer-emulator.subject.js";

const block = async (redeemer: boolean) => {
  const { block, headerHash } = await buildMissingRedeemerBlock({
    source: { kind: "normal" },
    shape: {
      observers: [{ script: plutusScript(1), redeemer }],
      witnesses: [plutusScript(2)],
    },
    ledger: [],
  });
  return canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation({
      header: block.header,
      headerHash,
    }),
    payloadEnvelopeCbor: block.reconstruction.payloadEnvelopeCbor,
    daProvenance: {
      trustClass: "public_or_permissionless_da",
      sourceId: "test/direct-purpose-replay",
      grade: "security",
    },
  });
};

it("keeps findings in catalogue order and independent across simultaneous replays", async () => {
  const replay = createCompleteCanonicalReplayUnion([
    UNUSED_SCRIPT_WITNESS_COMPLETE_CANONICAL_REPLAY,
    MISSING_REDEEMER_COMPLETE_CANONICAL_REPLAY,
  ]);
  const missing = await block(false);
  const supplied = await block(true);
  const violations = async (evidence: typeof missing) =>
    (await replay.replay(evidence, {})).detections.map(
      ({ violationId }) => violationId,
    );
  expect(
    await Promise.all([violations(missing), violations(supplied)]),
  ).toEqual([
    ["unused-script-witness", "redeemer-missing"],
    ["unused-script-witness"],
  ]);
});
