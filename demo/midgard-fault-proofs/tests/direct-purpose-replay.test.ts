import { expect, it } from "vitest";

import {
  type DirectPurposeScan,
  visitDirectSources,
} from "../src/direct-purpose-family/replay.js";
import type { DirectScriptMaterial } from "../src/direct-script-derivation/material.js";
import { buildDirectSourceIndexEvidence } from "../src/direct-script-derivation/source-index.js";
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

it.each([false, true])(
  "reopens a changed witness after a direct-source visit (interrupted %s)",
  async (interrupt) => {
    const { reconstruction: current } = await block(true);
    const seen: DirectScriptMaterial[] = [];
    const scan: DirectPurposeScan = {
      findings: () => [],
      visit: async (source) => {
        const material = await source.open();
        const index = await buildDirectSourceIndexEvidence(material);
        const [hash] = index.selected.keys();
        expect((await index.lookup(hash!)).selected?.script_hash).toBe(hash);
        expect((await index.lookup("ff".repeat(28))).selected).toBeNull();
        seen.push(material);
        if (interrupt && seen.length === 2) throw new Error("visit stopped");
      },
    };
    const visit = visitDirectSources({ current }, [scan, scan]);
    if (interrupt) await expect(visit).rejects.toThrow("visit stopped");
    else await visit;
    expect(seen).toHaveLength(2);
    const material = seen[0]!;
    const before = await buildDirectSourceIndexEvidence(material);
    const witness = material.fields[6]![0]!;
    witness[witness.length - 1] = witness[witness.length - 1]! ^ 1;
    const after = await buildDirectSourceIndexEvidence(material);
    expect([...after.selected.keys()]).not.toEqual([...before.selected.keys()]);
  },
);
