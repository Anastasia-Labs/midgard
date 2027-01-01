/**
 * A forced rejection for a non-canonical resolved output is judged against
 * the ledger before its own event: an output an earlier valid forced
 * transaction of the same block created resolves there, and an input that
 * exists nowhere resolves no output.
 */
import { describe, expect, it } from "vitest";

import { detectResolvedOutputNonCanonicalCompleteReplay } from "../src/resolved-output-non-canonical/index.js";
import { eventKeyFingerprint } from "../src/transition-trace/reconstruct.transition-trace-reconstruction.js";
import { RESOLVED_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import { inputExistenceChronologyFixture } from "./helpers/input-existence-chronology-fixture.js";

const REJECTION = {
  InputSpentOutputNonCanonical: { source_kind: 0n, input_index: 0n },
};

const replay = async (
  scenario:
    | "forced_creator"
    | "prior_ledger_present_rejection"
    | "absent_input_rejection"
    | "normal_creator",
  rejectionReason?: typeof REJECTION,
) => {
  const fixture = await inputExistenceChronologyFixture(
    scenario,
    0,
    undefined,
    undefined,
    rejectionReason,
  );
  const { detections } =
    await RESOLVED_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY.replay(
      fixture.evidence,
      fixture.context,
    );
  const findings = await detectResolvedOutputNonCanonicalCompleteReplay({
    block: fixture.evidence,
    predecessor: fixture.predecessor,
  });
  return { fixture, detections, findings };
};

const targetPosition = (
  fixture: Awaited<ReturnType<typeof replay>>["fixture"],
) => {
  const target = fixture.evidence.reconstruction.forcedTransactions.findIndex(
    ({ value }) => value.tx_id === fixture.target.txId,
  );
  expect(target).toBeGreaterThanOrEqual(0);
  return BigInt(target);
};

describe("resolved-output-non-canonical event ledger", () => {
  it("convicts the rejection of a canonical output an earlier forced transaction created, opened at the rejected event's pre-state", async () => {
    const { fixture, detections, findings } = await replay(
      "forced_creator",
      REJECTION,
    );
    expect(
      detections.map(({ violationId, position }) => ({
        violationId,
        position,
      })),
    ).toEqual([
      {
        violationId: "resolved-output-non-canonical",
        position: targetPosition(fixture),
      },
    ]);
    expect(fixture.targetPreRoot).not.toBe(
      fixture.evidence.header.prevUtxosRoot,
    );
    expect(findings.map(({ resolved }) => resolved.priorRoot)).toEqual([
      fixture.targetPreRoot,
    ]);
  });

  it("convicts the rejection of a canonical output the predecessor ledger holds", async () => {
    const { fixture, detections, findings } = await replay(
      "prior_ledger_present_rejection",
      REJECTION,
    );
    expect(
      detections.map(({ violationId, position }) => ({
        violationId,
        position,
      })),
    ).toEqual([
      {
        violationId: "resolved-output-non-canonical",
        position: targetPosition(fixture),
      },
    ]);
    expect(findings.map(({ resolved }) => resolved.priorRoot)).toEqual([
      fixture.targetPreRoot,
    ]);
  });

  it("finds nothing for a rejection whose input exists nowhere", async () => {
    const { detections } = await replay("absent_input_rejection", REJECTION);
    expect(detections).toEqual([]);
  });

  it("finds nothing for an accepted spend of a canonical output created earlier in the block", async () => {
    const { detections } = await replay("normal_creator");
    expect(detections).toEqual([]);
  });

  it("refuses an event whose step mapping names another event's step", async () => {
    const { fixture } = await replay("forced_creator", REJECTION);
    const { reconstruction } = fixture.evidence;
    const forced = reconstruction.forcedTransactions;
    const target = forced[Number(targetPosition(fixture))]!;
    const creator = forced.find(({ key }) => key !== target.key)!;
    const fingerprint = (key: typeof target.key) =>
      eventKeyFingerprint({ ForcedTransactionEventKey: { tx_order_id: key } });
    const eventToStepByFingerprint = new Map(
      reconstruction.eventToStepByFingerprint,
    );
    eventToStepByFingerprint.set(
      fingerprint(target.key),
      eventToStepByFingerprint.get(fingerprint(creator.key))!,
    );
    await expect(
      detectResolvedOutputNonCanonicalCompleteReplay({
        block: {
          ...fixture.evidence,
          reconstruction: { ...reconstruction, eventToStepByFingerprint },
        },
        predecessor: fixture.predecessor,
      }),
    ).rejects.toThrow("authenticated event has no transition-step mapping");
  });
});
