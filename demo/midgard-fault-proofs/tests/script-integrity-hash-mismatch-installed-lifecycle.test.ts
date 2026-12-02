/**
 * The installed `scriptIntegrityHashMismatch` family's replay: an honest
 * forced rejection, with the verdict the node's classifier writes, yields no
 * detection.
 */

import { describe, expect, it } from "vitest";

import { SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK } from "../src/script-integrity-hash-mismatch/workflow.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  replayOverPredecessor,
} from "./support/direct-walk-installed-lifecycle-cases.js";
import {
  honestForcedShape,
  machineForcedVerdict,
  setupIntegrityScenario,
  WRONG_HASH,
} from "./support/script-integrity-hash-mismatch-emulator.subject.js";

describe("scriptIntegrityHashMismatch installed replay", () => {
  it("detects nothing in an honest forced ScriptIntegrityHashMismatch rejection", async () => {
    const h = await makeDirectWalkHarness(
      SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK,
    );
    const shape = honestForcedShape(WRONG_HASH);
    // The verdict the node's classifier writes for this subject.
    const verdict = await machineForcedVerdict(shape);
    expect(verdict).toStrictEqual({
      ForcedTxInvalid: { reason: "ScriptIntegrityHashMismatch" },
    });
    const scenario = await setupIntegrityScenario({
      harness: h,
      shape,
      source: { kind: "forced", verdict },
    });
    const decision = await replayOverPredecessor(
      SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK,
      scenario,
      inputsOf(shape),
    );
    expect(decision.detections).toStrictEqual([]);
  }, 600_000);
});
