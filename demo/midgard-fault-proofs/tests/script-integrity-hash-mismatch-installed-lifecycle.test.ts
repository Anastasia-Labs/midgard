/**
 * The installed `scriptIntegrityHashMismatch` cursor actuator: complete replay
 * detects the fault, the port prepares an artifact, and the cursor
 * adapter drives every one of the 21 roles from a genuine Init to the proof
 * token across an emulated restart after each broadcast, for an accepted and
 * a forced subject; the block is then removed. An honest forced rejection,
 * with the verdict the node's classifier writes, yields no detection.
 */

import { describe, expect, it } from "vitest";

import { SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK } from "../src/script-integrity-hash-mismatch/workflow.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  registerDirectWalkInstalledCases,
  replayOverPredecessor,
} from "./support/direct-walk-installed-lifecycle-cases.js";
import {
  expectedHash,
  honestForcedShape,
  machineForcedVerdict,
  plutusScript,
  rejectedFor,
  setupIntegrityScenario,
  WRONG_HASH,
} from "./support/script-integrity-hash-mismatch-emulator.subject.js";

describe("scriptIntegrityHashMismatch installed cursor actuator", () => {
  registerDirectWalkInstalledCases(
    {
      walk: SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK,
      setupScenario: setupIntegrityScenario,
    },
    [
      {
        name: "accepted wrong hash",
        shape: {
          observers: [{ script: plutusScript(1), redeemer: true }],
          integrity: WRONG_HASH,
        },
        source: { kind: "normal" as const },
      },
      {
        name: "forced false ScriptIntegrityHashMismatch",
        shape: {
          observers: [{ script: plutusScript(2), redeemer: true }],
          integrity: expectedHash("PlutusV3"),
        },
        source: rejectedFor("ScriptIntegrityHashMismatch"),
      },
    ],
  );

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
