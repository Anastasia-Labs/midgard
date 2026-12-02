/**
 * The installed `unusedScriptWitness` cursor actuator: complete replay
 * detects the fault, the port prepares an artifact, and the cursor
 * adapter drives every one of the 24 roles from a genuine Init to the proof
 * token across an emulated restart after each broadcast, for an accepted and
 * an admitted forced subject carrying an unused witness; the block is then
 * removed. An honest forced rejection of an admitted subject, with the
 * verdict the node's classifier writes, yields no detection.
 */

import { describe, expect, it } from "vitest";

import { UNUSED_SCRIPT_WITNESS_DIRECT_WALK } from "../src/unused-script-witness/workflow.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  registerDirectWalkInstalledCases,
  replayOverPredecessor,
} from "./support/direct-walk-installed-lifecycle-cases.js";
import {
  machineForcedVerdict,
  plutusScript,
  setupIntegrityScenario,
} from "./support/script-integrity-hash-mismatch-emulator.subject.js";
import {
  admissibleForcedWith,
  everyPurposeWith,
  holdingNativeScript,
} from "./support/unused-script-witness-emulator.subject.js";

describe("unusedScriptWitness installed cursor actuator", () => {
  registerDirectWalkInstalledCases(
    {
      walk: UNUSED_SCRIPT_WITNESS_DIRECT_WALK,
      setupScenario: setupIntegrityScenario,
      predecessor: inputsOf,
    },
    [
      {
        name: "accepted unused Plutus witness",
        shape: everyPurposeWith([plutusScript(16)]),
        source: { kind: "normal" as const },
      },
      {
        name: "admitted forced acceptance with an unused native witness",
        shape: admissibleForcedWith([holdingNativeScript(3)]),
        source: { kind: "forced" as const, verdict: "ForcedTxValid" as const },
      },
    ],
  );

  it("detects nothing in an honest forced UnusedScriptWitness rejection", async () => {
    const h = await makeDirectWalkHarness(UNUSED_SCRIPT_WITNESS_DIRECT_WALK);
    const shape = admissibleForcedWith([holdingNativeScript(3)]);
    // The verdict the node's classifier writes for this subject.
    const verdict = await machineForcedVerdict(shape);
    expect(verdict).toStrictEqual({
      ForcedTxInvalid: {
        reason: { UnusedScriptWitness: { script_index: 0n } },
      },
    });
    const scenario = await setupIntegrityScenario({
      harness: h,
      shape,
      source: { kind: "forced", verdict },
    });
    const decision = await replayOverPredecessor(
      UNUSED_SCRIPT_WITNESS_DIRECT_WALK,
      scenario,
      inputsOf(shape),
    );
    expect(decision.detections).toStrictEqual([]);
  }, 600_000);
});
