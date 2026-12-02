/**
 * The installed `unusedScriptWitness` family's replay: an honest forced
 * rejection of an admitted subject, with the verdict the node's classifier
 * writes, yields no detection.
 */

import { describe, expect, it } from "vitest";

import { UNUSED_SCRIPT_WITNESS_DIRECT_WALK } from "../src/unused-script-witness/workflow.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  replayOverPredecessor,
} from "./support/direct-walk-installed-lifecycle-cases.js";
import {
  machineForcedVerdict,
  setupIntegrityScenario,
} from "./support/script-integrity-hash-mismatch-emulator.subject.js";
import {
  admissibleForcedWith,
  holdingNativeScript,
} from "./support/unused-script-witness-emulator.subject.js";

describe("unusedScriptWitness installed replay", () => {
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
