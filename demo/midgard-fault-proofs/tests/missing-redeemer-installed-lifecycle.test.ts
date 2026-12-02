/**
 * The installed `missingRedeemer` cursor actuator: complete replay detects
 * the fault, the port prepares an artifact, and the cursor adapter
 * drives every one of the 39 roles from a genuine Init to the proof token
 * across an emulated restart after each broadcast; the block is then removed.
 * An honest forced rejection, committed after the anchor that carries its
 * predecessor ledger, yields no detection.
 */

import { describe, expect, it } from "vitest";

import { MISSING_REDEEMER_DIRECT_WALK } from "../src/missing-redeemer/index.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  registerDirectWalkInstalledCases,
  replayOverPredecessor,
} from "./support/direct-walk-installed-lifecycle-cases.js";
import {
  honestForcedObserverShape,
  nativeScript,
  plutusScript,
  redeemerMissingVerdict,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";

describe("missingRedeemer installed cursor actuator", () => {
  registerDirectWalkInstalledCases(
    {
      walk: MISSING_REDEEMER_DIRECT_WALK,
      setupScenario: setupMissingRedeemerScenario,
    },
    [
      {
        name: "accepted missing observer redeemer",
        shape: {
          observers: [
            { script: plutusScript(1), redeemer: false },
            { script: plutusScript(2), redeemer: true },
          ],
        },
        source: { kind: "normal" as const },
      },
      {
        name: "forced RedeemerMissing on a native observer",
        shape: { observers: [{ script: nativeScript(1n), redeemer: false }] },
        source: {
          kind: "forced" as const,
          verdict: redeemerMissingVerdict(2n, 0n),
        },
      },
    ],
  );

  it("detects nothing in an honest forced RedeemerMissing rejection", async () => {
    const h = await makeDirectWalkHarness(MISSING_REDEEMER_DIRECT_WALK);
    const shape = honestForcedObserverShape(5);
    const scenario = await setupMissingRedeemerScenario({
      harness: h,
      shape,
      source: { kind: "forced", verdict: redeemerMissingVerdict(2n, 0n) },
    });
    const decision = await replayOverPredecessor(
      MISSING_REDEEMER_DIRECT_WALK,
      scenario,
      inputsOf(shape),
    );
    expect(decision.detections).toStrictEqual([]);
  }, 600_000);
});
