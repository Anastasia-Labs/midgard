/**
 * The installed `missingRedeemer` family's replay: an honest forced
 * rejection, committed after the anchor that carries its predecessor ledger,
 * yields no detection.
 */

import { describe, expect, it } from "vitest";

import { MISSING_REDEEMER_DIRECT_WALK } from "../src/missing-redeemer/index.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  replayOverPredecessor,
} from "./support/direct-walk-installed-lifecycle-cases.js";
import {
  honestForcedObserverShape,
  redeemerMissingVerdict,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";

describe("missingRedeemer installed replay", () => {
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
