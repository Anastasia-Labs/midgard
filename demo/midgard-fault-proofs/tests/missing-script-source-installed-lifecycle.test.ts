/**
 * The installed `missingScriptSource` family's replay: the node's own forced
 * ScriptSourceMissing rejection, committed after the anchor that carries its
 * predecessor ledger, yields no detection.
 */

import { screenMidgardForcedTxAdmission } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import { MISSING_SCRIPT_SOURCE_DIRECT_WALK } from "../src/missing-script-source/workflow.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  replayOverPredecessor,
} from "./support/direct-walk-installed-lifecycle-cases.js";
import {
  buildMissingRedeemerSubject,
  honestForcedObserverShape,
  machineForcedVerdict,
  plutusScript,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";
import { scriptSourceMissingVerdict } from "./support/missing-script-source-emulator.js";

/** An admissible forced transaction: a signed key-locked spend whose only
 * observer is sourced from a reference input and which carries no
 * redeemer. */
const FORCED_SOURCED = honestForcedObserverShape(5);

describe("missingScriptSource installed replay", () => {
  it("commits a forced transaction the admission screen accepts", () => {
    expect(
      screenMidgardForcedTxAdmission(
        buildMissingRedeemerSubject(FORCED_SOURCED).nativeTx,
      ),
    ).toBeNull();
  });

  it("detects nothing in the node's own forced ScriptSourceMissing rejection", async () => {
    const h = await makeDirectWalkHarness(MISSING_SCRIPT_SOURCE_DIRECT_WALK);
    const shape = {
      ...honestForcedObserverShape(5),
      observers: [{ script: plutusScript(5), witness: false, redeemer: false }],
      reference: [],
    };
    const verdict = scriptSourceMissingVerdict(2n, 0n);
    await expect(machineForcedVerdict(shape)).resolves.toStrictEqual(verdict);
    const scenario = await setupMissingRedeemerScenario({
      harness: h,
      shape,
      source: { kind: "forced", verdict },
    });
    const decision = await replayOverPredecessor(
      MISSING_SCRIPT_SOURCE_DIRECT_WALK,
      scenario,
      inputsOf(shape),
    );
    expect(decision.detections).toStrictEqual([]);
  }, 600_000);
});
