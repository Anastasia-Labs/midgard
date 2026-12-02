/**
 * The installed `missingScriptSource` cursor actuator: complete replay
 * detects the fault, the port prepares an artifact, and the cursor
 * adapter drives every one of the 37 roles from a genuine Init to the proof
 * token across an emulated restart after each broadcast; the block is then
 * removed. The node's own forced ScriptSourceMissing rejection, committed
 * after the anchor that carries its predecessor ledger, yields no detection.
 */

import { screenMidgardForcedTxAdmission } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import { MISSING_SCRIPT_SOURCE_DIRECT_WALK } from "../src/missing-script-source/workflow.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  registerDirectWalkInstalledCases,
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

describe("missingScriptSource installed cursor actuator", () => {
  it("commits a forced transaction the admission screen accepts", () => {
    expect(
      screenMidgardForcedTxAdmission(
        buildMissingRedeemerSubject(FORCED_SOURCED).nativeTx,
      ),
    ).toBeNull();
  });

  registerDirectWalkInstalledCases(
    {
      walk: MISSING_SCRIPT_SOURCE_DIRECT_WALK,
      setupScenario: setupMissingRedeemerScenario,
      predecessor: inputsOf,
    },
    [
      {
        name: "accepted observer with no source",
        shape: {
          observers: [
            { script: plutusScript(1), witness: false, redeemer: true },
            { script: plutusScript(2), redeemer: true },
          ],
        },
        source: { kind: "normal" as const },
      },
      {
        name: "forced ScriptSourceMissing on a reference-sourced observer",
        shape: FORCED_SOURCED,
        source: {
          kind: "forced" as const,
          verdict: scriptSourceMissingVerdict(2n, 0n),
        },
      },
    ],
  );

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
