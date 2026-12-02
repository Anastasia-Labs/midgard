/**
 * The installed `unusedRedeemer` family's replay: the node's own forced
 * rejection of an admitted forced transaction, which carries no redeemer,
 * committed after the anchor that carries its predecessor ledger, yields no
 * detection.
 */

import { screenMidgardForcedTxAdmission } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import { UNUSED_REDEEMER_DIRECT_WALK } from "../src/unused-redeemer/index.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  replayOverPredecessor,
} from "./support/direct-walk-installed-lifecycle-cases.js";
import {
  buildMissingRedeemerSubject,
  honestForcedObserverShape,
  machineForcedVerdict,
  type MissingRedeemerSubjectShape,
  plutusScript,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";
import { scriptSourceMissingVerdict } from "./support/missing-script-source-emulator.js";

/** An admissible forced transaction: a signed key-locked spend whose only
 * observer has no source anywhere and which carries no redeemer. */
const FORCED_SOURCELESS: MissingRedeemerSubjectShape = {
  ...honestForcedObserverShape(5),
  observers: [{ script: plutusScript(5), witness: false, redeemer: false }],
  reference: [],
};

describe("unusedRedeemer installed replay", () => {
  it("commits a forced transaction the admission screen accepts", () => {
    expect(
      screenMidgardForcedTxAdmission(
        buildMissingRedeemerSubject(FORCED_SOURCELESS).nativeTx,
      ),
    ).toBeNull();
  });

  it("detects nothing in the node's own rejection of an admitted forced transaction", async () => {
    const h = await makeDirectWalkHarness(UNUSED_REDEEMER_DIRECT_WALK);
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
      UNUSED_REDEEMER_DIRECT_WALK,
      scenario,
      inputsOf(shape),
    );
    expect(decision.detections).toStrictEqual([]);
  }, 600_000);
});
