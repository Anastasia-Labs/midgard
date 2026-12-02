/**
 * The installed `unusedRedeemer` cursor actuator: complete replay
 * detects the fault, the port prepares an artifact, and the cursor
 * adapter drives every one of the 25 roles from a genuine Init to the proof
 * token across an emulated restart after each broadcast; the block is then
 * removed. The node's own forced rejection of an admitted forced transaction,
 * which carries no redeemer, committed after the anchor that carries its
 * predecessor ledger, yields no detection.
 */

import { screenMidgardForcedTxAdmission } from "@al-ft/midgard-core";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { UNUSED_REDEEMER_DIRECT_WALK } from "../src/unused-redeemer/index.js";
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
  type MissingRedeemerSubjectShape,
  plutusScript,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";
import { scriptSourceMissingVerdict } from "./support/missing-script-source-emulator.js";
import { unusedRedeemerVerdict } from "./support/unused-redeemer-emulator.js";

/** An admissible forced transaction: a signed key-locked spend whose only
 * observer has no source anywhere and which carries no redeemer. */
const FORCED_SOURCELESS: MissingRedeemerSubjectShape = {
  ...honestForcedObserverShape(5),
  observers: [{ script: plutusScript(5), witness: false, redeemer: false }],
  reference: [],
};

describe("unusedRedeemer installed cursor actuator", () => {
  it("commits a forced transaction the admission screen accepts", () => {
    expect(
      screenMidgardForcedTxAdmission(
        buildMissingRedeemerSubject(FORCED_SOURCELESS).nativeTx,
      ),
    ).toBeNull();
  });

  registerDirectWalkInstalledCases(
    {
      walk: UNUSED_REDEEMER_DIRECT_WALK,
      setupScenario: setupMissingRedeemerScenario,
      predecessor: inputsOf,
    },
    [
      {
        name: "accepted redeemer with no purpose",
        shape: {
          observers: [{ script: plutusScript(1), redeemer: true }],
          paddingRedeemers: [Buffer.from(Data.to(0n), "hex")],
        },
        source: { kind: "normal" as const },
      },
      {
        name: "forced UnusedRedeemer past an empty redeemer field",
        shape: FORCED_SOURCELESS,
        source: {
          kind: "forced" as const,
          verdict: unusedRedeemerVerdict(0n),
        },
      },
    ],
  );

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
