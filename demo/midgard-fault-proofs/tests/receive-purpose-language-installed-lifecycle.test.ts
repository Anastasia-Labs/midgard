/**
 * The installed `receivePurposeLanguage` family's replay: the node's own
 * forced rejection of an admitted forced transaction, which carries no
 * redeemer, committed after the anchor that carries its predecessor ledger,
 * yields no detection.
 */

import { screenMidgardForcedTxAdmission } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import { RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK } from "../src/receive-purpose-language/index.js";
import { makeDirectWalkHarness } from "./support/direct-walk-emulator.js";
import {
  inputsOf,
  replayOverPredecessor,
} from "./support/direct-walk-installed-lifecycle-cases.js";
import {
  buildMissingRedeemerSubject,
  honestForcedObserverShape,
  machineForcedVerdict,
  missingRedeemerLedgerEntries,
  plutusScript,
  redeemerMissingVerdict,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";
import { forcedReceiving } from "./support/receive-purpose-language-emulator.js";

/** An admissible forced transaction: a signed key-locked spend whose
 * PlutusV3 receive is sourced from a reference input and which carries no
 * redeemer. */
const FORCED_SOURCED = forcedReceiving(plutusScript(4));

describe("receivePurposeLanguage installed replay", () => {
  it("commits a forced transaction the admission screen accepts", () => {
    expect(
      screenMidgardForcedTxAdmission(
        buildMissingRedeemerSubject(FORCED_SOURCED).nativeTx,
      ),
    ).toBeNull();
  });

  it("detects nothing in the node's own rejection of an admitted forced transaction", async () => {
    const h = await makeDirectWalkHarness(RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK);
    // Both Plutus sources resolve from reference inputs, as an admitted
    // forced transaction's must.
    const shape = {
      ...honestForcedObserverShape(5),
      receives: [{ script: plutusScript(4), witness: false, redeemer: false }],
      reference: missingRedeemerLedgerEntries(0x31, [
        plutusScript(5),
        plutusScript(4),
      ]),
    };
    const verdict = redeemerMissingVerdict(2n, 0n);
    await expect(machineForcedVerdict(shape)).resolves.toStrictEqual(verdict);
    const scenario = await setupMissingRedeemerScenario({
      harness: h,
      shape,
      source: { kind: "forced", verdict },
    });
    const decision = await replayOverPredecessor(
      RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK,
      scenario,
      inputsOf(shape),
    );
    expect(decision.detections).toStrictEqual([]);
  }, 600_000);
});
