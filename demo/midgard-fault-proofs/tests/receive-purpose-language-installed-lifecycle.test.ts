/**
 * The installed `receivePurposeLanguage` cursor actuator: complete replay
 * detects the fault, the port prepares an artifact, and the cursor
 * adapter drives the thread from a genuine Init through its 21-role graph to
 * the proof token across an emulated restart after each broadcast, over a
 * shallow and a deep predecessor ledger (every input five or more branches
 * deep, each source page fitted to the transaction budget) and for a forced
 * transaction the admission screen accepts; the block is then removed. The
 * node's own forced rejection of an admitted forced transaction, which
 * carries no redeemer, committed after the anchor that carries its
 * predecessor ledger, yields no detection.
 */

import { screenMidgardForcedTxAdmission } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import { RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK } from "../src/receive-purpose-language/index.js";
import { deepSourceInputs } from "./support/direct-purpose-deep-source.js";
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
  missingRedeemerLedgerEntries,
  plutusScript,
  redeemerMissingVerdict,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";
import {
  forcedReceiving,
  receivePurposeLanguageVerdict,
} from "./support/receive-purpose-language-emulator.js";

/** An admissible forced transaction: a signed key-locked spend whose
 * PlutusV3 receive is sourced from a reference input and which carries no
 * redeemer. */
const FORCED_SOURCED = forcedReceiving(plutusScript(4));

describe("receivePurposeLanguage installed cursor actuator", () => {
  it("commits a forced transaction the admission screen accepts", () => {
    expect(
      screenMidgardForcedTxAdmission(
        buildMissingRedeemerSubject(FORCED_SOURCED).nativeTx,
      ),
    ).toBeNull();
  });

  registerDirectWalkInstalledCases(
    {
      walk: RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK,
      setupScenario: setupMissingRedeemerScenario,
      predecessor: (shape) => [...inputsOf(shape), ...(shape.padding ?? [])],
    },
    [
      {
        name: "accepted PlutusV3 receive execution",
        shape: {
          observers: [],
          receives: [{ script: plutusScript(3), redeemer: true }],
        },
        source: { kind: "normal" as const },
      },
      {
        name: "accepted PlutusV3 receive execution over a deep ledger",
        shape: {
          observers: [],
          receives: [
            { script: plutusScript(1), witness: false, redeemer: true },
          ],
          ...deepSourceInputs(plutusScript(1)),
        },
        source: { kind: "normal" as const },
      },
      {
        name: "forced arm at a PlutusV3 receive no redeemer reaches",
        shape: FORCED_SOURCED,
        source: {
          kind: "forced" as const,
          verdict: receivePurposeLanguageVerdict(3n, 0n),
        },
      },
    ],
  );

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
