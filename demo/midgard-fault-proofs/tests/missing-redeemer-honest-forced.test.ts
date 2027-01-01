/**
 * A forced transaction the admission screen accepts and whose first fault is
 * RedeemerMissing at its required observer: it spends one signed-for output
 * and sources its Plutus observer only from a reference input's script. The
 * node's classifier writes that verdict, and the installed replay finds
 * nothing in it; the same transaction committed under another verdict is
 * detected.
 */
import type * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { MISSING_REDEEMER_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import {
  honestForcedObserverShape,
  machineForcedVerdict,
  redeemerMissingVerdict,
} from "./support/missing-redeemer-emulator.subject.js";
import { replayDetectionIds } from "./support/missing-redeemer-replay.js";

const shape = honestForcedObserverShape(5);

/** Installed replay of the block committing the subject under `verdict`. */
const replayUnder = (verdict: SDK.OperatorVerdict) =>
  replayDetectionIds({
    replay: MISSING_REDEEMER_COMPLETE_CANONICAL_REPLAY,
    shape,
    source: { kind: "forced", verdict },
    sourceId: "test/missing-redeemer-honest-forced",
  });

describe("missingRedeemer honest forced rejection", () => {
  it("is the verdict the node writes for the subject", async () => {
    await expect(machineForcedVerdict(shape)).resolves.toStrictEqual(
      redeemerMissingVerdict(2n, 0n),
    );
  });

  it("is not detected by the installed replay", async () => {
    await expect(replayUnder(redeemerMissingVerdict(2n, 0n))).resolves.toEqual(
      [],
    );
  });

  it("is detected when the same transaction is committed as admitted", async () => {
    await expect(replayUnder("ForcedTxValid")).resolves.toEqual([
      "redeemer-missing:1:0:2:0",
    ]);
  });

  it("is detected when the rejection names an observer the transaction lacks", async () => {
    await expect(replayUnder(redeemerMissingVerdict(2n, 1n))).resolves.toEqual([
      "redeemer-missing:1:0:claim",
    ]);
  });
});
