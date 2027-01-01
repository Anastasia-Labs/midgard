import { hashMidgardCekMachineState } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import {
  type MidgardCekStructuralExecution,
  type MidgardCekStructuralVerdict,
} from "../src/cek-executor.js";
import { MIDGARD_CEK_DIFFERENTIAL_CORPUS } from "./helpers/cek-differential-corpus.js";
import { runMidgardCekProgram } from "./helpers/cek-uplc-terms.js";

/**
 * Structural executor proof-vs-verdict parity over the differential corpus.
 * For every program, the executor's proof and verdict modes must reach the
 * exact same step count, stop reason, and terminal state hash.
 */

const outcomeOf = (
  run: MidgardCekStructuralExecution | MidgardCekStructuralVerdict,
) => ({
  steps: "steps" in run ? run.steps.length : run.stepCount,
  stopReason: run.stopReason,
  terminal: hashMidgardCekMachineState(run.terminalState).toString("hex"),
});

describe("structural executor proof-vs-verdict parity", () => {
  for (const entry of MIDGARD_CEK_DIFFERENTIAL_CORPUS) {
    it(entry.label, { timeout: 300_000 }, () => {
      const prepared = entry.prepare();
      const proof = runMidgardCekProgram(prepared, "proof");
      expect(outcomeOf(runMidgardCekProgram(prepared, "verdict"))).toEqual(
        outcomeOf(proof),
      );
    });
  }
});
