import { Effect } from "effect";
import { describe, it } from "vitest";

import { runPhaseBValidationWithPatch } from "../src/index.js";
import {
  expectAccepted,
  expectScriptRejected,
  scriptBudgetPhaseBConfig,
} from "./phase-b.harness.js";
import { type ProgramSpend } from "./phase-b.indeterminate.fixture.js";
import { payloadBoundRows } from "./phase-b.payload-bound.fixture.js";

/**
 * Builtin steps past the proof evaluator's 9,215-byte bounds. Cardano
 * accepts each script past a bound, and so does verdict mode, which runs the
 * PV11 evaluator and has no such bound: such a script is accepted, and one
 * that then fails on its own is rejected. Proof mode proves a byte-string or
 * string builtin past the bound on the staged route, and serialiseData past
 * it on the serialise loop, with the same verdicts. One byte under each
 * bound, both modes return the script's own verdict.
 */

const MODES = ["verdict", "proof"] as const;
type Mode = (typeof MODES)[number];

const runPhaseB = (spend: ProgramSpend, mode: Mode) =>
  Effect.runPromise(
    Effect.either(
      runPhaseBValidationWithPatch([spend.candidate], spend.preState, {
        ...scriptBudgetPhaseBConfig,
        cekExecutionMode: mode,
      }),
    ),
  );

const ROWS = payloadBoundRows(0x41);

describe("Phase B: a builtin step past the proof evaluator's payload bounds", () => {
  describe("verdict mode", () => {
    it.each(ROWS)(
      "$label is accepted, as Cardano accepts it",
      async ({ over }) => expectAccepted(await runPhaseB(over, "verdict")),
    );

    it.each(ROWS)(
      "$label, failing on its own, is rejected",
      async ({ overFailing }) =>
        expectScriptRejected(await runPhaseB(overFailing, "verdict")),
    );
  });

  describe("proof mode", () => {
    it.each(ROWS)(
      "$label is accepted, as Cardano accepts it",
      async ({ over }) => expectAccepted(await runPhaseB(over, "proof")),
    );

    it.each(ROWS)(
      "$label, failing on its own, is rejected",
      async ({ overFailing }) =>
        expectScriptRejected(await runPhaseB(overFailing, "proof")),
    );
  });

  describe.each(MODES)("%s mode, one byte under the bound", (mode) => {
    it.each(ROWS)("$label, one byte smaller, is accepted", async ({ under }) =>
      expectAccepted(await runPhaseB(under, mode)),
    );

    it.each(ROWS)(
      "$label, one byte smaller and failing on its own, is rejected",
      async ({ failing }) =>
        expectScriptRejected(await runPhaseB(failing, mode)),
    );
  });
});
