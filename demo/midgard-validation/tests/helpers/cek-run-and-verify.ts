import { expect } from "vitest";

import { executeMidgardCekStructuralProgram } from "../../src/cek-executor.js";
import { verifyMidgardCekCoreStep } from "../../src/cek-machine.js";
import { encodeMidgardCekCardanoFlatProgram } from "../../src/cek-program.cardano-flat.js";
import { UPLCConst } from "../../src/uplc-constant.js";
import {
  Application,
  Lambda,
  UPLCProgram,
  type UPLCTerm,
} from "../../src/uplc-term.js";
import { buildCekProgramFromRawFlat } from "../validation-fixtures.flat-program.js";

export const runAndVerify = (term: UPLCTerm) => {
  const flat = encodeMidgardCekCardanoFlatProgram(
    new UPLCProgram(
      [1, 1, 0],
      new Application(new Lambda(UPLCConst.unit), term),
    ),
  );
  const built = buildCekProgramFromRawFlat(flat);
  const execution = executeMidgardCekStructuralProgram({
    root: built.termRoot,
    material: built.material.values(),
    constantWitnesses: built.constantWitnesses,
    maxSteps: 100_000,
  });
  for (let i = 0; i < execution.steps.length; i += 1) {
    const step = execution.steps[i]!;
    expect(
      verifyMidgardCekCoreStep(step.pre, step.post, step.witness),
      `step ${i} (${step.witness.kind})`,
    ).toBe(true);
  }
  return execution;
};
