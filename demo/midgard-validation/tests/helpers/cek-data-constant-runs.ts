import { hashMidgardCekMachineState } from "@al-ft/midgard-core";
import { expect } from "vitest";

import { decodeMidgardCekConstantWitness } from "../../src/cek-constant.js";
import { executeMidgardCekStructuralProgram } from "../../src/cek-executor.js";
import {
  MidgardCekErrorCodes,
  verifyMidgardCekCoreStep,
} from "../../src/cek-machine.js";
import { CardanoFlatRefusal } from "../../src/cek-program.cardano-flat.js";
import { DataB, DataConstr, DataI } from "../../src/uplc-data.js";
import { buildCekProgramFromRawFlat } from "../validation-fixtures.flat-program.js";

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

/** The detail of the `invalidData` refusal building the program raises. */
export const invalidDataRefusal = (flat: Buffer): string => {
  try {
    buildCekProgramFromRawFlat(flat);
  } catch (error) {
    expect(error).toBeInstanceOf(CardanoFlatRefusal);
    expect((error as CardanoFlatRefusal).refusal).toBe("invalidData");
    return `${(error as CardanoFlatRefusal).bitOffset}: ${(error as CardanoFlatRefusal).detail}`;
  }
  throw new Error("the program was accepted");
};

/**
 * Runs the program in proof mode and checks every recorded step. Each program
 * returns its builtin's result rather than unit, so the machine charges the
 * whole run and then halts with the non-unit error a PlutusV3 script fails
 * with; the result is read from the last builtin step.
 */
export const prove = (flat: Buffer) => {
  const program = buildCekProgramFromRawFlat(flat);
  const execution = executeMidgardCekStructuralProgram({
    root: program.termRoot,
    material: program.material.values(),
    constantWitnesses: program.constantWitnesses,
    maxSteps: 64,
  });
  expect(execution.terminalState.mode).toBe("haltError");
  expect(execution.terminalState.auxiliary).toBe(
    MidgardCekErrorCodes.NonUnitHalt,
  );
  expect(
    execution.steps.every((step) =>
      verifyMidgardCekCoreStep(step.pre, step.post, step.witness),
    ),
  ).toBe(true);
  const builtinStep = [...execution.steps]
    .reverse()
    .find(
      (step) =>
        step.witness.kind === "executeBuiltinDirect" ||
        step.witness.kind === "executeBuiltinSemantic",
    );
  let result: unknown;
  if (
    builtinStep !== undefined &&
    (builtinStep.witness.kind === "executeBuiltinDirect" ||
      builtinStep.witness.kind === "executeBuiltinSemantic") &&
    builtinStep.witness.result.kind === "constant"
  ) {
    result = decodeMidgardCekConstantWitness(
      builtinStep.witness.result.witness,
    ).payload;
  }
  return {
    terminal: hex(hashMidgardCekMachineState(execution.terminalState)),
    cpu: execution.terminalState.cpu,
    memory: execution.terminalState.memory,
    steps: execution.steps.length,
    result,
  };
};

export const cardanoResult = (result: unknown): string => {
  if (result instanceof DataB) return `(con bytestring #${hex(result.bytes)})`;
  if (result instanceof DataI) return `(con integer ${result.int})`;
  if (result instanceof DataConstr && result.fields.length === 0)
    return `(con bool ${result.constr === 1n ? "True" : "False"})`;
  throw new Error("unexpected builtin result");
};
