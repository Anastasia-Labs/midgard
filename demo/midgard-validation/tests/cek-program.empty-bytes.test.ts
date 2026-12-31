import { describe, expect, it } from "vitest";

import {
  type MidgardCekDirectValueWitness,
  semanticizeMidgardCekDirectConstant,
} from "../src/cek-builtin.js";
import { encodeMidgardCekPlutusData } from "../src/cek-constant.js";
import { executeMidgardCekStructuralProgram } from "../src/cek-executor.js";
import { verifyMidgardCekCoreStep } from "../src/cek-machine.js";
import {
  midgardEnvelopeDataFromCborIterative,
  plutusDataFromCborIterative,
} from "../src/plutus-data-iterative.decode.js";
import {
  EMPTY_BYTES_CONSTANTS,
  EMPTY_BYTES_REFUSED,
  EMPTY_BYTES_RUNS,
  EMPTY_BYTES_STRUCTURED_RUNS,
} from "./cek-program.empty-bytes.vectors.js";
import {
  cardanoResult,
  invalidDataRefusal,
  prove,
} from "./helpers/cek-data-constant-runs.js";
import { buildCekProgramFromRawFlat } from "./validation-fixtures.flat-program.js";

/**
 * Data that is an empty byte string, or ends in one (as the last list item,
 * constructor field or map value), against the Cardano evaluator's verdicts
 * in `cek-program.empty-bytes.vectors.ts`: both Data readers, the program
 * builder's constant witnesses and the structural executor's results and
 * budgets.
 */

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");
const bytes = (value: string): Buffer => Buffer.from(value, "hex");

const programView = (flat: Buffer) => {
  const program = buildCekProgramFromRawFlat(flat);
  return {
    constantWitnesses: [...program.constantWitnesses.entries()]
      .map(([root, value]) =>
        value.kind === "constant"
          ? `${root}:${hex(value.witness.typeCbor)}:${hex(value.witness.payloadCbor)}`
          : `${root}:semantic`,
      )
      .sort(),
    program,
  };
};

// [payload, its canonical serialisation], the second as Cardano's
// serialiseData returns it for the payload read as a Data constant
// (cek-program.empty-bytes.vectors.ts).
const EMPTY_BYTES_PAYLOADS = [
  ["40", "40"],
  ["8140", "9f40ff"],
  ["824040", "9f4040ff"],
  ["d87a8140", "d87a9f40ff"],
  ["d8799f40ff", "d8799f40ff"],
  ["a10040", "a10040"],
  ["a14040", "a14040"],
  ["824000", "9f4000ff"],
  ["82405fff", "9f4040ff"],
  ["5fff", "40"],
  ["815fff", "9f40ff"],
] as const;

describe("Data that is, or ends in, an empty byte string", () => {
  it.each(EMPTY_BYTES_PAYLOADS)(
    "both Data readers read %s to Cardano's value",
    (payload, canonical) => {
      for (const read of [
        plutusDataFromCborIterative,
        midgardEnvelopeDataFromCborIterative,
      ]) {
        expect(hex(encodeMidgardCekPlutusData(read(bytes(payload))))).toBe(
          canonical,
        );
      }
    },
  );

  it.each(["41", "8141", "a10041", "d87a8141"])(
    "both Data readers refuse %s, whose last byte string head claims a missing byte",
    (payload) => {
      for (const read of [
        plutusDataFromCborIterative,
        midgardEnvelopeDataFromCborIterative,
      ]) {
        expect(() => read(bytes(payload))).toThrow(
          "CBOR Plutus Data ends before its item does",
        );
      }
    },
  );

  it.each(EMPTY_BYTES_CONSTANTS)(
    "the constant %s commits its canonical payload at Cardano's budget",
    (_label, flat, payload, budget) => {
      const { constantWitnesses } = programView(bytes(flat));
      expect(constantWitnesses).toHaveLength(1);
      expect(constantWitnesses[0]!.split(":")[2]).toBe(payload);
      const run = prove(bytes(flat));
      expect(run.result).toBeUndefined();
      expect(`${run.cpu}/${run.memory}`).toBe(budget);
    },
  );

  it.each(EMPTY_BYTES_RUNS)(
    "%s gives Cardano's result and budget",
    (_label, flat, result, budget) => {
      const run = prove(bytes(flat));
      expect(cardanoResult(run.result)).toBe(result);
      expect(`${run.cpu}/${run.memory}`).toBe(budget);
    },
  );

  it.each(EMPTY_BYTES_STRUCTURED_RUNS)(
    "%s gives Cardano's result and budget",
    (_label, flat, _cardano, result, budget) => {
      const { program } = programView(bytes(flat));
      const execution = executeMidgardCekStructuralProgram({
        root: program.termRoot,
        material: program.material.values(),
        constantWitnesses: program.constantWitnesses,
        maxSteps: 64,
      });
      expect(
        execution.steps.every((step) =>
          verifyMidgardCekCoreStep(step.pre, step.post, step.witness),
        ),
      ).toBe(true);
      const builtinStep = execution.steps.find(
        (step) =>
          step.witness.kind === "executeBuiltinDirect" ||
          step.witness.kind === "executeBuiltinSemantic",
      );
      if (result === null) {
        expect(builtinStep).toBeUndefined();
      } else {
        if (
          builtinStep === undefined ||
          (builtinStep.witness.kind !== "executeBuiltinDirect" &&
            builtinStep.witness.kind !== "executeBuiltinSemantic")
        ) {
          throw new Error("the builtin did not return a constant");
        }
        // A semantic step presents its result by its committed summary.
        const [typeHex, payloadHex] = result.split(":");
        const expected: MidgardCekDirectValueWitness = {
          kind: "constant",
          witness: {
            typeCbor: bytes(typeHex!),
            payloadCbor: bytes(payloadHex!),
          },
        };
        expect(builtinStep.witness.result).toEqual(
          builtinStep.witness.kind === "executeBuiltinSemantic"
            ? semanticizeMidgardCekDirectConstant(expected)
            : expected,
        );
      }
      expect(
        `${execution.terminalState.cpu}/${execution.terminalState.memory}`,
      ).toBe(budget);
    },
  );

  it.each(EMPTY_BYTES_REFUSED)(
    "%s is refused as Cardano refuses it",
    (_label, flat, _cardano, bitOffset, detail) => {
      expect(invalidDataRefusal(bytes(flat))).toBe(`${bitOffset}: ${detail}`);
    },
  );
});
