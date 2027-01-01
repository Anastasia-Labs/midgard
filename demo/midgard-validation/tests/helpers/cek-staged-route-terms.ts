import { encodeCbor } from "@al-ft/midgard-core";

import type { MidgardCekExecutionStep } from "../../src/cek-executor.build-midgard-cek-execution-graph.js";
import { verifyMidgardCekCoreStep } from "../../src/cek-machine.js";
import { encodeMidgardCekCardanoFlatProgram } from "../../src/cek-program.cardano-flat.js";
import { stageMidgardCekStagedBuiltinMaterial } from "../../src/cek-staged-builtin.material.js";
import { evaluateMidgardCekScript } from "../../src/phase-b/cek-evaluation.js";
import { UPLCConst } from "../../src/uplc-constant.js";
import { DataB } from "../../src/uplc-data.js";
import {
  type Builtin,
  UPLCProgram,
  type UPLCTerm,
} from "../../src/uplc-term.js";
import { app, discard, lam, MIDGARD_CEK_TX_BUDGET } from "./cek-uplc-terms.js";
import { builtin } from "./uplc-builtins.js";

/** Terms and runs for the staged-route tests: scripts whose builtin
 * operands pass the direct carriage bound. */

// Program constants stay within the direct carriage bound, so larger values
// are built at run time.
const PIECE = 8_000;

/** `length` bytes, the pattern moved by `salt`. */
export const pattern = (length: number, salt = 0): Buffer =>
  Buffer.from(
    Uint8Array.from({ length }, (_, index) => (index * 7 + salt) & 0xff),
  );

export const bytes = (length: number, salt = 0): UPLCTerm =>
  UPLCConst.byteString(
    new DataB(
      Uint8Array.from({ length }, (_, index) => (index * 7 + salt) & 0xff),
    ).bytes,
  );
export const text = (length: number, letter = "x"): UPLCTerm =>
  UPLCConst.str(letter.repeat(length));
export const int = (value: bigint): UPLCTerm => UPLCConst.int(value);
export const raw = (...values: readonly number[]): UPLCTerm =>
  UPLCConst.byteString(new DataB(Uint8Array.from(values)).bytes);

export const call = (
  function_: Builtin,
  ...args: readonly UPLCTerm[]
): UPLCTerm => app(function_, ...args);

/** `length` bytes, appended from pieces of at most 8,000 bytes. */
export const built = (length: number, salt = 0): UPLCTerm => {
  const pieces = Array.from({ length: Math.ceil(length / PIECE) }, (_, index) =>
    bytes(Math.min(PIECE, length - index * PIECE), salt + index),
  );
  return pieces.reduce((left, right) =>
    call(builtin("appendByteString"), left, right),
  );
};

/** `length` copies of `letter`, appended from pieces of 8,000 at most. */
export const builtText = (length: number, letter = "x"): UPLCTerm => {
  const pieces = Array.from({ length: Math.ceil(length / PIECE) }, (_, index) =>
    text(Math.min(PIECE, length - index * PIECE), letter),
  );
  return pieces.reduce((left, right) =>
    call(builtin("appendString"), left, right),
  );
};

/** An integer of `size` magnitude bytes. */
export const wide = (size: number, low = 0n): bigint =>
  (1n << BigInt(8 * size - 1)) + low;

const script = (body: UPLCTerm): Buffer =>
  encodeCbor(
    Buffer.from(
      encodeMidgardCekCardanoFlatProgram(
        new UPLCProgram([1, 1, 0], lam(discard(body))),
      ),
    ),
  );

/** Runs a script that discards its context and evaluates `body`. */
export const run = (body: UPLCTerm, mode: "proof" | "verdict") =>
  evaluateMidgardCekScript(
    {
      scriptBytes: script(body),
      scriptLanguage: "PlutusV3",
      contextCbor: Buffer.from("d87980", "hex"),
      executionIndex: 0n,
      maxSteps: 10_000,
      executionBudget: MIDGARD_CEK_TX_BUDGET,
    },
    mode,
  );

/** The run's staged steps, of builtin `tag` alone when given. */
export const stagedSteps = (
  outcome: ReturnType<typeof run>,
  tag?: bigint,
): MidgardCekExecutionStep[] =>
  (outcome.execution?.steps ?? []).filter(
    ({ witness }) =>
      witness.kind === "executeBuiltinStaged" &&
      (tag === undefined || witness.tag === tag),
  );

/** The step's witness with its operands staged on outputs of `seed`. */
export const staged = (step: MidgardCekExecutionStep, seed: number) => {
  const witness = step.witness;
  if (
    witness.kind !== "executeBuiltinStaged" &&
    witness.kind !== "executeBuiltinStagedFailure"
  ) {
    throw new Error("not staged");
  }
  let index = 0;
  const staging = witness.stagedOperands.map((operand) =>
    Array.from({ length: Math.ceil(operand.length / 12_285) }, () => ({
      transactionId: Buffer.alloc(32, seed),
      outputIndex: index++,
    })),
  );
  return {
    ...witness,
    material: stageMidgardCekStagedBuiltinMaterial(
      witness.material,
      witness.stagedOperands,
      staging,
    ),
  };
};

/** Every step of the proof-mode run, a staged step over its staged operands. */
export const everyStepVerifies = (proof: ReturnType<typeof run>): boolean =>
  (proof.execution?.steps ?? []).every((step) =>
    verifyMidgardCekCoreStep(
      step.pre,
      step.post,
      step.witness.kind === "executeBuiltinStaged"
        ? staged(step, 9)
        : step.witness,
    ),
  );
