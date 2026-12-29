import { lucidDataFromCborIterative } from "@al-ft/midgard-core/plutus-data-lucid-iterative";
import { Constr } from "@lucid-evolution/lucid";
import { bls12_381 } from "@noble/curves/bls12-381.js";
import { describe, expect, it } from "vitest";

import {
  cardanoBlsFinalVerify,
  cardanoBlsMillerLoop,
  cardanoBlsMulMlResult,
} from "../src/cek-builtin.cardano-exact-bls.js";
import { midgardCekCoreStepWitnessData } from "../src/cek-data.js";
import { executeMidgardCekStructuralProgram } from "../src/cek-executor.js";
import { verifyMidgardCekCoreStep } from "../src/cek-machine.js";
import { encodeMidgardCekCardanoFlatProgram } from "../src/cek-program.cardano-flat.js";
import { UPLCConst } from "../src/uplc-constant.js";
import {
  Application,
  Lambda,
  UPLCProgram,
  type UPLCTerm,
} from "../src/uplc-term.js";
import { builtin } from "./helpers/uplc-builtins.js";
import { buildCekProgramFromRawFlat } from "./validation-fixtures.flat-program.js";

const app = (...terms: UPLCTerm[]): UPLCTerm =>
  terms.reduce((fn, arg) => new Application(fn, arg));

const g1PointBytes = (scalar: bigint): Uint8Array =>
  bls12_381.G1.Point.BASE.multiply(scalar).toBytes(true);

const g2PointBytes = (scalar: bigint): Uint8Array =>
  bls12_381.G2.Point.BASE.multiply(scalar).toBytes(true);

const leafTerm = (i: number): UPLCTerm =>
  app(
    builtin("bls12_381_millerLoop"),
    app(
      builtin("bls12_381_G1_uncompress"),
      UPLCConst.byteString(g1PointBytes(BigInt(i + 1))),
    ),
    app(
      builtin("bls12_381_G2_uncompress"),
      UPLCConst.byteString(g2PointBytes(BigInt(i + 2))),
    ),
  );

const mulProduct = (terms: readonly UPLCTerm[]): UPLCTerm =>
  terms.reduce((acc, next) => app(builtin("bls12_381_mulMlResult"), acc, next));

const runAndVerify = (term: UPLCTerm) => {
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

describe("Task 5c: BLS finalVerify 20-leaf direct cap & Group 16 stagedBlsFinalLoop", () => {
  it("keeps 20-leaf finalVerify on the direct executeBuiltinBlsFinal route", () => {
    const lhs = mulProduct(Array.from({ length: 10 }, (_, i) => leafTerm(i)));
    const rhs = mulProduct(
      Array.from({ length: 10 }, (_, i) => leafTerm(9 - i)),
    );
    const execution = runAndVerify(
      app(builtin("bls12_381_finalVerify"), lhs, rhs),
    );
    expect(execution.terminalState.mode).toBe("haltSuccess");
    const finalStep = execution.steps.find(
      (s) => s.witness.kind === "executeBuiltinBlsFinal",
    );
    expect(finalStep).toBeDefined();
    expect(
      execution.steps.some(
        (s) => s.witness.kind === "executeBuiltinBlsFinalStaged",
      ),
    ).toBe(false);
  }, 30_000);

  it("routes >20 leaves with cancellation through Group 16 Phase 0 + Phase 1a native finish", () => {
    // 11 identical leaves on left and right: 22 total leaves (>20), cancels to 0!
    const side = mulProduct(Array.from({ length: 11 }, (_, i) => leafTerm(i)));
    const execution = runAndVerify(
      app(builtin("bls12_381_finalVerify"), side, side),
    );
    expect(execution.terminalState.mode).toBe("haltSuccess");
    const staged = execution.steps.find(
      (s) => s.witness.kind === "executeBuiltinBlsFinalStaged",
    );
    expect(staged).toBeDefined();
    if (staged?.witness.kind === "executeBuiltinBlsFinalStaged") {
      expect(staged.witness.hops.length).toBeGreaterThan(0);
      expect(staged.witness.hops.at(-1)!.stateCbor).toBeNull();
      const encoded = midgardCekCoreStepWitnessData(staged.witness);
      expect(encoded).toBeInstanceOf(Constr);
      expect((encoded as Constr<unknown>).index).toBe(37);
      expect(
        ((encoded as Constr<unknown>).fields[2] as Constr<unknown>).index,
      ).toBe(2);
    }
  });

  it("routes >20 distinct leaves through Group 16 7-sub-stage Phase 1b Miller + 11-stage Phase 2 Final Exp (both false and true pairings)", () => {
    const leftIndices = Array.from({ length: 11 }, (_, i) => i + 1);
    const rightIndices = Array.from({ length: 11 }, (_, i) => i + 20);
    const lhs = mulProduct(leftIndices.map(leafTerm));
    const rhs = mulProduct(rightIndices.map(leafTerm));
    const execution = runAndVerify(
      app(builtin("bls12_381_finalVerify"), lhs, rhs),
    );
    expect(execution.terminalState.mode).toBe("haltSuccess");
    const staged = execution.steps.find(
      (s) => s.witness.kind === "executeBuiltinBlsFinalStaged",
    );
    expect(staged?.witness.kind).toBe("executeBuiltinBlsFinalStaged");
    if (staged?.witness.kind === "executeBuiltinBlsFinalStaged") {
      // Phase 0 expansions + 22*7 Phase-1b sub-stage hops + 11 Phase-2 Final Exp hops
      expect(staged.witness.hops.length).toBeGreaterThanOrEqual(167);
      // Verify 9-field midSome (`Constr 0 [sub, tProj6, fMid12, x1..y21]`) on Chunk 0 -> sub 1..6
      const firstChunk0Idx = staged.witness.hops.findIndex(
        (h) =>
          (lucidDataFromCborIterative(h.hopCbor) as Constr<unknown>).index ===
          2,
      );
      expect(firstChunk0Idx).toBeGreaterThanOrEqual(0);
      for (let sub = 1; sub <= 6; sub += 1) {
        const hop = staged.witness.hops[firstChunk0Idx + sub - 1]!;
        const st = lucidDataFromCborIterative(
          hop.stateCbor!,
        ) as Constr<unknown>;
        expect(st.index).toBe(1);
        expect(st.fields).toHaveLength(3);
        const mid = st.fields[2] as Constr<unknown>;
        expect(mid.index).toBe(0);
        expect(mid.fields).toHaveLength(9);
        expect(mid.fields[0]).toBe(BigInt(sub));
      }
      const sub6Hop = staged.witness.hops[firstChunk0Idx + 6]!;
      expect(
        (lucidDataFromCborIterative(sub6Hop.hopCbor) as Constr<unknown>).index,
      ).toBe(4);
      const afterLeaf = lucidDataFromCborIterative(
        sub6Hop.stateCbor!,
      ) as Constr<unknown>;
      expect(afterLeaf.index).toBe(1);
      expect((afterLeaf.fields[2] as Constr<unknown>).index).toBe(1);

      const nativeMl = (indices: readonly number[]) =>
        indices
          .map((i) =>
            cardanoBlsMillerLoop(
              g1PointBytes(BigInt(i + 1)),
              g2PointBytes(BigInt(i + 2)),
            ),
          )
          .reduce(cardanoBlsMulMlResult);
      const expectedBool = cardanoBlsFinalVerify(
        nativeMl(leftIndices),
        nativeMl(rightIndices),
      );
      expect(expectedBool).toBe(false);
    }

    // 21 distinct leaves e(i*G1, G2) on LHS vs 1 leaf e(231*G1, G2) on RHS:
    // 22 distinct leaves (>20 cap), exact pairing equality -> true!
    const g2Base = g2PointBytes(1n);
    const linearLeaf = (k: bigint): UPLCTerm =>
      app(
        builtin("bls12_381_millerLoop"),
        app(
          builtin("bls12_381_G1_uncompress"),
          UPLCConst.byteString(g1PointBytes(k)),
        ),
        app(builtin("bls12_381_G2_uncompress"), UPLCConst.byteString(g2Base)),
      );
    const trueLhs = mulProduct(
      Array.from({ length: 21 }, (_, i) => linearLeaf(BigInt(i + 1))),
    );
    const trueRhs = linearLeaf(231n);
    const trueExec = runAndVerify(
      app(builtin("bls12_381_finalVerify"), trueLhs, trueRhs),
    );
    expect(trueExec.terminalState.mode).toBe("haltSuccess");
    const trueStaged = trueExec.steps.find(
      (s) => s.witness.kind === "executeBuiltinBlsFinalStaged",
    );
    expect(trueStaged?.witness.kind).toBe("executeBuiltinBlsFinalStaged");
    if (trueStaged?.witness.kind === "executeBuiltinBlsFinalStaged") {
      expect(trueStaged.witness.hops.length).toBeGreaterThanOrEqual(167);
      expect(trueStaged.witness.result.kind).toBe("constant");
      if (trueStaged.witness.result.kind === "constant") {
        // Canonical Plutus Data True = d87a80
        expect(
          Buffer.from(trueStaged.witness.result.witness.payloadCbor).toString(
            "hex",
          ),
        ).toBe("d87a80");
      }
    }
  });
});
