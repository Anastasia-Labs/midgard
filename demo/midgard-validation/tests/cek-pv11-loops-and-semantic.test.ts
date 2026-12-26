import { Constr } from "@lucid-evolution/lucid";
import { bls12_381 } from "@noble/curves/bls12-381.js";
import { describe, expect, it } from "vitest";

import { midgardCekCoreStepWitnessData } from "../src/cek-data.js";
import { executeMidgardCekStructuralProgram } from "../src/cek-executor.js";
import { verifyMidgardCekCoreStep } from "../src/cek-machine.js";
import { encodeMidgardCekCardanoFlatProgram } from "../src/cek-program.cardano-flat.js";
import { constT, ConstTyTag, UPLCConst } from "../src/uplc-constant.js";
import { DataB, DataI, DataList, DataMap, DataPair } from "../src/uplc-data.js";
import {
  Application,
  Case,
  Force,
  Lambda,
  UPLCProgram,
  type UPLCTerm,
  UPLCVar,
} from "../src/uplc-term.js";
import { builtin } from "./helpers/uplc-builtins.js";
import { buildCekProgramFromRawFlat } from "./validation-fixtures.flat-program.js";

const app = (...terms: UPLCTerm[]): UPLCTerm =>
  terms.reduce((fn, arg) => new Application(fn, arg));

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

const makeValue = (count: number, prefix = 0x10, neg = false): UPLCConst =>
  new UPLCConst(
    [ConstTyTag.value],
    new DataMap(
      Array.from({ length: count }, (_, i) => {
        const pol = Buffer.alloc(28, 0);
        pol[0] = prefix;
        pol.writeUInt16BE(i, 26);
        const tok = Buffer.alloc(16, 0x61);
        tok.writeUInt16BE(i, 14);
        return new DataPair(
          new DataB(pol),
          new DataMap([
            new DataPair(
              new DataB(tok),
              new DataI(BigInt(neg && i === count - 1 ? -5 : i + 1)),
            ),
          ]),
        );
      }),
    ),
  );

describe("Task 6a: Wave 6a/6b-Part1 O(1) semantic success & failure routes", () => {
  it("executes compacted trace (28), lengthOfArray (89), listToArray (90), and valueData (98)", () => {
    const bigStr = UPLCConst.str("x".repeat(10_000));
    const traceExec = runAndVerify(
      app(new Force(builtin("trace")), bigStr, UPLCConst.int(42n)),
    );
    expect(traceExec.terminalState.mode).toBe("haltSuccess");
    expect(
      traceExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinSemantic" && s.witness.tag === 28n,
      ),
    ).toBe(true);

    const bigList = UPLCConst.listOf(constT.int)(
      Array.from({ length: 1_100 }, (_, i) => BigInt(10_000_000_000 + i)),
    );
    const arrExec = runAndVerify(
      app(
        new Force(builtin("lengthOfArray")),
        app(new Force(builtin("listToArray")), bigList),
      ),
    );
    expect(arrExec.terminalState.mode).toBe("haltSuccess");
    expect(
      arrExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinSemantic" && s.witness.tag === 90n,
      ),
    ).toBe(true);
    expect(
      arrExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinSemantic" && s.witness.tag === 89n,
      ),
    ).toBe(true);

    const bigVal = makeValue(200);
    const valExec = runAndVerify(app(builtin("valueData"), bigVal));
    expect(valExec.terminalState.mode).toBe("haltSuccess");
    expect(
      valExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinSemantic" && s.witness.tag === 98n,
      ),
    ).toBe(true);
  });

  it("executes compacted O(1) semantic failures for G1/G2_uncompress, G1_scalarMul, and expModInteger", () => {
    const bigBytes = UPLCConst.byteString(Buffer.alloc(10_000, 0xaa));
    const uncompExec = runAndVerify(
      app(builtin("bls12_381_G1_uncompress"), bigBytes),
    );
    expect(uncompExec.terminalState.mode).toBe("haltError");
    expect(
      uncompExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinSemanticFailure" &&
          s.witness.tag === 59n,
      ),
    ).toBe(true);

    const hugeScalar = UPLCConst.int(1n << 80_000n);
    const g1 = app(
      builtin("bls12_381_G1_uncompress"),
      UPLCConst.byteString(bls12_381.G1.Point.BASE.toBytes(true)),
    );
    const smulExec = runAndVerify(
      app(builtin("bls12_381_G1_scalarMul"), hugeScalar, g1),
    );
    expect(smulExec.terminalState.mode).toBe("haltError");
    expect(
      smulExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinSemanticFailure" &&
          s.witness.tag === 56n,
      ),
    ).toBe(true);

    const hugeInt = UPLCConst.int(1n << 80_000n);
    const expOob = runAndVerify(
      app(
        builtin("expModInteger"),
        hugeInt,
        UPLCConst.int(2n),
        UPLCConst.int(5n),
      ),
    );
    expect(expOob.terminalState.mode).toBe("haltError");
    expect(
      expOob.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinSemanticFailure" &&
          s.witness.tag === 87n &&
          (s.witness.material.constructorIndex ?? 0) === 0,
      ),
    ).toBe(true);
  });
});

describe("Task 6b: All 6 Wave-5 PV11 multi-step loops", () => {
  it("routes compacted expModInteger (87) success and GCD failure (slot 7, Constr 1) to stagedExpModGcd", () => {
    // >56-word even base & modulus (63 words, <= 128-word EXP_MOD_BOUND) with
    // e = -1 routes non-invertible gcd(b, m) = 2 > 1 to O(1) stagedExpModGcd
    // (slot 7, Constr 1) instead of direct Euclidean GCD in Failure.hs.
    const base63 = (1n << 4_000n) * 2n;
    const mod63 = base63 + 2n;
    const failExec = runAndVerify(
      app(
        builtin("expModInteger"),
        UPLCConst.int(base63),
        UPLCConst.int(-1n),
        UPLCConst.int(mod63),
      ),
    );
    expect(failExec.terminalState.mode).toBe("haltError");
    const gcdStep = failExec.steps.find(
      (s) =>
        s.witness.kind === "executeBuiltinSemanticFailure" &&
        s.witness.tag === 87n,
    );
    expect(gcdStep).toBeDefined();
    if (gcdStep?.witness.kind === "executeBuiltinSemanticFailure") {
      expect(gcdStep.witness.material.constructorIndex).toBe(1);
    }

    // Compacted >9,215 B base with m = 1 hits the 1-node O(1) m == 1 short-circuit
    // in stagedExpModGcd without revealing the base.
    const okExec = runAndVerify(
      app(
        builtin("expModInteger"),
        UPLCConst.int(1n << 80_000n),
        UPLCConst.int(3n),
        UPLCConst.int(1n),
      ),
    );
    expect(okExec.terminalState.mode).toBe("haltSuccess");
    expect(
      okExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinSemantic" &&
          s.witness.tag === 87n &&
          s.witness.material.dataNodes.length === 1,
      ),
    ).toBe(true);
  });

  it("routes Trigger-B 22-pair G1 MSM through stagedMsmLoop (success & OOB scalar failure)", () => {
    const g1 = bls12_381.G1.Point.BASE.toBytes(true);
    const mkPointList = (n: number): UPLCTerm => {
      let lst: UPLCTerm = UPLCConst.listOf(constT.bls12_381_G1_element)([]);
      const pt = app(
        builtin("bls12_381_G1_uncompress"),
        UPLCConst.byteString(g1),
      );
      for (let i = 0; i < n; i += 1) {
        lst = app(new Force(builtin("mkCons")), pt, lst);
      }
      return lst;
    };
    const okScalars = UPLCConst.listOf(constT.int)(
      Array.from({ length: 22 }, (_, i) => BigInt(i + 1)),
    );
    const okExec = runAndVerify(
      app(builtin("bls12_381_G1_multiScalarMul"), okScalars, mkPointList(22)),
    );
    expect(okExec.terminalState.mode).toBe("haltSuccess");
    expect(
      okExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11Loop" && s.witness.tag === 92n,
      ),
    ).toBe(true);

    const badScalars = UPLCConst.listOf(constT.int)([
      1n,
      1n << 4096n,
      ...Array.from({ length: 20 }, () => 2n),
    ]);
    const failExec = runAndVerify(
      app(builtin("bls12_381_G1_multiScalarMul"), badScalars, mkPointList(22)),
    );
    expect(failExec.terminalState.mode).toBe("haltError");
    expect(
      failExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11LoopFailure" &&
          s.witness.tag === 92n,
      ),
    ).toBe(true);
  });

  it("routes compacted dropList (88, incl. nested 6c sub-fold) and indexArray (91, ok & OOB) through stagedPv11SeqLoop", () => {
    const nestedBig = UPLCConst.listOf(constT.listOf(constT.int))(
      Array.from({ length: 260 }, (_, i) => [
        BigInt(10_000_000_000 + i),
        BigInt(20_000_000_000 + i),
        BigInt(30_000_000_000 + i),
        BigInt(40_000_000_000 + i),
      ]),
    );
    const dropExec = runAndVerify(
      app(new Force(builtin("dropList")), UPLCConst.int(2n), nestedBig),
    );
    expect(dropExec.terminalState.mode).toBe("haltSuccess");
    expect(
      dropExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11Loop" && s.witness.tag === 88n,
      ),
    ).toBe(true);

    const bigArr = new UPLCConst(
      [ConstTyTag.array, ConstTyTag.int],
      Array.from({ length: 1_100 }, (_, i) => BigInt(10_000_000_000 + i)),
    );
    const oobExec = runAndVerify(
      app(new Force(builtin("indexArray")), bigArr, UPLCConst.int(9_999n)),
    );
    expect(oobExec.terminalState.mode).toBe("haltError");
    expect(
      oobExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11LoopFailure" &&
          s.witness.tag === 91n,
      ),
    ).toBe(true);
  });

  it("routes compacted Value coin/merge/unValueData loops (94..100) through stagedPv11Value*Loop", () => {
    const bigValA = makeValue(200, 0x10);
    const bigValB = makeValue(200, 0x20);
    const pol = Buffer.alloc(28, 0x05);
    const tok = Buffer.alloc(16, 0x42);

    const insExec = runAndVerify(
      app(
        builtin("insertCoin"),
        UPLCConst.byteString(pol),
        UPLCConst.byteString(tok),
        UPLCConst.int(99n),
        bigValA,
      ),
    );
    expect(insExec.terminalState.mode).toBe("haltSuccess");
    expect(
      insExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11Loop" && s.witness.tag === 94n,
      ),
    ).toBe(true);

    const scaleExec = runAndVerify(
      app(builtin("scaleValue"), UPLCConst.int(3n), bigValA),
    );
    expect(scaleExec.terminalState.mode).toBe("haltSuccess");
    expect(
      scaleExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11Loop" && s.witness.tag === 100n,
      ),
    ).toBe(true);

    const unionExec = runAndVerify(
      app(builtin("unionValue"), bigValA, bigValB),
    );
    expect(unionExec.terminalState.mode).toBe("haltSuccess");
    expect(
      unionExec.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11Loop" && s.witness.tag === 96n,
      ),
    ).toBe(true);

    const containsNeg = runAndVerify(
      app(builtin("valueContains"), makeValue(200, 0x10, true), bigValB),
    );
    expect(containsNeg.terminalState.mode).toBe("haltError");
    expect(
      containsNeg.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11LoopFailure" &&
          s.witness.tag === 97n,
      ),
    ).toBe(true);

    const unValOk = runAndVerify(
      app(builtin("unValueData"), app(builtin("valueData"), bigValA)),
    );
    expect(unValOk.terminalState.mode).toBe("haltSuccess");
    expect(
      unValOk.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11Loop" && s.witness.tag === 99n,
      ),
    ).toBe(true);

    const nonCanonData = UPLCConst.data(
      new DataList(
        Array.from(
          { length: 1_100 },
          (_, i) => new DataI(BigInt(10_000_000_000 + i)),
        ),
      ),
    );
    const unValFail = runAndVerify(app(builtin("unValueData"), nonCanonData));
    expect(unValFail.terminalState.mode).toBe("haltError");
    expect(
      unValFail.steps.some(
        (s) =>
          s.witness.kind === "executeBuiltinPv11LoopFailure" &&
          s.witness.tag === 99n,
      ),
    ).toBe(true);
  });

  it("routes compacted nested headList (Mode A slot 18) and case on nested list (Mode B arm 41 group 15) to semanticMemoryLoop", () => {
    const nestedBig = UPLCConst.listOf(constT.listOf(constT.int))(
      Array.from({ length: 260 }, (_, i) => [
        BigInt(10_000_000_000 + i),
        BigInt(20_000_000_000 + i),
        BigInt(30_000_000_000 + i),
        BigInt(40_000_000_000 + i),
      ]),
    );
    const modeA = runAndVerify(app(new Force(builtin("headList")), nestedBig));
    expect(modeA.terminalState.mode).toBe("haltSuccess");
    const memStep = modeA.steps.find(
      (s) => s.witness.kind === "executeBuiltinSemanticMemory",
    );
    expect(memStep).toBeDefined();
    if (memStep !== undefined) {
      const encoded = midgardCekCoreStepWitnessData(
        memStep.witness,
      ) as Constr<unknown>;
      expect(encoded.index).toBe(31);
      expect((encoded.fields[3] as Constr<unknown>).index).toBe(1);
    }

    const modeB = runAndVerify(
      new Case(nestedBig, [
        new Lambda(new Lambda(new UPLCVar(1))),
        UPLCConst.listOf(constT.int)([]),
      ]),
    );
    expect(modeB.terminalState.mode).toBe("haltSuccess");
    const caseStep = modeB.steps.find(
      (s) =>
        s.witness.kind === "returnCaseConstant" &&
        s.witness.material.emptyLoopMarker === true,
    );
    expect(caseStep).toBeDefined();
    if (caseStep !== undefined) {
      const encoded = midgardCekCoreStepWitnessData(
        caseStep.witness,
      ) as Constr<unknown>;
      expect(encoded.index).toBe(41);
      expect((encoded.fields[1] as Constr<unknown>).index).toBe(1);
    }
  });
});
