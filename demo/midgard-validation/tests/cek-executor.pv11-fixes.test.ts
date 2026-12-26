import {
  MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
  MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
  verifyMidgardCekProgramMaterial,
} from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import { executeMidgardCekStructuralProgram } from "../src/cek-executor.js";
import {
  MidgardCekErrorCodes,
  verifyMidgardCekCoreStep,
} from "../src/cek-machine.js";
import { encodeMidgardCekCardanoFlatProgram } from "../src/cek-program.cardano-flat.js";
import { constT, ConstTyTag, UPLCConst } from "../src/uplc-constant.js";
import { DataB, DataI, DataMap, DataPair } from "../src/uplc-data.js";
import {
  Application,
  Case,
  Constr,
  Force,
  Lambda,
  UPLCProgram,
  type UPLCTerm,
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
  const verified = verifyMidgardCekProgramMaterial(
    built.termRoot,
    built.material.values(),
  );
  expect(verified.reachableRoots.size).toBe(built.material.size);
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

const makeValueMap = (
  policyCount: number,
  policyPrefix: number,
): DataMap<DataB, DataMap<DataB, DataI>> =>
  new DataMap(
    Array.from({ length: policyCount }, (_, i) => {
      const pol = Buffer.alloc(28, 0);
      pol[0] = policyPrefix;
      pol.writeUInt16BE(i, 26);
      const tok = Buffer.alloc(16, 0x41);
      tok.writeUInt16BE(i, 14);
      return new DataPair(
        new DataB(pol),
        new DataMap([new DataPair(new DataB(tok), new DataI(BigInt(i + 1)))]),
      );
    }),
  );

describe("Task 1: forces_remaining == 0 before builtin application", () => {
  it("halts with InvalidApplication for unforced [(builtin ifThenElse) (con bool True)]", () => {
    const execution = runAndVerify(
      app(builtin("ifThenElse"), UPLCConst.bool(true)),
    );
    expect(execution.terminalState.mode).toBe("haltError");
    expect(execution.terminalState.auxiliary).toBe(
      MidgardCekErrorCodes.InvalidApplication,
    );
    expect(
      execution.steps.some((s) => s.witness.kind === "returnApplyInvalid"),
    ).toBe(true);
  });

  it("halts with InvalidApplication via applyValue when case passes an arg to an unforced builtin", () => {
    const execution = runAndVerify(
      new Case(new Constr(0, [UPLCConst.bool(true)]), [builtin("ifThenElse")]),
    );
    expect(execution.terminalState.mode).toBe("haltError");
    expect(execution.terminalState.auxiliary).toBe(
      MidgardCekErrorCodes.InvalidApplication,
    );
    expect(
      execution.steps.some((s) => s.witness.kind === "returnApplyValueInvalid"),
    ).toBe(true);
  });

  it("rejects forged returnApplyBuiltin with forcesRemaining > 0 in verifyMidgardCekCoreStep", () => {
    const execution = runAndVerify(
      app(builtin("ifThenElse"), UPLCConst.bool(true)),
    );
    const invalidStep = execution.steps.find(
      (s) => s.witness.kind === "returnApplyInvalid",
    )!;
    expect(invalidStep).toBeDefined();
    expect(
      verifyMidgardCekCoreStep(invalidStep.pre, invalidStep.post, {
        kind: "returnApplyBuiltin",
        tag: 26n,
        forcesRemaining: 1n,
        argumentsCount: 0n,
        argumentsRoot: MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
        tail: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
      }),
    ).toBe(false);
  });
});

describe("Task 2: 6d PV11 direct compaction installs Data tree in semantic store", () => {
  it("reads headList and tailList cleanly after direct-compacted dropList(1, ~6 KB list)", () => {
    // ~6 KB list of 8-byte integers fits inline (< 9,215 B) for direct dropList,
    // which returns a compacted semanticConstant whose tree must be installed.
    const items = Array.from({ length: 650 }, (_, i) =>
      BigInt(1_000_000_000_000 + i),
    );
    const listConst = UPLCConst.listOf(constT.int)(items);
    const dropped = app(
      new Force(builtin("dropList")),
      UPLCConst.int(1n),
      listConst,
    );
    const term = app(
      new Force(builtin("headList")),
      app(new Force(builtin("tailList")), dropped),
    );
    const execution = runAndVerify(term);
    expect(execution.terminalState.mode).toBe("haltSuccess");
  });

  it("reads unMapData and serialiseData cleanly after direct-compacted unionValue(~4.6 KB, ~4.6 KB)", () => {
    const valA = new UPLCConst([ConstTyTag.value], makeValueMap(80, 0x10));
    const valB = new UPLCConst([ConstTyTag.value], makeValueMap(80, 0x20));
    const merged = app(builtin("unionValue"), valA, valB);
    const termUnMap = app(
      builtin("unMapData"),
      app(builtin("valueData"), merged),
    );
    expect(runAndVerify(termUnMap).terminalState.mode).toBe("haltSuccess");

    const termSerialise = app(
      builtin("serialiseData"),
      app(builtin("valueData"), merged),
    );
    expect(runAndVerify(termSerialise).terminalState.mode).toBe("haltSuccess");
  });
});

describe("Task 3: PV11 literal array and Value constants in Flat decoder & proof mode", () => {
  it("decodes, verifies material, and executes small and large literal array constants", () => {
    const smallArr = new UPLCConst(
      [ConstTyTag.array, ConstTyTag.int],
      [10n, 20n, 30n],
    );
    const smallExec = runAndVerify(
      app(new Force(builtin("lengthOfArray")), smallArr),
    );
    expect(smallExec.terminalState.mode).toBe("haltSuccess");

    const largeArr = new UPLCConst(
      [ConstTyTag.array, ConstTyTag.int],
      Array.from({ length: 1_100 }, (_, i) => BigInt(10_000_000_000 + i)),
    );
    const largeExec = runAndVerify(
      app(new Force(builtin("indexArray")), largeArr, UPLCConst.int(500n)),
    );
    expect(largeExec.terminalState.mode).toBe("haltSuccess");
  });

  it("decodes, verifies material, and executes small and large literal Value constants", () => {
    const smallVal = new UPLCConst([ConstTyTag.value], makeValueMap(2, 0x01));
    const pol0 = Buffer.alloc(28, 0);
    pol0[0] = 0x01;
    const tok0 = Buffer.alloc(16, 0x41);
    const smallExec = runAndVerify(
      app(
        builtin("lookupCoin"),
        UPLCConst.byteString(pol0),
        UPLCConst.byteString(tok0),
        smallVal,
      ),
    );
    expect(smallExec.terminalState.mode).toBe("haltSuccess");

    const largeVal = new UPLCConst([ConstTyTag.value], makeValueMap(200, 0x02));
    const largeExec = runAndVerify(app(builtin("valueData"), largeVal));
    expect(largeExec.terminalState.mode).toBe("haltSuccess");
  });
});
