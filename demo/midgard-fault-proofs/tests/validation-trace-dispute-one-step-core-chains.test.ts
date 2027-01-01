/** Group 7's arm chain: the roots hop goes on to the writeBits loop for
 * writeBits over an input of at most 512 words, to the staged failure hop
 * for a byte-string, string, signature, integer or bitwise builtin, to the
 * material hop for failable Data/List/BLS/expMod builtins, and to the PV11
 * staged failure loops for failable PV11 builtins, refusing non-failable BLS,
 * total PV11, and out-of-range tags; and the staged semantic stage the budget
 * hop routes a staged builtin to. */
import { CEK_CORE_CHAIN } from "@al-ft/midgard-sdk/fraud-proof";
import type { MidgardCekCoreStepWitness } from "@al-ft/midgard-validation/cek-machine";
import { MIDGARD_CEK_WRITE_BITS_LOOP_INPUT_WORDS } from "@al-ft/midgard-validation/cek-write-bits";
import { describe, expect, it } from "vitest";

import {
  cekCoreArmHops,
  cekCoreStagedSemanticStage,
} from "../src/validation-trace-dispute/one-step-core-chains.js";

const ROOT = new Uint8Array(32);

const stagedFailure = (
  tag: bigint,
  stagedOperands: readonly Buffer[] = [],
): MidgardCekCoreStepWitness => ({
  kind: "executeBuiltinStagedFailure",
  tag,
  arguments: [],
  material: { runs: { refs: [], operands: [] }, sources: [] },
  stagedOperands,
});

const pv11LoopFailure = (
  tag: 91n | 92n | 93n | 94n | 96n | 97n | 99n | 100n,
): MidgardCekCoreStepWitness => ({
  kind: "executeBuiltinPv11LoopFailure",
  tag,
  arguments: [],
  hops: [{ end: 0, stateCbor: null, hopCbor: "d87980" }],
  budget: { cpu: 0n, memory: 0n },
});

describe("group 7's arm chain", () => {
  it.each([
    0n,
    1n,
    9n,
    10n,
    14n,
    20n,
    21n,
    25n,
    52n,
    53n,
    71n,
    72n,
    73n,
    74n,
    75n,
    79n,
    80n,
    81n,
    82n,
    83n,
    85n,
    86n,
  ])("takes builtin %s from the roots to the staged failure hop", (tag) => {
    const hops = cekCoreArmHops(7, stagedFailure(tag), ROOT);
    expect(hops.holders).toEqual(["semanticFailureRoots", "stagedFailure"]);
    expect(hops.facts).toHaveLength(2);
  });

  it.each([26n, 30n, 51n, 54n, 56n, 59n, 60n, 63n, 66n, 67n, 87n])(
    "takes builtin %s from the roots to the material hop",
    (tag) => {
      expect(cekCoreArmHops(7, stagedFailure(tag), ROOT).holders).toEqual([
        "semanticFailureRoots",
        "semanticFailureMaterial",
      ]);
    },
  );

  it.each([
    [91n, "stagedPv11SeqLoop"],
    [92n, "stagedMsmLoop"],
    [93n, "stagedMsmLoop"],
    [94n, "stagedPv11ValueCoinLoop"],
    [96n, "stagedPv11ValueMapLoop"],
    [97n, "stagedPv11ValueMapLoop"],
    [99n, "stagedPv11ValueMapLoop"],
    [100n, "stagedPv11ValueCoinLoop"],
  ] as const)("takes PV11 builtin %s from the roots to %s", (tag, stage) => {
    expect(cekCoreArmHops(7, pv11LoopFailure(tag), ROOT).holders).toEqual([
      "semanticFailureRoots",
      stage,
    ]);
  });

  it("takes a staged failure whose material names staged operands from the roots to the staged failure hop", () => {
    expect(
      cekCoreArmHops(7, stagedFailure(25n, [Buffer.alloc(5_000)]), ROOT)
        .holders,
    ).toEqual(["semanticFailureRoots", "stagedFailure"]);
  });

  it.each([70n, 88n, 101n, 128n])(
    "refuses builtin %s, which the failure roots do not accept",
    (tag) => {
      expect(() => cekCoreArmHops(7, stagedFailure(tag), ROOT)).toThrow(
        /refuse builtin/u,
      );
    },
  );

  it("routes writeBits to the loop over the inputs the loop's walk takes", () => {
    expect(CEK_CORE_CHAIN.semanticFailureRoots.loopInputWords).toBe(
      MIDGARD_CEK_WRITE_BITS_LOOP_INPUT_WORDS,
    );
  });

  it("refuses a witness of another arm", () => {
    expect(() =>
      cekCoreArmHops(
        7,
        { kind: "executeBuiltinFailure", tag: 14n, arguments: [] },
        ROOT,
      ),
    ).toThrow(/another witness/u);
  });
});

describe("the staged route's semantic stage", () => {
  it.each([
    [11n, "stagedBytes"],
    [21n, "stagedBytes"],
    [53n, "stagedBytes"],
    [71n, "stagedBytes"],
    [75n, "stagedBytes"],
    [85n, "stagedBytes"],
    [0n, "stagedInteger"],
    [73n, "stagedConversion"],
    [74n, "stagedConversion"],
    [82n, "stagedConversion"],
    [83n, "stagedConversion"],
  ] as const)("routes builtin %s to %s", (tag, stage) => {
    expect(cekCoreStagedSemanticStage(tag)).toBe(stage);
  });

  it.each([52n, 80n, 81n, 26n])("gives builtin %s no staged stage", (tag) => {
    expect(cekCoreStagedSemanticStage(tag)).toBeNull();
  });
});
