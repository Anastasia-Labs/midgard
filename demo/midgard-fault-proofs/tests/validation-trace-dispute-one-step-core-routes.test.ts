/** The CEK core's routes: every SDK-wired route matches our planner over a
 * witness pool, and every arm/tag/size class routes identically to Plutarch. */
import {
  blueprintApplicationRecords,
  parseFaultProofBlueprint,
} from "@al-ft/midgard-sdk/core";
import {
  buildCekCoreStages,
  CEK_CORE_ARM_HOP_COUNTS,
  type CekCoreChoice,
  cekCoreEntryHashes,
  cekCoreFailureSlot,
  cekCoreGroup,
  cekCoreRoute,
  cekCoreSemanticGroup,
} from "@al-ft/midgard-sdk/fraud-proof";
import type { MidgardCekDirectValueWitness } from "@al-ft/midgard-validation/cek-builtin";
import type {
  MidgardCekCoreStepWitness,
  MidgardCekSemanticBuiltinWitness,
} from "@al-ft/midgard-validation/cek-machine";
import { midgardCekSemanticGroup } from "@al-ft/midgard-validation/cek-semantic-group";
import type { MidgardCekStagedBuiltinMaterial } from "@al-ft/midgard-validation/cek-staged-builtin";
import { Constr, Data, validatorToScriptHash } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  cekCoreArmHops,
  cekCoreStagedSemanticStage,
  isCekCoreGroup,
} from "../src/validation-trace-dispute/one-step-core-chains.js";
import { isCekCoreLoopStage } from "../src/validation-trace-dispute/one-step-core-loops.js";
import {
  network,
  readBlueprint,
  realBlueprintPath,
} from "./support/emulator/blueprints.js";
import {
  DECODE_UTF8_FAILURE_SCRIPT,
  PRODUCT_SCRIPT,
  SERIALISE_SCRIPT,
  WRITE_BITS_FAILURE_SCRIPT,
  WRITE_BITS_SCRIPT,
  WRITE_BITS_WIDE_FAILURE_SCRIPT,
} from "./support/validation-trace-dispute-loop-scripts.js";
import { CEK_BUILTIN_STEP_SCRIPTS } from "./support/validation-trace-dispute-one-step-cek-builtin-drive.js";
import { runWitnesses } from "./support/validation-trace-dispute-staged-scripts.js";

/** The stages as the SDK wires them, and the stages each one's parameters
 * name, which are the stages it may hand a thread on to. */
const wiring = () => {
  const blueprint = parseFaultProofBlueprint(readBlueprint(realBlueprintPath));
  const stages = buildCekCoreStages(
    blueprint,
    network,
    "a0".repeat(28),
    "b0".repeat(28),
  );
  const stageOf = new Map(
    Object.entries(stages).map(([stage, { spendingScriptHash }]) => [
      spendingScriptHash,
      stage,
    ]),
  );
  const named = (data: Data): string[] =>
    typeof data === "string"
      ? [stageOf.get(data) ?? []].flat()
      : Array.isArray(data)
        ? data.flatMap(named)
        : [];
  const next = new Map(
    blueprintApplicationRecords(blueprint).flatMap(
      ({ parameters, appliedScriptCborHex }) => {
        const stage = stageOf.get(
          validatorToScriptHash({
            type: "PlutusV3",
            script: appliedScriptCborHex,
          }),
        );
        return stage === undefined
          ? []
          : [
              [
                stage,
                parameters.flatMap(({ cborHex }) => named(Data.from(cborHex))),
              ] as const,
            ];
      },
    ),
  );
  const routesFrom = (stage: string): string[][] =>
    stage === "settle"
      ? [[]]
      : (next.get(stage) ?? []).flatMap((after) =>
          routesFrom(after).map((route) => [stage, ...route]),
        );
  return cekCoreEntryHashes(stages).map((hash) =>
    routesFrom(stageOf.get(hash)!),
  );
};

const ROOT = new Uint8Array(32);
const OPAQUE: MidgardCekDirectValueWitness = { kind: "opaque", root: ROOT };
const NO_MATERIAL: MidgardCekSemanticBuiltinWitness = {
  dataNodes: [],
  listNodes: [],
  pairNodes: [],
  scalarPreimages: [],
};
const NO_STAGED_MATERIAL: MidgardCekStagedBuiltinMaterial = {
  runs: { refs: [], operands: [] },
  sources: [],
};
const ONE_HOP = Object.freeze([
  { end: 1, stateCbor: null, hopCbor: Data.to(new Constr(0, [])) },
]);
const ZERO_BUDGET = Object.freeze({ cpu: 0n, memory: 0n });
const TAGS = Array.from({ length: 128 }, (_, tag) => BigInt(tag));
const runPool = (): readonly MidgardCekCoreStepWitness[] =>
  [
    ...Object.values(CEK_BUILTIN_STEP_SCRIPTS),
    PRODUCT_SCRIPT,
    SERIALISE_SCRIPT,
    WRITE_BITS_SCRIPT,
    WRITE_BITS_FAILURE_SCRIPT,
    WRITE_BITS_WIDE_FAILURE_SCRIPT,
    DECODE_UTF8_FAILURE_SCRIPT,
  ].flatMap(runWitnesses);
const pv11Loop = (
  kind: "executeBuiltinPv11Loop" | "executeBuiltinPv11LoopFailure",
  tag: 88n | 91n | 92n | 94n | 96n,
): MidgardCekCoreStepWitness =>
  ({
    kind,
    tag,
    arguments: [OPAQUE],
    ...(kind === "executeBuiltinPv11Loop" ? { result: OPAQUE } : {}),
    hops: ONE_HOP,
    budget: ZERO_BUDGET,
  }) as MidgardCekCoreStepWitness;
const stagedFail = (
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
): MidgardCekCoreStepWitness => ({
  kind: "executeBuiltinStagedFailure",
  tag,
  arguments: arguments_,
  material: NO_STAGED_MATERIAL,
  stagedOperands: [],
});
const witnesses = (): readonly MidgardCekCoreStepWitness[] => [
  ...runPool(),
  {
    kind: "executeBuiltinSemanticMemory",
    tag: 29n,
    arguments: [OPAQUE],
    result: OPAQUE,
    hops: ONE_HOP,
  },
  {
    kind: "executeBuiltinSemanticFailure",
    tag: 87n,
    arguments: [OPAQUE, OPAQUE, OPAQUE],
    material: { ...NO_MATERIAL, constructorIndex: 1 },
  },
  {
    kind: "executeBuiltinBlsFinalStaged",
    leftRoot: ROOT,
    rightRoot: ROOT,
    result: OPAQUE,
    hops: ONE_HOP,
  },
  {
    kind: "returnCaseConstant",
    scrutinee: OPAQUE,
    material: { ...NO_MATERIAL, constructorIndex: 1, emptyLoopMarker: true },
    branchesCount: 1n,
    branchesRoot: ROOT,
    capturedEnvironment: ROOT,
    tail: ROOT,
    loopHops: ONE_HOP,
    loopValues: [ROOT, ROOT],
  },
  ...([88n, 92n, 94n, 96n] as const).map((t) =>
    pv11Loop("executeBuiltinPv11Loop", t),
  ),
  ...([91n, 92n, 94n, 96n] as const).map((t) =>
    pv11Loop("executeBuiltinPv11LoopFailure", t),
  ),
  ...TAGS.flatMap((tag): MidgardCekCoreStepWitness[] => [
    { kind: "executeBuiltinDirect", tag, arguments: [], result: OPAQUE },
    {
      kind: "executeBuiltinSemantic",
      tag,
      arguments: [],
      result: OPAQUE,
      material: NO_MATERIAL,
    },
    {
      kind: "executeBuiltinSemanticFailure",
      tag,
      arguments: [],
      material: NO_MATERIAL,
    },
  ]),
];
const routeOf = (holders: readonly string[]): string[] =>
  holders.filter((holder, at) => holders[at - 1] !== holder);
const planned = (
  group: number,
  pool: readonly MidgardCekCoreStepWitness[],
): string[][] => {
  if (!isCekCoreGroup(group)) throw new Error("no such core group");
  const routes = new Map<string, string[]>();
  for (const witness of pool) {
    try {
      const route = routeOf(cekCoreArmHops(group, witness, ROOT).holders);
      routes.set(route.join(" "), route);
    } catch {
      continue;
    }
  }
  return [...routes.values()];
};

const sorted = (routes: readonly string[][]) =>
  routes.map((route) => route.join(" ")).sort();

describe("the CEK core's routes", () => {
  const wired = wiring();
  const pool = witnesses();

  it("wires an entry stage for each core group, from which every route takes as many hops as the settle counts", () => {
    expect(wired).toHaveLength(CEK_CORE_ARM_HOP_COUNTS.length);
    wired.forEach((routes, group) => {
      expect(routes.length, `group ${group.toString()}`).toBeGreaterThan(0);
      for (const route of routes)
        expect(BigInt(route.length), route.join(" ")).toBe(
          CEK_CORE_ARM_HOP_COUNTS[group],
        );
    });
    // Group 5's budget hop routes a builtin to each of its 19 semantic slots,
    // and group 7's roots to each of its 8 failure slots.
    expect(wired[5]).toHaveLength(19);
    expect(sorted(wired[7]!)).toEqual([
      "semanticFailureRoots semanticFailureMaterial",
      "semanticFailureRoots stagedExpModGcd",
      "semanticFailureRoots stagedFailure",
      "semanticFailureRoots stagedMsmLoop",
      "semanticFailureRoots stagedPv11SeqLoop",
      "semanticFailureRoots stagedPv11ValueCoinLoop",
      "semanticFailureRoots stagedPv11ValueMapLoop",
      "semanticFailureRoots stagedWriteBitsLoop",
    ]);
  });

  it("are, for each core group, the routes our planner builds an arm chain through over the pool: each wired route is planned and each planned route is wired", () => {
    wired.forEach((routes, group) =>
      expect(sorted(planned(group, pool)), `group ${group.toString()}`).toEqual(
        sorted(routes),
      ),
    );
    expect(cekCoreSemanticGroup(29n, 1)).toBe(18);
    expect(cekCoreFailureSlot(87n, null, 1)).toBe(7);
    expect(cekCoreGroup(1n, 41, undefined, 1)).toBe(15);
    expect(cekCoreGroup(3n, 37, undefined, 2)).toBe(16);
  });
});

const plannedRoute = (
  group: number | undefined,
  witness: MidgardCekCoreStepWitness,
): string[] | undefined => {
  if (group === undefined || !isCekCoreGroup(group)) return undefined;
  try {
    return routeOf(cekCoreArmHops(group, witness, ROOT).holders);
  } catch {
    return undefined;
  }
};
const inputWords = (
  arguments_: readonly MidgardCekDirectValueWitness[],
): bigint | null =>
  arguments_[0]?.kind === "semanticConstant"
    ? arguments_[0].witness.memory
    : null;
const validatorChoice = (
  witness: MidgardCekCoreStepWitness,
):
  | Readonly<{ group: number | undefined; choice?: CekCoreChoice | null }>
  | undefined => {
  const semantics = (tag: bigint, materialTag = 0) => {
    const group = midgardCekSemanticGroup(tag, materialTag);
    return { group: 5, choice: group === null ? null : { semantics: group } };
  };
  const failure = (
    tag: bigint,
    arguments_: readonly MidgardCekDirectValueWitness[],
    materialTag = 0,
  ) => {
    const slot = cekCoreFailureSlot(tag, inputWords(arguments_), materialTag);
    return {
      group: cekCoreGroup(3n, 36, tag),
      choice: slot === undefined ? null : { failureSlot: slot },
    };
  };
  const { kind } = witness;
  if (kind === "executeBuiltinDirect")
    return { group: cekCoreGroup(3n, 30, witness.tag) };
  if (kind === "executeBuiltinFailure")
    return { group: cekCoreGroup(3n, 38, witness.tag) };
  if (kind === "executeBuiltinSemanticMemory") return semantics(witness.tag, 1);
  if (
    kind === "executeBuiltinSemantic" ||
    kind === "executeBuiltinStaged" ||
    kind === "executeBuiltinPv11Loop"
  )
    return semantics(witness.tag);
  if (kind === "executeBuiltinSerialise") return semantics(51n);
  if (kind === "executeBuiltinWriteBits") return semantics(80n);
  if (kind === "executeBuiltinSemanticFailure")
    return failure(
      witness.tag,
      witness.arguments,
      witness.material.constructorIndex ?? 0,
    );
  if (
    kind === "executeBuiltinStagedFailure" ||
    kind === "executeBuiltinPv11LoopFailure"
  )
    return failure(witness.tag, witness.arguments);
  if (kind === "executeBuiltinWriteBitsFailure")
    return failure(80n, witness.arguments);
  return undefined;
};
const validatorRoute = (
  witness: MidgardCekCoreStepWitness,
): string[] | undefined => {
  const chosen = validatorChoice(witness);
  if (chosen?.group === undefined || chosen.choice === null) return undefined;
  const route = cekCoreRoute(chosen.group, chosen.choice);
  return route === undefined ? undefined : [...route];
};

/** A byte string first argument of `words` words, as a semantic constant. */
const semanticBytes = (words: bigint): MidgardCekDirectValueWitness => ({
  kind: "semanticConstant",
  witness: {
    typeCbor: Uint8Array.of(0x9f, 0x01, 0xff),
    payload: { root: ROOT, cborLength: 8n * words + 3n, memory: words },
    memory: words,
  },
});

/** The size classes of a failure's first argument group 7's roots route
 * writeBits by: no semantic constant, the loop's longest input, and one word
 * past it. */
const FIRST_ARGUMENTS: readonly (readonly MidgardCekDirectValueWitness[])[] = [
  [OPAQUE],
  [semanticBytes(512n)],
  [semanticBytes(513n)],
  [semanticBytes(8_192n)],
  [semanticBytes(8_193n)],
];

/** For each arm that routes by the tag, the witness our executor writes for
 * a step of `tag` over `arguments_` on the route the validators take it on;
 * none on a loop's route, whose witnesses the runs hold. */
const ARM_WITNESSES: Readonly<
  Record<
    number,
    (
      tag: bigint,
      arguments_: readonly MidgardCekDirectValueWitness[],
    ) => MidgardCekCoreStepWitness | undefined
  >
> = {
  30: (tag, arguments_) => ({
    kind: "executeBuiltinDirect",
    tag,
    arguments: arguments_,
    result: OPAQUE,
  }),
  31: (tag, arguments_) => {
    const witness: MidgardCekCoreStepWitness = {
      kind: "executeBuiltinSemantic",
      tag,
      arguments: arguments_,
      result: OPAQUE,
      material: NO_MATERIAL,
    };
    const stage = validatorRoute(witness)?.at(-1);
    if (stage !== undefined && isCekCoreLoopStage(stage)) return undefined;
    return cekCoreStagedSemanticStage(tag) === null
      ? witness
      : {
          kind: "executeBuiltinStaged",
          tag,
          arguments: arguments_,
          result: OPAQUE,
          material: NO_STAGED_MATERIAL,
          stagedOperands: [],
        };
  },
  36: (tag, arguments_) => {
    const slot = cekCoreFailureSlot(tag, inputWords(arguments_));
    if (slot === 2 || (slot !== undefined && slot >= 3 && slot <= 6))
      return undefined;
    return slot === 1
      ? stagedFail(tag, arguments_)
      : {
          kind: "executeBuiltinSemanticFailure",
          tag,
          arguments: arguments_,
          material: NO_MATERIAL,
        };
  },
  38: (tag, arguments_) => ({
    kind: "executeBuiltinFailure",
    tag,
    arguments: arguments_,
  }),
};

describe("the CEK core's routes, per arm, tag and size class", () => {
  it.each(Object.keys(ARM_WITNESSES).map(Number))(
    "plans a step of arm %s for each tag and size class through the route the validators take it on, in the witness our executor writes there",
    (arm) => {
      let planned = 0;
      for (const tag of TAGS)
        for (const arguments_ of arm === 36 ? FIRST_ARGUMENTS : [[OPAQUE]]) {
          const witness = ARM_WITNESSES[arm]!(tag, arguments_);
          if (witness === undefined) continue;
          const expected = validatorRoute(witness);
          const at = `tag ${tag.toString()}, ${witness.kind}, ${String(inputWords(arguments_))} words`;
          expect(plannedRoute(cekCoreGroup(3n, arm, tag), witness), at).toEqual(
            expected,
          );
          if (expected !== undefined) planned += 1;
        }
      expect(planned).toBeGreaterThan(0);
    },
  );

  it("plans each step our executor writes in the runs through the route its arm, tag and size select", () => {
    const pool = runPool();
    const kinds = new Set<string>();
    for (const witness of pool) {
      const chosen = validatorChoice(witness);
      if (chosen === undefined) continue;
      kinds.add(witness.kind);
      const expected = validatorRoute(witness);
      expect(expected, witness.kind).toBeDefined();
      expect(plannedRoute(chosen.group, witness), witness.kind).toEqual(
        expected,
      );
    }
    expect([...kinds].sort()).toEqual(
      [
        "executeBuiltinDirect",
        "executeBuiltinFailure",
        "executeBuiltinSemantic",
        "executeBuiltinSemanticFailure",
        "executeBuiltinStaged",
        "executeBuiltinSerialise",
        "executeBuiltinWriteBits",
        "executeBuiltinStagedFailure",
        "executeBuiltinWriteBitsFailure",
      ].sort(),
    );
  });

  it("refuses a failure whose witness the route group 7's roots take it on does not take, and a builtin the roots refuse", () => {
    expect(
      plannedRoute(7, stagedFail(80n, [semanticBytes(512n)])),
    ).toBeUndefined();
    expect(
      plannedRoute(7, {
        kind: "executeBuiltinWriteBitsFailure",
        arguments: [semanticBytes(513n)],
        input: new Uint8Array(4_104),
        indices: [],
      }),
    ).toBeUndefined();
    expect(cekCoreFailureSlot(87n, null, 0)).toBe(0);
    expect(cekCoreFailureSlot(87n, null, 1)).toBe(7);
    expect(cekCoreFailureSlot(88n, null)).toBeUndefined();
    expect(cekCoreFailureSlot(101n, null)).toBeUndefined();
    expect(plannedRoute(7, stagedFail(101n, [OPAQUE]))).toBeUndefined();
  });
});
