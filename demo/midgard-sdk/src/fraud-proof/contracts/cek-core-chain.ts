/** The unified 51-role, 17-group, 19-semantic-slot, 8-failure-slot CEK core
 * chain table: each stage's role and the stages it hands a step on to, the
 * entry stage of each core group, and the group/slot routing for every core
 * step. The stage titles, the settle's hop counts and the order the stages are
 * applied in are derived from the table once, here; `buildCekCoreStages`
 * (cek-core.ts) applies it over a blueprint. */
import { deploymentValidatorTitle as deployedTitle } from "@al-ft/midgard-core/deployment-manifest-identity";

/**
 * What each hop writes into the bound it carries on, past the binder: a
 * stage whose row names `facts` writes them, and every other hop keeps the
 * last written, none before the first.
 */
export type CekCoreFacts =
  | "builtinRoots"
  | "semanticArguments"
  | "semanticResult"
  | "mapStartArguments"
  | "mapStartBudget";

/**
 * Where a stage hands a step on to, which is what it is applied to before
 * the computation-thread policy:
 *
 * - `settle`: the settle itself, applied to the award hash and the 16 hop counts;
 * - `next`: one stage, the hop writing `facts` when the row names them;
 * - `semantics`: the semantics list a budget hop picks from by the builtin's
 *   semantics group (`0..18`), in group order;
 * - `failureList`: group 7's 2-parameter `cek_core_semantic_failure_roots`,
 *   applied to the 8-slot `failure_script_hashes` list before the thread policy.
 */
export type CekCoreSuccessor<Role extends string = CekCoreRole> =
  | Readonly<{ kind: "settle" }>
  | Readonly<{ kind: "next"; to: Role; facts?: CekCoreFacts }>
  | Readonly<{ kind: "semantics"; to: readonly Role[] }>
  | Readonly<{
      kind: "failureList";
      to: readonly Role[];
      tags: bigint;
      stagedTags: readonly (readonly [bigint, bigint])[];
      loopTag: bigint;
      loopInputWords: bigint;
    }>;

const SETTLES = { kind: "next", to: "settle" } as const;

const ROWS = {
  settle: { kind: "settle" },
  compute: SETTLES,
  machine: SETTLES,
  caseConstant: SETTLES,
  mapConversion: SETTLES,
  directScalar: SETTLES,
  directStructured: SETTLES,
  directScalarBudget: { kind: "semantics", to: ["directScalar"] },
  directStructuredBudget: { kind: "semantics", to: ["directStructured"] },
  directScalarRoots: {
    kind: "next",
    to: "directScalarBudget",
    facts: "builtinRoots",
  },
  directStructuredRoots: {
    kind: "next",
    to: "directStructuredBudget",
    facts: "builtinRoots",
  },
  semanticPair: SETTLES,
  semanticListConstruct: SETTLES,
  semanticListSelect: SETTLES,
  semanticChoose: SETTLES,
  semanticDataConstruct: SETTLES,
  semanticDataScalar: SETTLES,
  semanticDataMisc: SETTLES,
  stagedBytes: SETTLES,
  stagedInteger: SETTLES,
  stagedProduct: SETTLES,
  semanticSerialiseLoop: SETTLES,
  stagedFailure: SETTLES,
  stagedConversion: SETTLES,
  stagedWriteBitsLoop: SETTLES,
  stagedMsmLoop: SETTLES,
  stagedPv11SeqLoop: SETTLES,
  stagedPv11ValueCoinLoop: SETTLES,
  stagedPv11ValueMapLoop: SETTLES,
  stagedExpModGcd: SETTLES,
  semanticMemoryLoop: SETTLES,
  stagedBlsFinalLoop: SETTLES,
  semanticBudget: {
    kind: "semantics",
    to: [
      "semanticPair",
      "semanticListConstruct",
      "semanticListSelect",
      "semanticChoose",
      "semanticDataConstruct",
      "semanticDataScalar",
      "semanticDataMisc",
      "stagedBytes",
      "stagedInteger",
      "stagedProduct",
      "semanticSerialiseLoop",
      "stagedConversion",
      "stagedWriteBitsLoop",
      "stagedMsmLoop",
      "stagedPv11SeqLoop",
      "stagedPv11ValueCoinLoop",
      "stagedExpModGcd",
      "stagedPv11ValueMapLoop",
      "semanticMemoryLoop",
    ],
  },
  semanticResult: {
    kind: "next",
    to: "semanticBudget",
    facts: "semanticResult",
  },
  semanticRoots: {
    kind: "next",
    to: "semanticResult",
    facts: "semanticArguments",
  },
  mapStartNodes: SETTLES,
  mapStartBudget: {
    kind: "next",
    to: "mapStartNodes",
    facts: "mapStartBudget",
  },
  mapStartRoots: {
    kind: "next",
    to: "mapStartBudget",
    facts: "mapStartArguments",
  },
  semanticFailureMaterial: SETTLES,
  semanticFailureRoots: {
    kind: "failureList",
    to: [
      "semanticFailureMaterial",
      "stagedFailure",
      "stagedWriteBitsLoop",
      "stagedMsmLoop",
      "stagedPv11SeqLoop",
      "stagedPv11ValueCoinLoop",
      "stagedPv11ValueMapLoop",
      "stagedExpModGcd",
    ],
    tags: 101n,
    stagedTags: [
      [0n, 25n],
      [52n, 53n],
      [71n, 86n],
    ],
    loopTag: 80n,
    loopInputWords: 512n,
  },
  blsFinal: SETTLES,
  blsRoots: { kind: "next", to: "blsFinal" },
  blsBudget: { kind: "next", to: "blsRoots" },
  failureBudget: SETTLES,
  failureKnown: { kind: "next", to: "failureBudget" },
  failureBlsUncompress: { kind: "next", to: "failureBudget" },
  typeFailureKinds: SETTLES,
  typeFailureRoots: { kind: "next", to: "typeFailureKinds" },
  pv11Roots: { kind: "next", to: "pv11Budget", facts: "builtinRoots" },
  pv11Budget: { kind: "next", to: "pv11Semantics" },
  pv11Semantics: SETTLES,
} as const;

/** A CEK core stage, by its role in the chain (51 roles). */
export type CekCoreRole = keyof typeof ROWS;

/** Each stage's successor, one row per role. */
export const CEK_CORE_CHAIN = Object.freeze(ROWS) satisfies Readonly<
  Record<CekCoreRole, CekCoreSuccessor>
>;

/** The entry stage of each core group (groups 0..16). */
export const CEK_CORE_GROUP_ENTRIES = Object.freeze([
  "compute",
  "machine",
  "mapConversion",
  "directScalarRoots",
  "directStructuredRoots",
  "semanticRoots",
  "mapStartRoots",
  "semanticFailureRoots",
  "blsBudget",
  "failureKnown",
  "typeFailureRoots",
  "caseConstant",
  "failureBlsUncompress",
  "pv11Roots",
  "pv11Budget",
  "semanticMemoryLoop",
  "stagedBlsFinalLoop",
] as const satisfies readonly CekCoreRole[]);

/** Every role, in table order (51 roles). */
export const CEK_CORE_ROLES = Object.freeze(Object.keys(ROWS) as CekCoreRole[]);

/** The stages `successor` names. */
export const cekCoreSuccessors = (
  successor: CekCoreSuccessor,
): readonly CekCoreRole[] => {
  switch (successor.kind) {
    case "settle":
      return [];
    case "next":
      return [successor.to];
    case "semantics":
    case "failureList":
      return successor.to;
  }
};

/** The deployment manifest's member for each role. */
export const cekCoreContractName = <Role extends CekCoreRole>(role: Role) =>
  `validationTraceDisputeCekCore${role[0]!.toUpperCase()}${role.slice(1)}` as `validationTraceDisputeCekCore${Capitalize<Role>}`;

/** The validator each role applies: its manifest member's. */
export const CEK_CORE_STAGE_TITLES: Readonly<Record<CekCoreRole, string>> =
  Object.freeze(
    Object.fromEntries(
      CEK_CORE_ROLES.map((role) => [
        role,
        deployedTitle(cekCoreContractName(role)),
      ]),
    ) as Record<CekCoreRole, string>,
  );

/** The roles with each role after the stages it names, so that a stage is
 * applied after its successors; throws on a cycle. */
const appliedOrder = (): readonly CekCoreRole[] => {
  const applied = new Set<CekCoreRole>();
  const open = new Set<CekCoreRole>();
  const visit = (role: CekCoreRole): void => {
    if (applied.has(role)) return;
    if (open.has(role))
      throw new Error(`the CEK core chain loops through ${role}`);
    open.add(role);
    cekCoreSuccessors(CEK_CORE_CHAIN[role]).forEach(visit);
    open.delete(role);
    applied.add(role);
  };
  CEK_CORE_ROLES.forEach(visit);
  return Object.freeze([...applied]);
};

/** The order `buildCekCoreStages` applies the stages in. */
export const CEK_CORE_APPLIED_ORDER = appliedOrder();

/** Each role's hops to the settle, the settle's own zero; throws for a stage
 * whose successors are not all as far from it. */
const hopsToSettle = (): ReadonlyMap<CekCoreRole, number> => {
  const hops = new Map<CekCoreRole, number>();
  for (const role of CEK_CORE_APPLIED_ORDER) {
    const after = new Set(
      cekCoreSuccessors(CEK_CORE_CHAIN[role]).map((next) => hops.get(next)),
    );
    if (after.size > 1)
      throw new Error(`${role}'s successors are not as far from the settle`);
    const [rest] = after;
    hops.set(role, rest === undefined ? 0 : rest + 1);
  }
  return hops;
};

const HOPS_TO_SETTLE = hopsToSettle();

/** The hops of each core group's chain (groups 0..16), which `settle` is
 * applied to. */
export const CEK_CORE_ARM_HOP_COUNTS: readonly bigint[] = Object.freeze(
  CEK_CORE_GROUP_ENTRIES.map((role) => BigInt(HOPS_TO_SETTLE.get(role)!)),
);

/** The choices a step makes along its group's chain: the semantics slot
 * (`0..18`) and group 7's failure slot (`0..7`). */
export type CekCoreChoice = Readonly<{
  semantics?: number;
  failureSlot?: number;
}>;

const nextStage = (
  successor: CekCoreSuccessor,
  choice: CekCoreChoice,
): CekCoreRole | null | undefined => {
  switch (successor.kind) {
    case "settle":
      return null;
    case "next":
      return successor.to;
    case "semantics":
      if (successor.to.length === 1) return successor.to[0];
      return choice.semantics === undefined
        ? null
        : successor.to[choice.semantics];
    case "failureList":
      return choice.failureSlot === undefined
        ? null
        : successor.to[choice.failureSlot];
  }
};

/**
 * The stages a step of core group `group` visits from its entry towards the
 * settle, in order, a loop once. Undefined for no such group, or a slot the
 * list has no stage for.
 */
export const cekCoreRoute = (
  group: number,
  choice: CekCoreChoice = {},
): readonly Exclude<CekCoreRole, "settle">[] | undefined => {
  const route: Exclude<CekCoreRole, "settle">[] = [];
  let stage: CekCoreRole | null | undefined = CEK_CORE_GROUP_ENTRIES[group];
  while (stage !== null && stage !== "settle") {
    if (stage === undefined) return undefined;
    route.push(stage);
    stage = nextStage(CEK_CORE_CHAIN[stage], choice);
  }
  return Object.freeze(route);
};

const FAILURE_LIST = CEK_CORE_CHAIN.semanticFailureRoots;

/** The builtins group 7's roots route to the staged failure hop. */
const STAGED_FAILURE_TAGS: ReadonlySet<bigint> = new Set(
  FAILURE_LIST.stagedTags.flatMap(([low, high]) =>
    Array.from({ length: Number(high - low) + 1 }, (_, at) => low + BigInt(at)),
  ),
);

/**
 * Mirrors `vtCekCoreSemanticFailureRoots`: returns the slot (`0..7`) into
 * `failure_script_hashes` for an arm-36 semantic failure step, or undefined
 * for a tag the roots validator refuses.
 */
export const cekCoreFailureSlot = (
  tag: bigint,
  inputWords: bigint | null,
  materialTag = 0,
): number | undefined => {
  if (tag < 0n || tag >= FAILURE_LIST.tags) return undefined;
  if (STAGED_FAILURE_TAGS.has(tag)) {
    return tag === FAILURE_LIST.loopTag &&
      inputWords !== null &&
      inputWords <= FAILURE_LIST.loopInputWords
      ? 2
      : 1;
  }
  if (tag < 87n) {
    if (tag === 60n || tag === 67n) {
      return inputWords !== null && inputWords > 8_192n ? 1 : 0;
    }
    return tag < 56n || tag === 56n || tag === 59n || tag === 63n || tag === 66n
      ? 0
      : undefined;
  }
  switch (tag) {
    case 87n:
      return materialTag === 0 ? 0 : materialTag === 1 ? 7 : undefined;
    case 91n:
      return 4;
    case 92n:
    case 93n:
      return 3;
    case 94n:
    case 100n:
      return 5;
    case 96n:
    case 97n:
    case 99n:
      return 6;
    default:
      return undefined;
  }
};

/**
 * Mirrors `cek_core_builtin_budget` (slot 18 override + `psemanticGroupV2`):
 * returns the `semanticBudget` slot (`0..18`) for an arm-31 semantic builtin
 * step, or undefined for an unsupported tag.
 */
export const cekCoreSemanticGroup = (
  tag: bigint,
  materialTag?: number,
): number | undefined => {
  if (tag < 0n || tag > 100n) return undefined;
  const t = Number(tag);
  if ((t === 29 || t === 30 || t === 33 || t === 34) && materialTag === 1)
    return 18;
  if (t >= 0 && t <= 9) return t >= 2 && t <= 6 ? 9 : 8;
  if (t >= 10 && t <= 25) return 7;
  if (t === 28) return 3;
  if (t === 29 || t === 30) return 0;
  if (t === 31 || t === 32 || t === 35) return 1;
  if (t === 33 || t === 34) return 2;
  if (t === 36) return 3;
  if (t === 37 || t === 42) return 4;
  if (t === 39 || t === 40 || t === 41 || t === 44 || t === 45 || t === 46)
    return 5;
  if (t >= 47 && t <= 50) return 6;
  if (t === 51) return 10;
  if (t === 53 || t === 60 || t === 67) return 7;
  if (
    t === 71 ||
    t === 72 ||
    (t >= 75 && t <= 79) ||
    t === 84 ||
    t === 85 ||
    t === 86
  )
    return 7;
  if (t === 73 || t === 74 || t === 82 || t === 83) return 11;
  if (t === 80) return 12;
  if (t === 87) return 16;
  if (t === 88 || t === 91) return 14;
  if (t === 89 || t === 90) return 2;
  if (t === 92 || t === 93) return 13;
  if (t === 94 || t === 95 || t === 100) return 15;
  if (t === 96 || t === 97 || t === 99) return 17;
  if (t === 98) return 5;
  return undefined;
};

const MODE = {
  compute: 0n,
  return: 1n,
  lookup: 2n,
  builtin: 3n,
  caseSelect: 6n,
  caseApply: 7n,
  semanticBuiltin: 8n,
} as const;

/**
 * Mirrors `pcoreGroupV2(mode, witness)`: returns the arm chain (`0..16`) for
 * a core step of `mode` with witness constructor `arm` (`ReturnCaseConstant`
 * arm 41 with `materialTag === 1` routes to group 15 `semanticMemoryLoop`, and
 * `ExecuteBuiltinBlsFinal` arm 37 with `materialTag === 2` routes to group 16
 * `stagedBlsFinalLoop`), or undefined for a pair the chain refuses.
 */
export const cekCoreGroup = (
  mode: bigint,
  arm: number,
  builtinTag?: bigint,
  materialTag?: number,
): number | undefined => {
  switch (mode) {
    case MODE.compute:
      return (arm >= 0 && arm <= 10) || arm === 40 ? 0 : undefined;
    case MODE.lookup:
      return arm === 11 || arm === 12 ? 1 : undefined;
    case MODE.return:
      if (arm === 41) {
        if (materialTag === undefined || materialTag === 0) return 11;
        return materialTag === 1 ? 15 : undefined;
      }
      return arm >= 13 && arm <= 27 ? 1 : undefined;
    case MODE.caseSelect:
      return arm === 28 ? 1 : undefined;
    case MODE.caseApply:
      return arm === 29 ? 1 : undefined;
    case MODE.semanticBuiltin:
      return arm >= 33 && arm <= 35 ? 2 : undefined;
    case MODE.builtin: {
      if (arm === 37) {
        if (materialTag === undefined || materialTag === 0 || materialTag === 1)
          return 8;
        return materialTag === 2 ? 16 : undefined;
      }
      if (arm === 38)
        return builtinTag === undefined
          ? undefined
          : builtinTag === 59n || builtinTag === 66n
            ? 12
            : builtinTag > 86n
              ? 14
              : 9;
      if (arm === 30)
        return builtinTag === undefined
          ? undefined
          : builtinTag > 86n
            ? 13
            : builtinTag >= 29n &&
                builtinTag <= 69n &&
                builtinTag !== 52n &&
                builtinTag !== 53n
              ? 4
              : 3;
      const groups: Readonly<Record<number, number>> = {
        31: 5,
        32: 6,
        36: 7,
        39: 10,
      };
      return groups[arm];
    }
    default:
      return undefined;
  }
};
