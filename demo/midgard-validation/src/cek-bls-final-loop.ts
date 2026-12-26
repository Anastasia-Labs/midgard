/**
 * Off-chain planner & verifier for Group 16 `cek_core_staged_bls_final_loop`
 * (`bls12_381_finalVerify`, tag 70, arm 37 with `Constr 2 []` expression
 * markers) for DAGs or expressions exceeding the 20-leaf / 20-depth direct cap.
 *
 * Mirrors `Midgard.Lib.Cek.Staged.BlsFinal` (`padvanceBlsFinal`) byte-for-byte.
 */
import {
  hashMidgardCekBlsExpressionNode,
  hashMidgardCekValueNode,
  MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
  type MidgardCekMachineState,
} from "@al-ft/midgard-core";
import { Constr, type Data } from "@lucid-evolution/lucid";
import { bls12_381 } from "@noble/curves/bls12-381.js";

import { sameBytes } from "./bytes.js";
import {
  BLS_R,
  type Fp12,
  FP12_ONE,
  fp12Mul,
  fp12ToList,
  planFp12FinalExpStages,
  planMillerLoopSubStages,
} from "./cek-bls-final-fp12.js";
import type { Bytes } from "./cek-builtin.argument-kinds.js";
import {
  cardanoBlsFinalVerify,
  cardanoBlsMillerLoop,
  cardanoBlsMulMlResult,
  type CardanoMlResult,
} from "./cek-builtin.cardano-exact-bls.js";
import { builtinValueToDirectWitness } from "./cek-builtin.evaluate-direct-builtin.js";
import {
  hashMidgardCekDirectArguments,
  hashMidgardCekDirectValueWitness,
  type MidgardCekBlsExpressionWitness,
  midgardCekDirectBuiltinBudget,
  type MidgardCekDirectValueWitness,
} from "./cek-builtin.js";
import {
  decodeMidgardCekConstantWitness,
  hashMidgardCekConstantWitness,
} from "./cek-constant.js";
import type { MidgardCekBuiltinBudget } from "./cek-cost.js";
import {
  exactState,
  sameState,
} from "./cek-machine.midgard-cek-builtin-argument-count.js";
import type { MidgardCekCoreStepWitness } from "./cek-machine.midgard-cek-core-step-witness.js";
import { compareBytesLex } from "./cek-pv11-value-shared.js";
import {
  type MidgardCekPlannedLoopHop,
  plannedLoopHop,
} from "./cek-semantic-memory-fold.js";
import { UPLCConst } from "./uplc-constant.js";
import { DataB } from "./uplc-data.js";

export const MIDGARD_CEK_DIRECT_BLS_FINAL_MAX_LEAVES = 20;
export const MIDGARD_CEK_DIRECT_BLS_FINAL_MAX_DEPTH = 20;
const MAX_DAG_EXPANSIONS_PER_HOP = 16;

const hex = (b: Uint8Array): string => Buffer.from(b).toString("hex");

type DagNode =
  | {
      readonly kind: "leaf";
      readonly root: Buffer;
      readonly depth: number;
      readonly leaves: number;
      readonly g1: Buffer;
      readonly g2: Buffer;
    }
  | {
      readonly kind: "multiply";
      readonly root: Buffer;
      readonly depth: number;
      readonly leaves: number;
      readonly leftRoot: Buffer;
      readonly rightRoot: Buffer;
    };

/** Walks a BLS expression DAG (memoized so shared sub-DAGs take linear time). */
const indexBlsDag = (
  expression: MidgardCekBlsExpressionWitness,
  byHash: Map<string, DagNode>,
): DagNode => {
  const seen = new Map<MidgardCekBlsExpressionWitness, DagNode>();
  const stack: { node: MidgardCekBlsExpressionWitness; done: boolean }[] = [
    { node: expression, done: false },
  ];
  while (stack.length > 0) {
    const { node, done } = stack.pop()!;
    if (seen.has(node)) continue;
    if (node.kind === "millerLoop") {
      const g1Dec = decodeMidgardCekConstantWitness(node.g1);
      const g2Dec = decodeMidgardCekConstantWitness(node.g2);
      if (
        g1Dec.type.kind !== "blsG1" ||
        g2Dec.type.kind !== "blsG2" ||
        !(g1Dec.payload instanceof DataB) ||
        !(g2Dec.payload instanceof DataB)
      ) {
        throw new Error("BLS DAG leaf requires G1/G2 byte strings");
      }
      const root = Buffer.from(
        hashMidgardCekBlsExpressionNode({
          kind: "millerLoop",
          g1Value: hashMidgardCekConstantWitness(node.g1),
          g2Value: hashMidgardCekConstantWitness(node.g2),
        }),
      );
      const entry: DagNode = {
        kind: "leaf",
        root,
        depth: 1,
        leaves: 1,
        g1: Buffer.from(g1Dec.payload.bytes),
        g2: Buffer.from(g2Dec.payload.bytes),
      };
      seen.set(node, entry);
      byHash.set(hex(root), entry);
    } else if (done) {
      const l = seen.get(node.left)!;
      const r = seen.get(node.right)!;
      const root = Buffer.from(
        hashMidgardCekBlsExpressionNode({
          kind: "multiply",
          left: l.root,
          right: r.root,
        }),
      );
      const entry: DagNode = {
        kind: "multiply",
        root,
        depth: Math.max(l.depth, r.depth) + 1,
        leaves: Math.min(21, l.leaves + r.leaves),
        leftRoot: l.root,
        rightRoot: r.root,
      };
      seen.set(node, entry);
      byHash.set(hex(root), entry);
    } else {
      stack.push(
        { node, done: true },
        { node: node.right, done: false },
        { node: node.left, done: false },
      );
    }
  }
  return seen.get(expression)!;
};

/** Returns whether `(leftExpr, rightExpr)` exceeds the 20-leaf / 20-depth direct cap. */
export const blsFinalExceedsDirectCap = (
  leftExpression: MidgardCekBlsExpressionWitness,
  rightExpression: MidgardCekBlsExpressionWitness,
): boolean => {
  const byHash = new Map<string, DagNode>();
  const l = indexBlsDag(leftExpression, byHash);
  const r = indexBlsDag(rightExpression, byHash);
  return (
    l.leaves + r.leaves > MIDGARD_CEK_DIRECT_BLS_FINAL_MAX_LEAVES ||
    l.depth > MIDGARD_CEK_DIRECT_BLS_FINAL_MAX_DEPTH ||
    r.depth > MIDGARD_CEK_DIRECT_BLS_FINAL_MAX_DEPTH
  );
};

type FrontierEntry = { readonly root: Buffer; readonly coeff: bigint };

const frontierData = (entries: readonly FrontierEntry[]): Data[] =>
  entries.map((e) => new Constr(0, [hex(e.root), e.coeff]));

const mergeFrontier = (
  entries: FrontierEntry[],
  key: Buffer,
  delta: bigint,
): FrontierEntry[] => {
  const out: FrontierEntry[] = [];
  let placed = false;
  for (const e of entries) {
    if (!placed) {
      const cmp = compareBytesLex(key, e.root);
      if (cmp < 0) {
        out.push({ root: key, coeff: delta }, e);
        placed = true;
        continue;
      }
      if (cmp === 0) {
        const s = e.coeff + delta;
        const c = s >= BLS_R ? s - BLS_R : s;
        if (c !== 0n) out.push({ root: e.root, coeff: c });
        placed = true;
        continue;
      }
    }
    out.push(e);
  }
  if (!placed) out.push({ root: key, coeff: delta });
  return out;
};

const evaluateNativeFrontier = (
  frontier: readonly FrontierEntry[],
  byHash: ReadonlyMap<string, DagNode>,
): boolean => {
  if (frontier.length === 0) return true;
  const leafMl = (e: FrontierEntry, negate: boolean): CardanoMlResult => {
    const node = byHash.get(hex(e.root));
    if (node?.kind !== "leaf")
      throw new Error("expected leaf in native finish");
    let g1 = bls12_381.G1.Point.fromBytes(node.g1);
    if (!g1.is0()) {
      const c = negate ? (BLS_R - e.coeff) % BLS_R : e.coeff;
      g1 = c === 0n ? bls12_381.G1.Point.ZERO : g1.multiply(c);
    }
    return cardanoBlsMillerLoop(g1.toBytes(true), node.g2);
  };
  const lhs = leafMl(frontier[0]!, false);
  if (frontier.length === 1) {
    return cardanoBlsFinalVerify(lhs, bls12_381.fields.Fp12.ONE);
  }
  let rhs = leafMl(frontier[1]!, true);
  for (let i = 2; i < frontier.length; i += 1) {
    rhs = cardanoBlsMulMlResult(rhs, leafMl(frontier[i]!, true));
  }
  return cardanoBlsFinalVerify(lhs, rhs);
};

export type BlsFinalStagedEvaluation = Readonly<{
  result: MidgardCekDirectValueWitness;
  budget: MidgardCekBuiltinBudget;
  hops: readonly MidgardCekPlannedLoopHop[];
}>;

/**
 * Evaluates a >20-leaf or >20-depth `bls12_381_finalVerify` DAG and plans
 * deterministic Group 16 (`stagedBlsFinalLoop`) hops.
 */
export const evaluateAndPlanBlsFinalStaged = (
  expectedLeftRoot: Bytes,
  expectedRightRoot: Bytes,
  leftExpression: MidgardCekBlsExpressionWitness,
  rightExpression: MidgardCekBlsExpressionWitness,
): BlsFinalStagedEvaluation => {
  const byHash = new Map<string, DagNode>();
  const left = indexBlsDag(leftExpression, byHash);
  const right = indexBlsDag(rightExpression, byHash);
  if (
    !sameBytes(left.root, expectedLeftRoot) ||
    !sameBytes(right.root, expectedRightRoot)
  ) {
    throw new Error("staged BLS finalVerify expression root mismatch");
  }

  let frontier: FrontierEntry[] = sameBytes(left.root, right.root)
    ? []
    : compareBytesLex(left.root, right.root) < 0
      ? [
          { root: left.root, coeff: 1n },
          { root: right.root, coeff: BLS_R - 1n },
        ]
      : [
          { root: right.root, coeff: BLS_R - 1n },
          { root: left.root, coeff: 1n },
        ];

  const hops: MidgardCekPlannedLoopHop[] = [];
  let cursor = 0;

  // Phase 0: expand multiply nodes (highest depth first so shared sub-DAGs collapse).
  for (;;) {
    const expansions: Data[] = [];
    while (expansions.length < MAX_DAG_EXPANSIONS_PER_HOP) {
      let bestIdx = -1;
      let bestDepth = -1;
      for (let i = 0; i < frontier.length; i += 1) {
        const node = byHash.get(hex(frontier[i]!.root));
        if (node?.kind === "multiply" && node.depth > bestDepth) {
          bestDepth = node.depth;
          bestIdx = i;
        }
      }
      if (bestIdx < 0) break;
      const entry = frontier[bestIdx]!;
      const node = byHash.get(hex(entry.root))!;
      if (node.kind !== "multiply") break;
      expansions.push(
        new Constr(0, [
          hex(node.root),
          hex(node.leftRoot),
          hex(node.rightRoot),
        ]),
      );
      frontier = [
        ...frontier.slice(0, bestIdx),
        ...frontier.slice(bestIdx + 1),
      ];
      frontier = mergeFrontier(frontier, node.leftRoot, entry.coeff);
      frontier = mergeFrontier(frontier, node.rightRoot, entry.coeff);
    }
    if (expansions.length === 0) break;
    cursor += 1;
    const settled = frontier.length === 0;
    hops.push(
      plannedLoopHop(
        cursor,
        new Constr(0, [expansions]),
        settled ? null : new Constr(0, [frontierData(frontier)]),
      ),
    );
    if (settled) {
      const budget = midgardCekDirectBuiltinBudget(70n, [
        { kind: "blsMillerLoop", expressionRoot: left.root },
        { kind: "blsMillerLoop", expressionRoot: right.root },
      ]);
      return {
        result: builtinValueToDirectWitness(UPLCConst.bool(true), false),
        budget,
        hops,
      };
    }
  }

  const budget = midgardCekDirectBuiltinBudget(70n, [
    { kind: "blsMillerLoop", expressionRoot: left.root },
    { kind: "blsMillerLoop", expressionRoot: right.root },
  ]);

  // Phase 1a: <= 20 distinct leaves -> 1-hop native BLS finish.
  if (frontier.length <= MIDGARD_CEK_DIRECT_BLS_FINAL_MAX_LEAVES) {
    const boolVal = evaluateNativeFrontier(frontier, byHash);
    const leaves = frontier.map((e) => {
      const node = byHash.get(hex(e.root));
      if (node?.kind !== "leaf") throw new Error("expected leaf");
      return new Constr(0, [hex(node.g1), hex(node.g2)]);
    });
    cursor += 1;
    hops.push(plannedLoopHop(cursor, new Constr(1, [leaves]), null));
    return {
      result: builtinValueToDirectWitness(UPLCConst.bool(boolVal), false),
      budget,
      hops,
    };
  }

  // Phase 1b: > 20 distinct leaves -> 7-sub-stage Fp12 Miller loop per leaf
  // (`Constr 2` Chunk 0 + 6x `Constr 4 []` sub-stages 1..6; infinity = 1 hop).
  const NONE_MID = new Constr(1, []);
  let acc: Fp12 = FP12_ONE;
  for (let i = 0; i < frontier.length; i += 1) {
    const entry = frontier[i]!;
    const node = byHash.get(hex(entry.root));
    if (node?.kind !== "leaf") throw new Error("expected leaf");
    const tail = frontier.slice(i + 1);
    const tailD = frontierData(tail);
    const p0 = bls12_381.G1.Point.fromBytes(node.g1);
    const q0 = bls12_381.G2.Point.fromBytes(node.g2);
    const pScaled = p0.is0() ? p0 : p0.multiply(entry.coeff);
    if (pScaled.is0() || q0.is0()) {
      const fp12D = fp12ToList(acc);
      cursor += 1;
      hops.push(
        plannedLoopHop(
          cursor,
          new Constr(2, [hex(node.g1), hex(node.g2), 0n, 0n, 0n]),
          tail.length === 0
            ? new Constr(2, [0n, fp12D, []])
            : new Constr(1, [tailD, fp12D, NONE_MID]),
        ),
      );
      continue;
    }
    const pAff = pScaled.toAffine();
    const qAff = q0.toAffine();
    const accD = fp12ToList(acc);
    const { midStates, ml } = planMillerLoopSubStages(
      pAff.x,
      pAff.y,
      qAff.x.c0,
      qAff.x.c1,
      qAff.y.c0,
      qAff.y.c1,
    );
    const midStateOf = (s: (typeof midStates)[number]) =>
      new Constr(1, [
        tailD,
        accD,
        new Constr(0, [
          s.sub,
          s.tProj,
          s.fMid,
          pAff.x,
          pAff.y,
          qAff.x.c0,
          qAff.x.c1,
          qAff.y.c0,
          qAff.y.c1,
        ]),
      ]);
    cursor += 1;
    hops.push(
      plannedLoopHop(
        cursor,
        new Constr(2, [
          hex(node.g1),
          hex(node.g2),
          pAff.y,
          qAff.y.c0,
          qAff.y.c1,
        ]),
        midStateOf(midStates[0]!),
      ),
    );
    for (let s = 1; s < midStates.length; s += 1) {
      cursor += 1;
      hops.push(
        plannedLoopHop(cursor, new Constr(4, []), midStateOf(midStates[s]!)),
      );
    }
    acc = fp12Mul(acc, ml);
    const nextAccD = fp12ToList(acc);
    cursor += 1;
    hops.push(
      plannedLoopHop(
        cursor,
        new Constr(4, []),
        tail.length === 0
          ? new Constr(2, [0n, nextAccD, []])
          : new Constr(1, [tailD, nextAccD, NONE_MID]),
      ),
    );
  }

  // Phase 2: 11-stage split HHT Final Exponentiation (`stages 0..10`).
  const { stages, boolVal } = planFp12FinalExpStages(acc);
  for (const st of stages) {
    cursor += 1;
    hops.push(
      plannedLoopHop(
        cursor,
        new Constr(3, []),
        new Constr(2, [st.nextStage, st.fp12, st.aux]),
      ),
    );
  }
  cursor += 1;
  hops.push(plannedLoopHop(cursor, new Constr(3, []), null));

  return {
    result: builtinValueToDirectWitness(UPLCConst.bool(boolVal), false),
    budget,
    hops,
  };
};

/** Verifies a Group-16 `executeBuiltinBlsFinalStaged` core step. */
export const verifyBlsFinalStagedStep = (
  pre: MidgardCekMachineState,
  post: MidgardCekMachineState,
  witness: Extract<
    MidgardCekCoreStepWitness,
    { readonly kind: "executeBuiltinBlsFinalStaged" }
  >,
): boolean => {
  if (witness.hops.length === 0 || witness.hops.at(-1)!.stateCbor !== null) {
    return false;
  }
  const args: readonly MidgardCekDirectValueWitness[] = [
    { kind: "blsMillerLoop", expressionRoot: witness.leftRoot },
    { kind: "blsMillerLoop", expressionRoot: witness.rightRoot },
  ];
  const committed = hashMidgardCekDirectArguments(args);
  const expectedFocus = hashMidgardCekValueNode({
    kind: "builtin",
    tag: 70n,
    forcesRemaining: 0n,
    argumentsCount: committed.count,
    argumentsRoot: committed.root,
  });
  const budget = midgardCekDirectBuiltinBudget(70n, args);
  return (
    sameBytes(pre.focusRoot, expectedFocus) &&
    sameState(
      post,
      exactState(pre, {
        mode: "return",
        focusRoot: hashMidgardCekDirectValueWitness(witness.result),
        environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
        continuationRoot: pre.continuationRoot,
        auxiliary: 0n,
        cpuDelta: budget.cpu,
        memoryDelta: budget.memory,
      }),
    )
  );
};
