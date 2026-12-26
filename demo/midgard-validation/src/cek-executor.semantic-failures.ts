import type { Bytes } from "./cek-builtin.argument-kinds.js";
import { builtinValueToDirectWitness } from "./cek-builtin.evaluate-direct-builtin.js";
import {
  type MidgardCekDirectValueWitness,
  semanticizeMidgardCekDirectConstant,
} from "./cek-builtin.js";
import { midgardCekDirectBuiltinBudget } from "./cek-builtin.selected-control-result.js";
import { encodeCardanoInteger } from "./cek-constant.semantic-data.js";
import type { MidgardCekBuiltinBudget } from "./cek-cost.js";
import {
  buildMidgardCekDataIntegerNode,
  encodeMidgardCekDataTreeInteger,
} from "./cek-data-tree.js";
import type { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import type {
  MidgardCekCoreStepWitness,
  MidgardCekSemanticBuiltinWitness,
} from "./cek-machine.midgard-cek-core-step-witness.js";
import {
  BLS_SCALAR_BOUND,
  EXP_MOD_BOUND,
  outsideSignedBound,
} from "./cek-machine.verify-semantic-failures.js";
import { UPLCConst } from "./uplc-constant.js";

const ZERO_BUDGET: MidgardCekBuiltinBudget = Object.freeze({
  cpu: 0n,
  memory: 0n,
});
const INTEGER_TYPE = Object.freeze({ kind: "integer" as const });

export const bigintGcd = (a: bigint, b: bigint): bigint => {
  let x = a < 0n ? -a : a;
  let y = b < 0n ? -b : b;
  while (y !== 0n) {
    const t = x % y;
    x = y;
    y = t;
  }
  return x;
};

const modInverse = (a: bigint, m: bigint): bigint => {
  let oldR = a;
  let r = m;
  let oldS = 1n;
  let s = 0n;
  while (r !== 0n) {
    const q = oldR / r;
    [oldR, r] = [r, oldR - q * r];
    [oldS, s] = [s, oldS - q * s];
  }
  return ((oldS % m) + m) % m;
};

const modPow = (base: bigint, exp: bigint, mod: bigint): bigint => {
  let result = 1n % mod;
  let b = ((base % mod) + mod) % mod;
  let e = exp;
  while (e > 0n) {
    if ((e & 1n) === 1n) result = (result * b) % mod;
    b = (b * b) % mod;
    e >>= 1n;
  }
  return result;
};

export const evaluateExpModBigInt = (
  base: bigint,
  exp: bigint,
  mod: bigint,
):
  | { readonly kind: "ok"; readonly value: bigint }
  | { readonly kind: "gcdFailure"; readonly divisor: bigint } => {
  if (mod === 1n) return { kind: "ok", value: 0n };
  const bMod = ((base % mod) + mod) % mod;
  if (exp === 0n) return { kind: "ok", value: 1n };
  if (exp < 0n) {
    const d = bigintGcd(bMod, mod);
    if (d > 1n) return { kind: "gcdFailure", divisor: d };
    return { kind: "ok", value: modPow(modInverse(bMod, mod), -exp, mod) };
  }
  return { kind: "ok", value: modPow(bMod, exp, mod) };
};

export type SemanticDirectInterceptorResult =
  | {
      readonly kind: "handled";
      readonly witness: MidgardCekCoreStepWitness;
      readonly budget: MidgardCekBuiltinBudget;
      readonly outcome: "failure";
    }
  | {
      readonly kind: "handled";
      readonly witness: MidgardCekCoreStepWitness;
      readonly budget: MidgardCekBuiltinBudget;
      readonly outcome: "success";
      readonly resultRoot: Bytes;
    }
  | {
      readonly kind: "reveal";
      readonly arguments: readonly MidgardCekDirectValueWitness[];
    }
  | null;

const failureOutcome = (
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
  material: MidgardCekSemanticBuiltinWitness,
  budget: MidgardCekBuiltinBudget,
): SemanticDirectInterceptorResult => ({
  kind: "handled",
  outcome: "failure",
  witness: {
    kind: "executeBuiltinSemanticFailure",
    tag,
    arguments: arguments_,
    material,
  },
  budget,
});

/**
 * Handles Wave 6b-Part1 O(1) semantic failures (`59n/66n`, `56n/63n`, `87n`),
 * `87n` `stagedExpModGcd` success/GCD-failure when any arg is compacted or
 * doesn't fit direct, and reveals small compacted bytes/scalars for direct
 * BLS builtins (`59n/66n`, `56n/63n`).
 */
export const interceptCompactBlsOrExpMod = (
  store: MidgardCekSemanticStore,
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
  roots: readonly Bytes[],
  directFits: boolean,
): SemanticDirectInterceptorResult => {
  if (tag === 59n || tag === 66n) {
    const arg0 = arguments_[0];
    if (arg0?.kind !== "semanticConstant") return null;
    const info = store.constant(roots[0]!, arg0);
    const node = store.node(info.dataRoot);
    if (node.kind !== "bytes") return null;
    const expected = tag === 59n ? 48n : 96n;
    if (node.bytesLength !== expected) {
      return failureOutcome(
        tag,
        [arg0],
        {
          dataNodes: [node],
          listNodes: [],
          pairNodes: [],
          scalarPreimages: [],
        },
        ZERO_BUDGET,
      );
    }
    const bytes = store.blob(node.bytesRoot);
    return {
      kind: "reveal",
      arguments: [builtinValueToDirectWitness(UPLCConst.byteString(bytes))],
    };
  }
  if (tag === 56n || tag === 63n) {
    const [arg0, arg1] = arguments_;
    if (arg0?.kind !== "semanticConstant") return null;
    const info = store.constant(roots[0]!, arg0);
    const node = store.node(info.dataRoot);
    if (node.kind !== "integer") return null;
    const scalar = store.integer(info.dataRoot);
    if (outsideSignedBound(scalar, BLS_SCALAR_BOUND)) {
      const compactedArgs = arguments_.map(semanticizeMidgardCekDirectConstant);
      return failureOutcome(
        tag,
        compactedArgs,
        {
          dataNodes: [node],
          listNodes: [],
          pairNodes: [],
          scalarPreimages:
            node.memory >= 69n ? [] : [encodeMidgardCekDataTreeInteger(scalar)],
        },
        midgardCekDirectBuiltinBudget(tag, compactedArgs),
      );
    }
    const revealed0 = builtinValueToDirectWitness(UPLCConst.int(scalar));
    return { kind: "reveal", arguments: [revealed0, arg1!] };
  }
  if (tag === 87n) {
    const allDirect =
      arguments_.every((a) => a.kind === "constant") && directFits;
    const infos = [0, 1, 2].map((i) =>
      store.constant(roots[i]!, arguments_[i]!),
    );
    const nodes = infos.map((info) => store.node(info.dataRoot));
    const [b, e, m] = infos.map((info) => store.integer(info.dataRoot)) as [
      bigint,
      bigint,
      bigint,
    ];
    const [bNode, eNode, mNode] = nodes as [
      (typeof nodes)[0],
      (typeof nodes)[0],
      (typeof nodes)[0],
    ];
    if (allDirect) {
      // Direct Failure.hs handles <= 56-word Euclidean GCD in group 14; past
      // 56 words, route non-invertible e < 0 failures to O(1) stagedExpModGcd.
      const mWords = mNode.memory - 4n;
      if (
        !(
          mWords > 56n &&
          e < 0n &&
          m > 1n &&
          !outsideSignedBound(m, EXP_MOD_BOUND) &&
          !outsideSignedBound(b, EXP_MOD_BOUND) &&
          !outsideSignedBound(e, EXP_MOD_BOUND) &&
          bigintGcd(b, m) > 1n
        )
      ) {
        return null;
      }
    }
    const compactedArgs = arguments_.map(semanticizeMidgardCekDirectConstant);
    const budget = midgardCekDirectBuiltinBudget(87n, compactedArgs);
    if (m <= 0n || outsideSignedBound(m, EXP_MOD_BOUND)) {
      const mMem = mNode.memory - 4n;
      return failureOutcome(
        87n,
        compactedArgs,
        {
          dataNodes: [mNode],
          listNodes: [],
          pairNodes: [],
          scalarPreimages:
            mMem >= 129n ? [] : [encodeMidgardCekDataTreeInteger(m)],
        },
        budget,
      );
    }
    if (m === 1n) {
      const added = store.addConstant(
        INTEGER_TYPE,
        store.addDataNode(buildMidgardCekDataIntegerNode(0n, store.addBlob)),
        () => encodeCardanoInteger(0n),
      );
      const result = semanticizeMidgardCekDirectConstant(added.result);
      return {
        kind: "handled",
        outcome: "success",
        resultRoot: added.root,
        budget,
        witness: {
          kind: "executeBuiltinSemantic",
          tag: 87n,
          arguments: compactedArgs,
          result,
          material: {
            dataNodes: [mNode],
            listNodes: [],
            pairNodes: [],
            scalarPreimages: [encodeMidgardCekDataTreeInteger(1n)],
          },
        },
      };
    }
    const rawM = encodeMidgardCekDataTreeInteger(m);
    if (outsideSignedBound(b, EXP_MOD_BOUND)) {
      return failureOutcome(
        87n,
        compactedArgs,
        {
          dataNodes: [mNode, bNode],
          listNodes: [],
          pairNodes: [],
          scalarPreimages:
            bNode.memory >= 133n
              ? [rawM]
              : [rawM, encodeMidgardCekDataTreeInteger(b)],
        },
        budget,
      );
    }
    if (outsideSignedBound(e, EXP_MOD_BOUND)) {
      return failureOutcome(
        87n,
        compactedArgs,
        {
          dataNodes: [mNode, eNode],
          listNodes: [],
          pairNodes: [],
          scalarPreimages:
            eNode.memory >= 133n
              ? [rawM]
              : [rawM, encodeMidgardCekDataTreeInteger(e)],
        },
        budget,
      );
    }
    const rawB = encodeMidgardCekDataTreeInteger(b);
    const rawE = encodeMidgardCekDataTreeInteger(e);
    const evaluated = evaluateExpModBigInt(b, e, m);
    if (evaluated.kind === "gcdFailure") {
      return failureOutcome(
        87n,
        compactedArgs,
        {
          constructorIndex: 1,
          dataNodes: [bNode, eNode, mNode],
          listNodes: [],
          pairNodes: [],
          scalarPreimages: [
            rawB,
            rawE,
            rawM,
            encodeMidgardCekDataTreeInteger(evaluated.divisor),
          ],
        },
        budget,
      );
    }
    const added = store.addConstant(
      INTEGER_TYPE,
      store.addDataNode(
        buildMidgardCekDataIntegerNode(evaluated.value, store.addBlob),
      ),
      () => encodeCardanoInteger(evaluated.value),
    );
    const result = semanticizeMidgardCekDirectConstant(added.result);
    return {
      kind: "handled",
      outcome: "success",
      resultRoot: added.root,
      budget,
      witness: {
        kind: "executeBuiltinSemantic",
        tag: 87n,
        arguments: compactedArgs,
        result,
        material: {
          dataNodes: [bNode, eNode, mNode],
          listNodes: [],
          pairNodes: [],
          scalarPreimages: [rawB, rawE, rawM],
        },
      },
    };
  }
  return null;
};
