import {
  type MidgardCekDataNode,
  type MidgardCekMachineState,
} from "@al-ft/midgard-core";

import { sameBytes } from "./bytes.js";
import { constrIndexIsOutOfRange } from "./cek-builtin.constr-data-index.js";
import { type MidgardCekDirectValueWitness } from "./cek-builtin.js";
import { evaluateExpModBigInt } from "./cek-executor.semantic-failures.js";
import {
  canonicalIntegerLeaf,
  exactTopMaterial,
} from "./cek-machine.data-node-topology-matches.js";
import { type MidgardCekSemanticBuiltinWitness } from "./cek-machine.midgard-cek-core-step-witness.js";
import {
  builtinRootMatches,
  constantParts,
  type DataSummary,
} from "./cek-machine.verify-case-select.js";
import {
  resultMatchesParts,
  semanticSummary,
} from "./cek-machine.verify-semantic-builtin-control.js";
import { semanticListSource } from "./cek-machine.verify-semantic-list.js";
import { plutusDataFromCborIterative } from "./plutus-data-iterative.decode.js";
import { DataI } from "./uplc-data.js";

/** `outside_signed_bound_v1(value, bound)` for power-of-two `bound` (matches Plutarch `pquot`). */
export const outsideSignedBound = (value: bigint, bound: bigint): boolean =>
  (2n * value + 1n) / bound !== 0n;

export const BLS_SCALAR_BOUND = 1n << 4096n;
export const EXP_MOD_BOUND = 1n << 8192n;

const intOutOfBound = (
  payload: DataSummary,
  node: MidgardCekDataNode,
  scalarPreimages: readonly Uint8Array[],
  memThreshold: bigint,
  bound: bigint,
): boolean => {
  if (scalarPreimages.length === 0) {
    return (
      node.kind === "integer" &&
      exactTopMaterial(payload, node, [], []) &&
      payload.memory >= memThreshold
    );
  }
  if (scalarPreimages.length !== 1) return false;
  const value = canonicalIntegerLeaf(payload, node, scalarPreimages[0]!);
  return value !== null && outsideSignedBound(value, bound);
};

const constrDataIndexFails = (
  arguments_: readonly MidgardCekDirectValueWitness[],
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (
    arguments_.length !== 2 ||
    material.dataNodes.length !== 1 ||
    material.listNodes.length !== 0 ||
    material.pairNodes.length !== 0
  ) {
    return false;
  }
  const index = constantParts(arguments_[0]!);
  const node = material.dataNodes[0]!;
  if (index === null || index.type.kind !== "integer") return false;
  if (material.scalarPreimages.length === 0) {
    return (
      node.kind === "integer" &&
      exactTopMaterial(index.payload, node, [], []) &&
      index.payload.memory >= 6n
    );
  }
  if (material.scalarPreimages.length !== 1) return false;
  const value = canonicalIntegerLeaf(
    index.payload,
    node,
    material.scalarPreimages[0]!,
  );
  return value !== null && constrIndexIsOutOfRange(value);
};

const verifyExpModGcdFailureMaterial = (
  arguments_: readonly MidgardCekDirectValueWitness[],
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (
    arguments_.length !== 3 ||
    material.dataNodes.length !== 3 ||
    material.listNodes.length !== 0 ||
    material.pairNodes.length !== 0 ||
    material.scalarPreimages.length !== 4
  ) {
    return false;
  }
  const bP = constantParts(arguments_[0]!);
  const eP = constantParts(arguments_[1]!);
  const mP = constantParts(arguments_[2]!);
  if (
    bP?.type.kind !== "integer" ||
    eP?.type.kind !== "integer" ||
    mP?.type.kind !== "integer" ||
    bP.memory !== bP.payload.memory - 4n ||
    eP.memory !== eP.payload.memory - 4n ||
    mP.memory !== mP.payload.memory - 4n
  ) {
    return false;
  }
  const b = canonicalIntegerLeaf(
    bP.payload,
    material.dataNodes[0]!,
    material.scalarPreimages[0]!,
  );
  const e = canonicalIntegerLeaf(
    eP.payload,
    material.dataNodes[1]!,
    material.scalarPreimages[1]!,
  );
  const m = canonicalIntegerLeaf(
    mP.payload,
    material.dataNodes[2]!,
    material.scalarPreimages[2]!,
  );
  const divDecoded = plutusDataFromCborIterative(material.scalarPreimages[3]!);
  if (
    b === null ||
    e === null ||
    m === null ||
    !(divDecoded instanceof DataI)
  ) {
    return false;
  }
  const d = divDecoded.int;
  return (
    m > 1n &&
    !outsideSignedBound(m, EXP_MOD_BOUND) &&
    !outsideSignedBound(b, EXP_MOD_BOUND) &&
    !outsideSignedBound(e, EXP_MOD_BOUND) &&
    e < 0n &&
    d > 1n &&
    b % d === 0n &&
    m % d === 0n
  );
};

const verifyExpModFailureMaterial = (
  arguments_: readonly MidgardCekDirectValueWitness[],
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (material.constructorIndex === 1) {
    return verifyExpModGcdFailureMaterial(arguments_, material);
  }
  if (
    arguments_.length !== 3 ||
    material.listNodes.length !== 0 ||
    material.pairNodes.length !== 0 ||
    (material.dataNodes.length !== 1 && material.dataNodes.length !== 2)
  ) {
    return false;
  }
  const bP = constantParts(arguments_[0]!);
  const eP = constantParts(arguments_[1]!);
  const mP = constantParts(arguments_[2]!);
  if (
    bP?.type.kind !== "integer" ||
    eP?.type.kind !== "integer" ||
    mP?.type.kind !== "integer" ||
    bP.memory !== bP.payload.memory - 4n ||
    eP.memory !== eP.payload.memory - 4n ||
    mP.memory !== mP.payload.memory - 4n
  ) {
    return false;
  }
  const modNode = material.dataNodes[0]!;
  if (material.dataNodes.length === 1) {
    if (material.scalarPreimages.length === 0) {
      return (
        modNode.kind === "integer" &&
        exactTopMaterial(mP.payload, modNode, [], []) &&
        mP.memory >= 129n
      );
    }
    if (material.scalarPreimages.length !== 1) return false;
    const m = canonicalIntegerLeaf(
      mP.payload,
      modNode,
      material.scalarPreimages[0]!,
    );
    return m !== null && (m <= 0n || outsideSignedBound(m, EXP_MOD_BOUND));
  }
  const argNode = material.dataNodes[1]!;
  if (material.scalarPreimages.length < 1) return false;
  const m = canonicalIntegerLeaf(
    mP.payload,
    modNode,
    material.scalarPreimages[0]!,
  );
  if (m === null || m <= 1n) return false;
  const restSp = material.scalarPreimages.slice(1);
  const targetPayload = exactTopMaterial(bP.payload, argNode, [], [])
    ? bP.payload
    : eP.payload;
  return intOutOfBound(targetPayload, argNode, restSp, 133n, EXP_MOD_BOUND);
};

export const verifySemanticBuiltinFailure = (
  tag: bigint,
  pre: MidgardCekMachineState,
  arguments_: readonly MidgardCekDirectValueWitness[],
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (!builtinRootMatches(pre, tag, arguments_)) return false;
  if (tag === 87n) return verifyExpModFailureMaterial(arguments_, material);
  if (
    material.constructorIndex !== undefined &&
    material.constructorIndex !== 0
  )
    return false;
  if (tag === 37n) return constrDataIndexFails(arguments_, material);
  if (tag === 59n || tag === 66n) {
    if (
      arguments_.length !== 1 ||
      material.dataNodes.length !== 1 ||
      material.listNodes.length !== 0 ||
      material.pairNodes.length !== 0 ||
      material.scalarPreimages.length !== 0
    ) {
      return false;
    }
    const src = constantParts(arguments_[0]!);
    const srcNode = material.dataNodes[0]!;
    return (
      src !== null &&
      src.type.kind === "bytes" &&
      src.memory === src.payload.memory - 4n &&
      exactTopMaterial(src.payload, srcNode, [], []) &&
      srcNode.kind === "bytes" &&
      srcNode.bytesLength !== (tag === 59n ? 48n : 96n)
    );
  }
  if (tag === 60n || tag === 67n) {
    if (
      arguments_.length !== 2 ||
      material.dataNodes.length !== 1 ||
      material.listNodes.length !== 0 ||
      material.pairNodes.length !== 0 ||
      material.scalarPreimages.length !== 0
    ) {
      return false;
    }
    const msg = constantParts(arguments_[0]!);
    const dst = constantParts(arguments_[1]!);
    const dstNode = material.dataNodes[0]!;
    return (
      msg !== null &&
      dst !== null &&
      msg.type.kind === "bytes" &&
      msg.memory === msg.payload.memory - 4n &&
      msg.memory <= 8_192n &&
      dst.type.kind === "bytes" &&
      dst.memory === dst.payload.memory - 4n &&
      exactTopMaterial(dst.payload, dstNode, [], []) &&
      dstNode.kind === "bytes" &&
      dstNode.bytesLength > 255n
    );
  }
  if (tag === 56n || tag === 63n) {
    if (
      arguments_.length !== 2 ||
      material.dataNodes.length !== 1 ||
      material.listNodes.length !== 0 ||
      material.pairNodes.length !== 0
    ) {
      return false;
    }
    const scalar = constantParts(arguments_[0]!);
    const point = constantParts(arguments_[1]!);
    const scalarNode = material.dataNodes[0]!;
    return (
      scalar !== null &&
      point !== null &&
      point.type.kind === (tag === 56n ? "blsG1" : "blsG2") &&
      point.memory === (tag === 56n ? 18n : 36n) &&
      scalar.type.kind === "integer" &&
      scalar.memory === scalar.payload.memory - 4n &&
      intOutOfBound(
        scalar.payload,
        scalarNode,
        material.scalarPreimages,
        69n,
        BLS_SCALAR_BOUND,
      )
    );
  }
  if (
    arguments_.length !== 1 ||
    material.dataNodes.length !== 1 ||
    material.scalarPreimages.length !== 0
  ) {
    return false;
  }
  const source = constantParts(arguments_[0]!);
  const node = material.dataNodes[0]!;
  if (source === null) return false;
  if (tag === 33n || tag === 34n) {
    const list = semanticListSource(arguments_[0]!, node, material.listNodes);
    return material.pairNodes.length === 0 && list?.sequence.length === 0n;
  }
  if (
    tag < 42n ||
    tag > 46n ||
    source.type.kind !== "data" ||
    source.memory !== source.payload.memory ||
    !exactTopMaterial(
      source.payload,
      node,
      material.listNodes,
      material.pairNodes,
    )
  ) {
    return false;
  }
  if (tag === 42n) {
    return node.kind !== "constrSmall" && node.kind !== "constrLarge";
  }
  if (tag === 43n) return node.kind !== "map";
  if (tag === 44n) return node.kind !== "list";
  if (tag === 45n) return node.kind !== "integer";
  return node.kind === "bytes"
    ? false
    : sameBytes(source.payload.root, source.payload.root);
};

export const verifyExpModSuccess = (
  arguments_: readonly MidgardCekDirectValueWitness[],
  result: MidgardCekDirectValueWitness,
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (
    arguments_.length !== 3 ||
    material.listNodes.length !== 0 ||
    material.pairNodes.length !== 0 ||
    (material.constructorIndex !== undefined && material.constructorIndex !== 0)
  ) {
    return false;
  }
  const bP = constantParts(arguments_[0]!);
  const eP = constantParts(arguments_[1]!);
  const mP = constantParts(arguments_[2]!);
  if (
    bP?.type.kind !== "integer" ||
    eP?.type.kind !== "integer" ||
    mP?.type.kind !== "integer" ||
    bP.memory !== bP.payload.memory - 4n ||
    eP.memory !== eP.payload.memory - 4n ||
    mP.memory !== mP.payload.memory - 4n
  ) {
    return false;
  }
  if (
    material.dataNodes.length === 1 &&
    material.scalarPreimages.length === 1
  ) {
    const m = canonicalIntegerLeaf(
      mP.payload,
      material.dataNodes[0]!,
      material.scalarPreimages[0]!,
    );
    return (
      m === 1n &&
      resultMatchesParts(
        result,
        { kind: "integer" },
        semanticSummary(new DataI(0n)),
        1n,
      )
    );
  }
  if (
    material.dataNodes.length !== 3 ||
    material.scalarPreimages.length !== 3
  ) {
    return false;
  }
  const b = canonicalIntegerLeaf(
    bP.payload,
    material.dataNodes[0]!,
    material.scalarPreimages[0]!,
  );
  const e = canonicalIntegerLeaf(
    eP.payload,
    material.dataNodes[1]!,
    material.scalarPreimages[1]!,
  );
  const m = canonicalIntegerLeaf(
    mP.payload,
    material.dataNodes[2]!,
    material.scalarPreimages[2]!,
  );
  if (b === null || e === null || m === null) return false;
  if (m <= 0n || outsideSignedBound(m, EXP_MOD_BOUND)) return false;
  if (
    m > 1n &&
    (outsideSignedBound(b, EXP_MOD_BOUND) ||
      outsideSignedBound(e, EXP_MOD_BOUND))
  ) {
    return false;
  }
  const evaluated = evaluateExpModBigInt(b, e, m);
  if (evaluated.kind !== "ok") return false;
  const expectedSum = semanticSummary(new DataI(evaluated.value));
  return resultMatchesParts(
    result,
    { kind: "integer" },
    expectedSum,
    expectedSum.memory - 4n,
  );
};
