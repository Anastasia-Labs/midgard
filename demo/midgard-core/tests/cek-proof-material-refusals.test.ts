import { describe, expect, it } from "vitest";

import {
  commitMidgardCekBlob,
  encodeMidgardCekSequenceNode,
  encodeMidgardCekTermNode,
  encodeMidgardCekValueNode,
  hashMidgardCekProgramMaterialPreimage,
  type MidgardCekProgramMaterialEntry,
  type MidgardCekProgramMaterialKind,
  verifyMidgardCekProgramMaterial,
} from "../src/cek-proof.js";
import {
  encodeMidgardCekDataListNode,
  encodeMidgardCekDataNode,
  encodeMidgardCekDataPairNode,
  type MidgardCekDataNode,
} from "../src/cek-semantic.js";
import type { Hash32 } from "../src/codec/hash.js";
import { hash } from "./cek-proof.make-nested-list-constant-program-material.js";

const programMaterialEntry = (
  kind: MidgardCekProgramMaterialKind,
  preimage: Buffer,
): MidgardCekProgramMaterialEntry => ({
  kind,
  root: hashMidgardCekProgramMaterialPreimage(kind, preimage),
  preimage,
});

const one = hash(1);
const two = hash(2);
const term = (node: Parameters<typeof encodeMidgardCekTermNode>[0]) =>
  programMaterialEntry("term", encodeMidgardCekTermNode(node));
const dataNode = (node: MidgardCekDataNode) =>
  programMaterialEntry("dataNode", encodeMidgardCekDataNode(node));

/** A constant term whose semantic Data root is the first entry of `data`. */
const constantOver = (
  data: readonly MidgardCekProgramMaterialEntry[],
): readonly MidgardCekProgramMaterialEntry[] => {
  const typeBlob = commitMidgardCekBlob(Buffer.from("9f01ff", "hex"));
  const value = programMaterialEntry(
    "value",
    encodeMidgardCekValueNode({
      kind: "constant",
      typeRoot: typeBlob.root,
      payloadRoot: data[0]!.root,
      payloadLength: 1n,
      semanticRoot: data[0]!.root,
      memory: 1n,
    }),
  );
  return [
    term({ kind: "constant", value: value.root }),
    value,
    ...data,
    ...[...typeBlob.nodes.entries()].map(
      ([rootHex, node]): MidgardCekProgramMaterialEntry => ({
        kind: node.kind === "chunk" ? "blobChunk" : "blobBranch",
        root: Buffer.from(rootHex, "hex") as Hash32,
        preimage: node.preimage,
      }),
    ),
  ];
};

const sequence = programMaterialEntry(
  "sequence",
  encodeMidgardCekSequenceNode({ head: one, tail: two, length: 1n }),
);
const dataList = programMaterialEntry(
  "dataList",
  encodeMidgardCekDataListNode({
    head: one,
    headCborLength: 1n,
    headMemory: 1n,
    tail: two,
    length: 1n,
    payloadCborLength: 1n,
    memory: 1n,
  }),
);
const dataPair = programMaterialEntry(
  "dataPair",
  encodeMidgardCekDataPairNode({
    key: one,
    keyCborLength: 1n,
    keyMemory: 1n,
    value: two,
    valueCborLength: 1n,
    valueMemory: 1n,
    tail: hash(3),
    length: 1n,
    payloadCborLength: 2n,
    memory: 2n,
  }),
);
const sizes = { cborLength: 1n, memory: 1n } as const;

describe("CEK program material refusals", () => {
  it.each<{
    readonly name: string;
    readonly material: readonly MidgardCekProgramMaterialEntry[];
    readonly error: RegExp;
  }>([
    {
      name: "empty constr with non-canonical root",
      material: [
        term({ kind: "constr", tag: 0n, termsCount: 0n, termsRoot: one }),
      ],
      error: /empty CEK constr sequence/u,
    },
    {
      name: "empty case with non-canonical root",
      material: [
        term({
          kind: "case",
          scrutinee: one,
          branchesCount: 0n,
          branchesRoot: two,
        }),
      ],
      error: /empty CEK case sequence/u,
    },
    {
      name: "one-item sequence with non-canonical tail",
      material: [
        term({
          kind: "constr",
          tag: 0n,
          termsCount: 1n,
          termsRoot: sequence.root,
        }),
        sequence,
      ],
      error: /one-item CEK sequence/u,
    },
    {
      name: "empty Data constructor with non-canonical root",
      material: constantOver([
        dataNode({
          kind: "constrSmall",
          constructor: 0n,
          fieldsCount: 0n,
          fieldsRoot: one,
          ...sizes,
        }),
      ]),
      error: /empty CEK Data constructor/u,
    },
    {
      name: "empty Data map with non-canonical root",
      material: constantOver([
        dataNode({ kind: "map", entriesCount: 0n, entriesRoot: one, ...sizes }),
      ]),
      error: /empty CEK Data map/u,
    },
    {
      name: "empty Data list node with non-canonical root",
      material: constantOver([
        dataNode({ kind: "list", itemsCount: 0n, itemsRoot: one, ...sizes }),
      ]),
      error: /empty CEK Data list/u,
    },
    {
      name: "one-item Data list with non-canonical tail",
      material: constantOver([
        dataNode({
          kind: "list",
          itemsCount: 1n,
          itemsRoot: dataList.root,
          ...sizes,
        }),
        dataList,
      ]),
      error: /one-item CEK Data list/u,
    },
    {
      name: "one-item Data pair with non-canonical tail",
      material: constantOver([
        dataNode({
          kind: "map",
          entriesCount: 1n,
          entriesRoot: dataPair.root,
          ...sizes,
        }),
        dataPair,
      ]),
      error: /one-item CEK Data pair list/u,
    },
  ])("refuses $name", ({ material, error }) => {
    expect(() =>
      verifyMidgardCekProgramMaterial(material[0]!.root, material),
    ).toThrow(error);
  });
});
