import {
  type MidgardCekDataListNode,
  type MidgardCekDataNode,
} from "@al-ft/midgard-core";

import { sameBytes } from "./bytes.js";
import { sameConstantType } from "./cek-builtin.argument-kinds.js";
import {
  hashMidgardCekDirectValueWitness,
  type MidgardCekDirectValueWitness,
} from "./cek-builtin.js";
import {
  decodeMidgardCekConstantWitness,
  midgardCekConstantMemorySize,
  type MidgardCekConstantType,
} from "./cek-constant.js";
import {
  constantMemoryFromPayloadNode,
  exactTopMaterial,
} from "./cek-machine.data-node-topology-matches.js";
import { type MidgardCekSemanticBuiltinWitness } from "./cek-machine.midgard-cek-core-step-witness.js";
import {
  constantParts,
  dataNodeSummary,
  type DataSequenceSummary,
  type DataSummary,
  listSequenceFromNode,
} from "./cek-machine.verify-case-select.js";
import { dataListLinkMatches } from "./cek-machine.verify-map-conversion-start.js";
import {
  listDataSummary,
  prependListSequence,
  resultMatchesParts,
  sameDataSummary,
  semanticSummary,
} from "./cek-machine.verify-semantic-builtin-control.js";
import { DataConstr, DataI, DataList } from "./uplc-data.js";

export const semanticListSource = (
  source: MidgardCekDirectValueWitness,
  node: MidgardCekDataNode,
  lists: readonly MidgardCekDataListNode[],
): {
  readonly element: MidgardCekConstantType;
  readonly sequence: DataSequenceSummary;
  readonly memory: bigint;
} | null => {
  const parts = constantParts(source);
  const sequence = listSequenceFromNode(node);
  if (
    parts === null ||
    parts.type.kind !== "list" ||
    sequence === null ||
    !exactTopMaterial(parts.payload, node, lists, []) ||
    (source.kind !== "constant" &&
      parts.memory !== constantMemoryFromPayloadNode(parts.type, node))
  ) {
    return null;
  }
  return {
    element: parts.type.element,
    sequence,
    memory: parts.memory,
  };
};

/**
 * The words a semantic list item's Data payload commits above its constant
 * memory, as `semanticizeMidgardCekDirectConstant` commits it: none for a Data
 * item, one Data node of four words for an integer, byte-string or data-pair
 * item, and an empty constructor of four words over a one-word unit or
 * boolean. Any other element type has no such relation and must be revealed.
 */
export const listItemPayloadWords = (
  element: MidgardCekConstantType,
): bigint | null => {
  switch (element.kind) {
    case "data":
      return 0n;
    case "integer":
    case "bytes":
      return 4n;
    case "pair":
      return element.first.kind === "data" && element.second.kind === "data"
        ? 4n
        : null;
    case "unit":
    case "boolean":
      return 3n;
    case "string":
    case "list":
    case "blsG1":
    case "blsG2":
    case "blsMillerLoopResult":
    case "array":
    case "value":
      return null;
  }
};

/**
 * Whether a list item's summary memory is bound to its constant memory: a
 * revealed item's summary is computed from its payload, and a semantic item's
 * summary memory, which its value root does not commit, must match its
 * root-bound memory by its element type.
 */
const listItemSummaryMemoryIsBound = (
  item: MidgardCekDirectValueWitness,
  element: MidgardCekConstantType,
  parts: { readonly payload: DataSummary; readonly memory: bigint },
): boolean => {
  if (item.kind === "constant") return true;
  const words = listItemPayloadWords(element);
  return words !== null && parts.payload.memory === parts.memory + words;
};

const semanticListConstructSource = (
  source: MidgardCekDirectValueWitness,
  node: MidgardCekDataNode,
  lists: readonly MidgardCekDataListNode[],
): {
  readonly element: MidgardCekConstantType;
  readonly sequence: DataSequenceSummary;
  readonly memory: bigint;
} | null => {
  const parts = constantParts(source);
  const sequence = listSequenceFromNode(node);
  if (
    parts === null ||
    parts.type.kind !== "list" ||
    sequence === null ||
    parts.memory < 0n ||
    (sequence.length === 0n && parts.memory !== 0n) ||
    !exactTopMaterial(parts.payload, node, lists, [])
  ) {
    return null;
  }
  return {
    element: parts.type.element,
    sequence,
    memory: parts.memory,
  };
};

export const verifySemanticTrace = (
  arguments_: readonly MidgardCekDirectValueWitness[],
  result: MidgardCekDirectValueWitness,
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (
    arguments_.length !== 2 ||
    material.dataNodes.length !== 0 ||
    material.listNodes.length !== 0 ||
    material.pairNodes.length !== 0 ||
    material.scalarPreimages.length !== 0
  ) {
    return false;
  }
  const msg = constantParts(arguments_[0]!);
  return (
    msg !== null &&
    msg.type.kind === "string" &&
    msg.memory >= 0n &&
    sameBytes(
      hashMidgardCekDirectValueWitness(result),
      hashMidgardCekDirectValueWitness(arguments_[1]!),
    )
  );
};

export const verifySemanticArraySelect = (
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
  result: MidgardCekDirectValueWitness,
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (
    (tag !== 89n && tag !== 90n) ||
    arguments_.length !== 1 ||
    material.dataNodes.length !== 1 ||
    material.pairNodes.length !== 0 ||
    material.scalarPreimages.length !== 0
  ) {
    return false;
  }
  const node = material.dataNodes[0]!;
  const sequence = listSequenceFromNode(node);
  const expectedListCount =
    node.kind === "list" && node.itemsCount > 0n ? 1 : 0;
  if (sequence === null || material.listNodes.length !== expectedListCount) {
    return false;
  }
  const source = constantParts(arguments_[0]!);
  if (
    source === null ||
    source.memory < 0n ||
    !exactTopMaterial(source.payload, node, material.listNodes, [])
  ) {
    return false;
  }
  if (tag === 89n) {
    return (
      source.type.kind === "array" &&
      source.memory === sequence.length &&
      resultMatchesParts(
        result,
        { kind: "integer" },
        semanticSummary(new DataI(sequence.length)),
        1n,
      )
    );
  }
  return (
    source.type.kind === "list" &&
    resultMatchesParts(
      result,
      { kind: "array", element: source.type.element },
      source.payload,
      sequence.length,
    )
  );
};

export const verifySemanticList = (
  tag: bigint,
  arguments_: readonly MidgardCekDirectValueWitness[],
  result: MidgardCekDirectValueWitness,
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (
    material.pairNodes.length !== 0 ||
    material.scalarPreimages.length !== 0
  ) {
    return false;
  }
  if (tag === 31n || tag === 35n) {
    if (material.dataNodes.length !== 1) return false;
    const node = material.dataNodes[0]!;
    const expectedListCount =
      node.kind === "list" && node.itemsCount > 0n ? 1 : 0;
    if (material.listNodes.length !== expectedListCount) return false;
    const source = semanticListConstructSource(
      arguments_[0]!,
      node,
      material.listNodes,
    );
    if (source === null) return false;
    if (tag === 31n) {
      if (arguments_.length !== 3) return false;
      const selected =
        source.sequence.length === 0n ? arguments_[1]! : arguments_[2]!;
      return sameBytes(
        hashMidgardCekDirectValueWitness(result),
        hashMidgardCekDirectValueWitness(selected),
      );
    }
    return (
      arguments_.length === 1 &&
      resultMatchesParts(
        result,
        { kind: "boolean" },
        semanticSummary(
          new DataConstr(source.sequence.length === 0n ? 1n : 0n, []),
        ),
        1n,
      )
    );
  }
  if (tag === 32n) {
    if (arguments_.length !== 2 || material.dataNodes.length !== 1) {
      return false;
    }
    const node = material.dataNodes[0]!;
    const expectedListCount =
      node.kind === "list" && node.itemsCount > 0n ? 1 : 0;
    if (material.listNodes.length !== expectedListCount) return false;
    const source = semanticListConstructSource(
      arguments_[1]!,
      node,
      material.listNodes,
    );
    const item = constantParts(arguments_[0]!);
    if (
      source === null ||
      item === null ||
      item.memory < 0n ||
      !sameConstantType(item.type, source.element) ||
      !listItemSummaryMemoryIsBound(arguments_[0]!, source.element, item)
    ) {
      return false;
    }
    return resultMatchesParts(
      result,
      { kind: "list", element: source.element },
      listDataSummary(prependListSequence(item.payload, source.sequence)),
      item.memory + source.memory,
    );
  }
  if ((tag !== 33n && tag !== 34n) || arguments_.length !== 1) return false;
  const opened = semanticListHeadAndTail(arguments_[0]!, material);
  if (opened === null) return false;
  return tag === 33n
    ? resultMatchesParts(
        result,
        opened.element,
        opened.head.summary,
        opened.head.memory,
      )
    : resultMatchesParts(
        result,
        { kind: "list", element: opened.element },
        listDataSummary(opened.tail.sequence),
        opened.tail.memory,
      );
};

/**
 * Opens a non-empty list constant into its head and tail from the head
 * material, as `headList`/`tailList` and `case` on a list read it.
 */
export const semanticListHeadAndTail = (
  source: MidgardCekDirectValueWitness,
  material: MidgardCekSemanticBuiltinWitness,
): {
  readonly element: MidgardCekConstantType;
  readonly head: { readonly summary: DataSummary; readonly memory: bigint };
  readonly tail: {
    readonly sequence: DataSequenceSummary;
    readonly memory: bigint;
  };
} | null => {
  if (
    material.pairNodes.length !== 0 ||
    material.scalarPreimages.length !== 0 ||
    material.dataNodes.length !== 2 ||
    (material.listNodes.length !== 1 && material.listNodes.length !== 2)
  ) {
    return null;
  }
  const [sourceNode, headNode] = material.dataNodes;
  const [firstLink, tailLink] = material.listNodes;
  if (
    sourceNode === undefined ||
    headNode === undefined ||
    firstLink === undefined ||
    firstLink.length <= 0n ||
    (firstLink.length === 1n) !== (tailLink === undefined)
  ) {
    return null;
  }
  const opened = semanticListSource(source, sourceNode, [firstLink]);
  let headMemory: bigint | null;
  if (source.kind === "constant" && opened !== null) {
    const decoded = decodeMidgardCekConstantWitness(source.witness);
    if (
      !(decoded.payload instanceof DataList) ||
      decoded.payload.list.length === 0 ||
      !sameDataSummary(
        semanticSummary(decoded.payload.list[0]!),
        dataNodeSummary(headNode),
      )
    ) {
      return null;
    }
    headMemory = midgardCekConstantMemorySize(
      opened.element,
      decoded.payload.list[0]!,
    );
  } else {
    headMemory = constantMemoryFromPayloadNode(
      opened?.element ?? { kind: "data" },
      headNode,
    );
  }
  if (
    opened === null ||
    headMemory === null ||
    firstLink.length !== opened.sequence.length ||
    !dataListLinkMatches(firstLink, headNode, tailLink ?? null)
  ) {
    return null;
  }
  return {
    element: opened.element,
    head: { summary: dataNodeSummary(headNode), memory: headMemory },
    tail: {
      sequence: {
        root: firstLink.tail,
        length: firstLink.length - 1n,
        payloadCborLength:
          firstLink.payloadCborLength - firstLink.headCborLength,
        memory: firstLink.memory - firstLink.headMemory,
      },
      memory: opened.memory - headMemory,
    },
  };
};

export const verifySemanticChooseData = (
  arguments_: readonly MidgardCekDirectValueWitness[],
  result: MidgardCekDirectValueWitness,
  material: MidgardCekSemanticBuiltinWitness,
): boolean => {
  if (
    arguments_.length !== 6 ||
    material.dataNodes.length !== 1 ||
    material.scalarPreimages.length !== 0
  ) {
    return false;
  }
  const source = constantParts(arguments_[0]!);
  const node = material.dataNodes[0]!;
  if (
    source === null ||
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
  const selected =
    node.kind === "constrSmall" || node.kind === "constrLarge"
      ? arguments_[1]!
      : node.kind === "map"
        ? arguments_[2]!
        : node.kind === "list"
          ? arguments_[3]!
          : node.kind === "integer"
            ? arguments_[4]!
            : arguments_[5]!;
  return sameBytes(
    hashMidgardCekDirectValueWitness(result),
    hashMidgardCekDirectValueWitness(selected),
  );
};
