import {
  MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
  type MidgardCekContinuationFrame,
  type MidgardCekMachineState,
} from "@al-ft/midgard-core";

import {
  type MidgardCekConstantValueWitness,
  type MidgardCekDirectValueWitness,
} from "./cek-builtin.js";
import {
  decodeMidgardCekConstantWitness,
  midgardCekConstantMemorySize,
  type MidgardCekConstantType,
} from "./cek-constant.js";
import { commitMidgardCekDataTree } from "./cek-data-tree.js";
import {
  type Bytes,
  errorSuccessor,
  exactState,
  rootHex,
  type SequenceNode,
} from "./cek-executor.build-midgard-cek-execution-graph.js";
import { midgardCekSemanticTopMaterial } from "./cek-executor.semantic-step.js";
import { type MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import { readMidgardCekSemanticData } from "./cek-executor.structural-executor-data.js";
import {
  constantMemoryFromPayloadNode,
  listMemoryIsReadFromNode,
} from "./cek-machine.data-node-topology-matches.js";
import {
  type MidgardCekCoreStepWitness,
  MidgardCekErrorCodes,
  type MidgardCekSemanticBuiltinWitness,
} from "./cek-machine.js";
import { planCaseConstantMemoryHops } from "./cek-semantic-memory-loop.js";
import { type Data, DataConstr, DataI, DataList } from "./uplc-data.js";

type DataTree = ReturnType<typeof commitMidgardCekDataTree>;

/** The executor state a `case` on a constant reads and extends. */
export type CaseConstantHost = {
  readonly store: MidgardCekSemanticStore;
  readonly constant: (
    root: Bytes,
  ) => MidgardCekConstantValueWitness | undefined;
  readonly addSequence: (node: SequenceNode) => Bytes;
  readonly addContinuation: (frame: MidgardCekContinuationFrame) => Bytes;
  readonly record: (
    witness: MidgardCekCoreStepWitness,
    post: MidgardCekMachineState,
  ) => void;
};

/**
 * The type, payload and committed tree of a scrutinee, with the tree's nodes
 * installed in the store.
 */
const resolve = (
  store: MidgardCekSemanticStore,
  value: MidgardCekConstantValueWitness,
): {
  readonly type: MidgardCekConstantType;
  readonly payload: Data;
  readonly tree: DataTree;
} => {
  const resolved =
    value.kind === "constant"
      ? decodeMidgardCekConstantWitness(value.witness)
      : {
          type: store.typeOf(value.witness.typeCbor),
          payload: readMidgardCekSemanticData(
            store,
            value.witness.payload.root,
          ),
        };
  const tree = commitMidgardCekDataTree(resolved.payload);
  store.installTree(tree);
  return { ...resolved, tree };
};

/** Adds the constant of `type` holding `payload` and returns its value root. */
const addValue = (
  store: MidgardCekSemanticStore,
  type: MidgardCekConstantType,
  payload: Data,
): Bytes => {
  const tree = commitMidgardCekDataTree(payload);
  store.installTree(tree);
  return store.addConstant(type, tree.root).root;
};

type Selected =
  | {
      readonly tag: bigint;
      readonly values: readonly (readonly [MidgardCekConstantType, Data])[];
    }
  | "missing"
  | "unsupported";

const EMPTY_MATERIAL: MidgardCekSemanticBuiltinWitness = Object.freeze({
  dataNodes: [],
  listNodes: [],
  pairNodes: [],
  scalarPreimages: [],
});

const MEMORY_LOOP_MATERIAL: MidgardCekSemanticBuiltinWitness = Object.freeze({
  constructorIndex: 1,
  emptyLoopMarker: true,
  dataNodes: [],
  listNodes: [],
  pairNodes: [],
  scalarPreimages: [],
});

const needsSemanticMemoryLoop = (
  host: CaseConstantHost,
  type: MidgardCekConstantType,
  tree: DataTree,
): boolean => {
  if (type.kind === "list") return !listMemoryIsReadFromNode(type.element);
  if (type.kind !== "pair") return false;
  const top = host.store.node(tree.root);
  if (top.kind !== "constrSmall" || top.fieldsCount !== 2n) return false;
  const l1 = host.store.link(top.fieldsRoot);
  const l2 = host.store.link(l1.tail);
  return (
    constantMemoryFromPayloadNode(type.first, host.store.node(l1.head)) ===
      null ||
    constantMemoryFromPayloadNode(type.second, host.store.node(l2.head)) ===
      null
  );
};

/** Cardano's `caseBuiltinNoData`: the branch and the values it receives. */
const select = (
  type: MidgardCekConstantType,
  payload: Data,
  count: bigint,
): Selected => {
  switch (type.kind) {
    case "unit":
      return count === 1n ? { tag: 0n, values: [] } : "missing";
    case "boolean":
      if (payload instanceof DataConstr && payload.constr === 1n) {
        return count === 2n ? { tag: 1n, values: [] } : "missing";
      }
      return count === 1n || count === 2n ? { tag: 0n, values: [] } : "missing";
    case "integer": {
      const value = payload instanceof DataI ? payload.int : -1n;
      return value >= 0n && value < count
        ? { tag: value, values: [] }
        : "missing";
    }
    case "list": {
      if (!(payload instanceof DataList)) return "missing";
      const [head, ...tail] = payload.list;
      if (head === undefined) {
        return count === 2n ? { tag: 1n, values: [] } : "missing";
      }
      return count === 1n || count === 2n
        ? {
            tag: 0n,
            values: [
              [type.element, head],
              [type, new DataList(tail)],
            ],
          }
        : "missing";
    }
    case "pair": {
      if (!(payload instanceof DataConstr) || count !== 1n) return "missing";
      const [first, second] = payload.fields;
      return {
        tag: 0n,
        values: [
          [type.first, first!],
          [type.second, second!],
        ],
      };
    }
    case "string":
    case "bytes":
    case "data":
    case "blsG1":
    case "blsG2":
    case "blsMillerLoopResult":
    case "array":
    case "value":
      return "unsupported";
  }
};

/**
 * The list or pair nodes a semantic scrutinee's values are read from: the
 * same material `headList`/`tailList` and `fstPair`/`sndPair` reveal.
 */
const semanticMaterial = (
  host: CaseConstantHost,
  type: MidgardCekConstantType,
  tree: DataTree,
): MidgardCekSemanticBuiltinWitness => {
  const { store } = host;
  const top = midgardCekSemanticTopMaterial(store, tree.root);
  const firstLink = top.listNodes[0];
  if (firstLink === undefined) {
    throw new Error("CEK case scrutinee is missing its first list link");
  }
  const firstNode = store.dataNodes.get(rootHex(firstLink.head));
  const secondLink =
    type.kind === "list" && firstLink.length === 1n
      ? undefined
      : store.dataLists.get(rootHex(firstLink.tail));
  if (firstNode === undefined) {
    throw new Error("CEK case scrutinee material is incomplete");
  }
  if (type.kind === "list") {
    return {
      dataNodes: [top.dataNodes[0]!, firstNode],
      listNodes:
        secondLink === undefined ? [firstLink] : [firstLink, secondLink],
      pairNodes: [],
      scalarPreimages: [],
    };
  }
  const secondNode =
    secondLink === undefined
      ? undefined
      : store.dataNodes.get(rootHex(secondLink.head));
  if (secondLink === undefined || secondNode === undefined) {
    throw new Error("CEK case scrutinee pair material is incomplete");
  }
  return {
    dataNodes: [top.dataNodes[0]!, firstNode, secondNode],
    listNodes: [firstLink, secondLink],
    pairNodes: [],
    scalarPreimages: [],
  };
};

/**
 * The shortest list of integers, bytestrings, booleans or units whose case
 * step is proved in its committed form. The committed step reads two links
 * and the head whatever the list's length, about 1.35M memory units; the
 * inline step rereads every item, about 150k to 180k more per item. At three
 * items the committed form is the cheaper one for booleans and units but not
 * yet for integers and bytestrings; from four on it is the cheaper one for all
 * four. The inline step is out of budget at about 76 one-word items.
 */
export const COMMITTED_LIST_CASE_MIN_LENGTH = 4n;

/** Element types whose committed list the case-constant arm can read. */
const COMMITTED_LIST_ELEMENTS: ReadonlySet<MidgardCekConstantType["kind"]> =
  new Set(["integer", "bytes", "boolean", "unit"]);

/**
 * Whether a case on this inline constant is proved in its committed form: an
 * integer of two or more words, which is past every branch index from its
 * memory alone, or a long enough list of committed-readable items.
 */
const committedScrutinee = (
  source: { readonly type: MidgardCekConstantType; readonly payload: Data },
  memory: bigint,
): boolean => {
  if (source.type.kind === "integer") return memory >= 2n;
  return (
    source.type.kind === "list" &&
    COMMITTED_LIST_ELEMENTS.has(source.type.element.kind) &&
    source.payload instanceof DataList &&
    BigInt(source.payload.list.length) >= COMMITTED_LIST_CASE_MIN_LENGTH
  );
};

/** Returns a constant into a case frame: one `returnCaseConstant` step. */
export const returnCaseConstant = (
  host: CaseConstantHost,
  pre: MidgardCekMachineState,
  frame: Extract<MidgardCekContinuationFrame, { kind: "case" }>,
): void => {
  const stored = host.constant(pre.focusRoot);
  if (stored === undefined) {
    throw new Error("CEK case scrutinee constant has no witness");
  }
  const source = resolve(host.store, stored);
  const memory = midgardCekConstantMemorySize(source.type, source.payload);
  const scrutinee: MidgardCekDirectValueWitness =
    stored.kind === "constant" && committedScrutinee(source, memory)
      ? {
          kind: "semanticConstant",
          witness: {
            typeCbor: stored.witness.typeCbor,
            payload: {
              root: source.tree.root,
              cborLength: source.tree.cborLength,
              memory: source.tree.memory,
            },
            memory,
          },
        }
      : stored;
  const selected = select(source.type, source.payload, frame.branchesCount);
  if (typeof selected === "string") {
    host.record(
      {
        kind: "returnCaseConstant",
        scrutinee,
        material: EMPTY_MATERIAL,
        branchesCount: frame.branchesCount,
        branchesRoot: frame.branchesRoot,
        capturedEnvironment: frame.environment,
        tail: frame.tail,
      },
      errorSuccessor(
        pre,
        selected === "missing"
          ? MidgardCekErrorCodes.CaseBranchMissing
          : MidgardCekErrorCodes.InvalidCaseScrutinee,
      ),
    );
    return;
  }
  // Values are pushed so that the first is applied first, as a
  // constructor's fields are.
  let valuesRoot: Bytes = MIDGARD_CEK_EMPTY_SEQUENCE_ROOT;
  const pushedRoots: Bytes[] = [];
  selected.values.forEach(([type, payload], index) => {
    const valRoot = addValue(host.store, type, payload);
    pushedRoots.push(valRoot);
    valuesRoot = host.addSequence({
      head: Buffer.from(valRoot),
      tail: Buffer.from(valuesRoot),
      length: BigInt(index + 1),
    });
  });
  const usesMemoryLoop =
    scrutinee.kind === "semanticConstant" &&
    selected.values.length === 2 &&
    needsSemanticMemoryLoop(host, source.type, source.tree);
  const witness: Extract<
    MidgardCekCoreStepWitness,
    { readonly kind: "returnCaseConstant" }
  > = usesMemoryLoop
    ? {
        kind: "returnCaseConstant",
        scrutinee,
        material: MEMORY_LOOP_MATERIAL,
        branchesCount: frame.branchesCount,
        branchesRoot: frame.branchesRoot,
        capturedEnvironment: frame.environment,
        tail: frame.tail,
        loopHops: planCaseConstantMemoryHops(
          host.store,
          source.tree.root,
          scrutinee.witness.typeCbor,
        ).hops,
        loopValues: [pushedRoots[0]!, pushedRoots[1]!],
      }
    : {
        kind: "returnCaseConstant",
        scrutinee,
        material:
          scrutinee.kind === "semanticConstant" && selected.values.length > 0
            ? semanticMaterial(host, source.type, source.tree)
            : EMPTY_MATERIAL,
        branchesCount: frame.branchesCount,
        branchesRoot: frame.branchesRoot,
        capturedEnvironment: frame.environment,
        tail: frame.tail,
      };
  host.record(
    witness,
    exactState(pre, {
      mode: "caseSelect",
      focusRoot: frame.branchesRoot,
      environmentRoot: valuesRoot,
      continuationRoot: host.addContinuation({
        kind: "caseSelect",
        environment: frame.environment,
        tail: frame.tail,
        valuesCount: BigInt(selected.values.length),
      }),
      auxiliary: selected.tag,
    }),
  );
};
