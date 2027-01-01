import {
  decodeMidgardCekDataListNode,
  decodeMidgardCekDataNode,
  decodeMidgardCekDataPairNode,
  decodeMidgardCekProgramBlobPreimage,
  decodeMidgardCekProgramMaterialEntry,
  decodeMidgardCekProgramSequencePreimage,
  decodeMidgardCekProgramTermPreimage,
  decodeMidgardCekProgramValuePreimage,
  encodeMidgardCekProgramMaterialEntry,
  encodeMidgardCekSequenceNode,
  encodeMidgardCekValueNode,
  type Hash32,
  hashMidgardCekContinuationFrame,
  hashMidgardCekEnvironmentNode,
  hashMidgardCekSequenceNode,
  hashMidgardCekValueNode,
  MIDGARD_CEK_EMPTY_CONTINUATION_ROOT,
  MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
  MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
  type MidgardCekContinuationFrame,
  type MidgardCekMachineState,
  type MidgardCekProgramMaterialEntry,
  type MidgardCekValueNode,
} from "@al-ft/midgard-core";

import { sameBytes } from "./bytes.js";
import {
  hashMidgardCekDirectValueWitness,
  type MidgardCekConstantValueWitness,
} from "./cek-builtin.js";
import { hashMidgardCekConstantWitness } from "./cek-constant.js";
import {
  type Bytes,
  type EnvironmentNode,
  MACHINE_STARTUP_CPU,
  MACHINE_STARTUP_MEMORY,
  type MidgardCekConstantWitnessEntry,
  rootHex,
  type SequenceNode,
} from "./cek-executor.build-midgard-cek-execution-graph.js";
import { MidgardCekSemanticStore } from "./cek-executor.semantic-store.js";
import { type MidgardCekStepRecorder } from "./cek-executor.step-recorder.js";
import {
  type MidgardCekCoreStepWitness,
  type MidgardCekEnvironmentSummary,
} from "./cek-machine.js";

/**
 * The state of one CEK execution: the machine state, the authenticated nodes
 * and runtime values it can read, and the recorder every step goes through.
 * The step rules are the classes that extend it.
 */
export abstract class StructuralMachine {
  protected state: MidgardCekMachineState;
  private readonly material = new Map<string, MidgardCekProgramMaterialEntry>();
  private readonly values = new Map<string, MidgardCekValueNode>();
  /** The witness last recorded per value root: what a value read returns. */
  protected readonly constants = new Map<
    string,
    MidgardCekConstantValueWitness
  >();
  protected readonly sequences = new Map<string, SequenceNode>();
  protected readonly store = new MidgardCekSemanticStore(
    (node) => this.addValue(node),
    (key, witness) => this.setConstant(key, witness),
  );
  protected readonly environments = new Map<string, EnvironmentNode>();
  private readonly continuations = new Map<
    string,
    MidgardCekContinuationFrame
  >();

  constructor(
    root: Bytes,
    material: Iterable<MidgardCekProgramMaterialEntry>,
    executionIndex: bigint,
    constantWitnesses: Iterable<MidgardCekConstantWitnessEntry>,
    protected readonly recorder: MidgardCekStepRecorder,
  ) {
    for (const entry of material) {
      const exact = decodeMidgardCekProgramMaterialEntry(
        encodeMidgardCekProgramMaterialEntry(entry),
      );
      const key = rootHex(exact.root);
      const prior = this.material.get(key);
      if (prior !== undefined) {
        if (
          prior.kind !== exact.kind ||
          !Buffer.from(prior.preimage).equals(exact.preimage)
        ) {
          throw new Error("CEK execution material contains a hash collision");
        }
        continue;
      }
      this.material.set(key, exact);
      if (exact.kind === "value") {
        const value = decodeMidgardCekProgramValuePreimage(exact.preimage);
        this.values.set(key, {
          kind: "constant",
          typeRoot: value.typeRoot,
          payloadRoot: value.payloadRoot,
          payloadLength: value.payloadLength,
          semanticRoot: value.semanticRoot,
          memory: value.memory,
        });
      } else if (exact.kind === "sequence") {
        this.sequences.set(
          key,
          decodeMidgardCekProgramSequencePreimage(exact.preimage),
        );
      } else if (exact.kind === "dataNode") {
        this.store.dataNodes.set(key, decodeMidgardCekDataNode(exact.preimage));
      } else if (exact.kind === "dataList") {
        this.store.dataLists.set(
          key,
          decodeMidgardCekDataListNode(exact.preimage),
        );
      } else if (exact.kind === "dataPair") {
        this.store.dataPairs.set(
          key,
          decodeMidgardCekDataPairNode(exact.preimage),
        );
      } else if (exact.kind === "blobChunk" || exact.kind === "blobBranch") {
        this.store.blobs.set(
          key,
          decodeMidgardCekProgramBlobPreimage(exact.kind, exact.preimage),
        );
      }
    }
    for (const [key, witness] of constantWitnesses) {
      const root =
        witness.kind === "constant"
          ? hashMidgardCekConstantWitness(witness.witness)
          : hashMidgardCekDirectValueWitness(witness);
      if (rootHex(root) !== key || this.values.get(key)?.kind !== "constant") {
        throw new Error(
          `CEK constant witness does not match authenticated value ${key}`,
        );
      }
      this.setConstant(key, witness);
      // A costly source constant reaches builtins through its semantic tree;
      // `computeConstant` names only its value root.
      const presented =
        witness.kind === "constant"
          ? this.store.costlySourcePresentation(root, witness)
          : null;
      if (presented !== null) this.constants.set(key, presented);
    }
    this.state = Object.freeze({
      mode: "compute",
      executionIndex,
      focusRoot: Buffer.from(root),
      environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
      continuationRoot: MIDGARD_CEK_EMPTY_CONTINUATION_ROOT,
      auxiliary: 0n,
      cpu: MACHINE_STARTUP_CPU,
      memory: MACHINE_STARTUP_MEMORY,
    });
  }

  /** The machine state the next transition starts from. */
  public get machineState(): MidgardCekMachineState {
    return this.state;
  }

  protected record(
    witness: MidgardCekCoreStepWitness,
    post: MidgardCekMachineState,
  ): void {
    this.recorder.record(this.state, post, witness);
    this.state = post;
  }

  protected term(root: Bytes) {
    const entry = this.material.get(rootHex(root));
    if (entry?.kind !== "term") {
      throw new Error(`missing authenticated CEK term ${rootHex(root)}`);
    }
    return decodeMidgardCekProgramTermPreimage(entry.preimage);
  }

  protected sequence(root: Bytes, length: bigint): SequenceNode {
    if (length === 0n) {
      if (!sameBytes(root, MIDGARD_CEK_EMPTY_SEQUENCE_ROOT)) {
        throw new Error("empty CEK sequence has a non-canonical root");
      }
      throw new Error("an empty CEK sequence has no head");
    }
    const node = this.sequences.get(rootHex(root));
    if (node === undefined || node.length !== length) {
      throw new Error(`missing authenticated CEK sequence ${rootHex(root)}`);
    }
    return node;
  }

  protected value(root: Bytes): MidgardCekValueNode {
    const value = this.values.get(rootHex(root));
    if (value === undefined) {
      throw new Error(`missing authenticated CEK value ${rootHex(root)}`);
    }
    return value;
  }

  protected addValue(node: MidgardCekValueNode): Hash32 {
    const root = hashMidgardCekValueNode(node);
    const key = rootHex(root);
    const prior = this.values.get(key);
    if (
      prior !== undefined &&
      !Buffer.from(encodeMidgardCekValueNode(prior)).equals(
        encodeMidgardCekValueNode(node),
      )
    ) {
      throw new Error("CEK runtime value hash collision");
    }
    this.values.set(key, node);
    return root;
  }

  /**
   * Records the witness of the constant at `key`. Every witness recorded
   * here commits to its key, so the witness object itself identifies the
   * value root it was read from.
   */
  protected setConstant(
    key: string,
    witness: MidgardCekConstantValueWitness,
  ): void {
    this.constants.set(key, witness);
    this.store.registerWitness(witness.witness, Buffer.from(key, "hex"));
  }

  protected addSequence(node: SequenceNode): Hash32 {
    const root = hashMidgardCekSequenceNode(node);
    const key = rootHex(root);
    const prior = this.sequences.get(key);
    if (
      prior !== undefined &&
      !Buffer.from(encodeMidgardCekSequenceNode(prior)).equals(
        encodeMidgardCekSequenceNode(node),
      )
    ) {
      throw new Error("CEK runtime sequence hash collision");
    }
    this.sequences.set(key, node);
    return root;
  }

  protected addEnvironment(node: EnvironmentNode): Hash32 {
    const root = hashMidgardCekEnvironmentNode(node);
    this.environments.set(rootHex(root), node);
    return root;
  }

  protected environmentSummary(root: Bytes): MidgardCekEnvironmentSummary {
    if (sameBytes(root, MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT)) {
      return { kind: "empty" };
    }
    const node = this.environments.get(rootHex(root));
    if (node === undefined) {
      throw new Error(`missing authenticated CEK environment ${rootHex(root)}`);
    }
    return {
      kind: "nonempty",
      value: node.value,
      tail: node.tail,
      length: node.length,
    };
  }

  protected addContinuation(frame: MidgardCekContinuationFrame): Hash32 {
    const root = hashMidgardCekContinuationFrame(frame);
    this.continuations.set(rootHex(root), frame);
    return root;
  }

  protected continuation(root: Bytes): MidgardCekContinuationFrame | null {
    if (sameBytes(root, MIDGARD_CEK_EMPTY_CONTINUATION_ROOT)) {
      return null;
    }
    const frame = this.continuations.get(rootHex(root));
    if (frame === undefined) {
      throw new Error(
        `missing authenticated CEK continuation ${rootHex(root)}`,
      );
    }
    return frame;
  }
}
