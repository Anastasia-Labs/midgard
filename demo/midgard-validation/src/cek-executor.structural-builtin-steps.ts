import {
  hashMidgardCekBlobChunk,
  hashMidgardCekTermNode,
  MIDGARD_CEK_EMPTY_CONTINUATION_ROOT,
  MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
  MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
  type MidgardCekMachineState,
} from "@al-ft/midgard-core";

import { sameBytes } from "./bytes.js";
import {
  midgardCekDirectBuiltinApplication,
  midgardCekDirectBuiltinFits,
  midgardCekSemanticConstantTree,
} from "./cek-builtin.evaluate-direct-builtin.js";
import {
  evaluateMidgardCekDirectBuiltin,
  hashMidgardCekDirectValueWitness,
  hashMidgardCekRuntimeValueWitness,
  type MidgardCekBlsExpressionWitness,
  midgardCekBuiltinArgumentsFailKinds,
  midgardCekDirectBuiltinBudget,
  midgardCekDirectStepArguments,
  type MidgardCekDirectValueWitness,
  type MidgardCekRuntimeValueWitness,
  presentMidgardCekDirectArgument,
} from "./cek-builtin.js";
import {
  decodeMidgardCekConstantWitness,
  midgardCekConstantMemorySize,
  type MidgardCekConstantType,
} from "./cek-constant.js";
import { computeMidgardCekBuiltinBudget } from "./cek-cost.js";
import { commitMidgardCekDataTree } from "./cek-data-tree.js";
import {
  builtinReturnSuccessor,
  type Bytes,
  errorSuccessor,
  exactState,
  rootHex,
} from "./cek-executor.build-midgard-cek-execution-graph.js";
import {
  advanceMidgardCekMapConversionControl,
  buildMidgardCekMapConversionResult,
  midgardCekMapConversionControl,
  midgardCekMapPairMaterial,
} from "./cek-executor.map-conversion.js";
import {
  dispatchPv11OrCompactBuiltin,
  executeBlsFinalStep,
  recordBlsDirectExpression,
  tryExecuteSemanticMemoryBuiltin,
} from "./cek-executor.pv11-loops.js";
import {
  executeMidgardCekSemanticBuiltin,
  type MidgardCekSemanticStepMaterial,
  midgardCekSemanticTopMaterial,
} from "./cek-executor.semantic-builtins.js";
import {
  isMidgardCekSemanticStep,
  presentMidgardCekSemanticArguments,
  presentMidgardCekSemanticResult,
} from "./cek-executor.semantic-presentation.js";
import {
  executeMidgardCekStagedBuiltin,
  isMidgardCekStagedStep,
} from "./cek-executor.staged-builtins.js";
import { StructuralMachine } from "./cek-executor.structural-machine.js";
import {
  hashMidgardCekMapConversionControl,
  midgardCekBuiltinArgumentCount,
  MidgardCekErrorCodes,
  type MidgardCekMapConversionControl,
} from "./cek-machine.js";

/** The steps of a saturated builtin, including the map-conversion loop. */
export abstract class StructuralBuiltinSteps extends StructuralMachine {
  private readonly blsExpressions = new Map<
    string,
    MidgardCekBlsExpressionWitness
  >();
  private readonly mapControls = new Map<
    string,
    MidgardCekMapConversionControl
  >();
  private readonly typeOf = (
    value: MidgardCekRuntimeValueWitness,
  ): MidgardCekConstantType | null =>
    value.kind === "constant" || value.kind === "semanticConstant"
      ? this.store.typeOf(value.witness.typeCbor)
      : null;

  private readonly memoryOf = (
    witness: Extract<
      MidgardCekDirectValueWitness,
      { readonly kind: "constant" }
    >["witness"],
  ): bigint => {
    const root = this.store.witnessRoot(witness);
    if (root === undefined) {
      const decoded = decodeMidgardCekConstantWitness(witness);
      return midgardCekConstantMemorySize(decoded.type, decoded.payload);
    }
    const value = this.value(root);
    if (value.kind !== "constant") {
      throw new Error("CEK constant witness names a non-constant value");
    }
    return value.memory;
  };

  private budget(
    tag: bigint,
    arguments_: readonly MidgardCekDirectValueWitness[],
  ) {
    return midgardCekDirectBuiltinBudget(tag, arguments_, this.memoryOf);
  }

  private addDirectResult(result: MidgardCekDirectValueWitness): Bytes {
    if (result.kind === "constant" || result.kind === "semanticConstant") {
      // A builtin that selects one of its arguments returns that argument's
      // own authenticated witness.
      const known = this.store.witnessRoot(result.witness);
      if (known !== undefined) return known;
    }
    if (result.kind === "constant") {
      const witness = result.witness;
      const decoded = decodeMidgardCekConstantWitness(witness);
      const semantic = commitMidgardCekDataTree(decoded.payload);
      const resultRoot = this.addValue({
        kind: "constant",
        typeRoot: hashMidgardCekBlobChunk(witness.typeCbor),
        payloadRoot: semantic.root,
        payloadLength: semantic.cborLength,
        semanticRoot: semantic.root,
        memory: midgardCekConstantMemorySize(decoded.type, decoded.payload),
      });
      this.setConstant(rootHex(resultRoot), { kind: "constant", witness });
      return resultRoot;
    }
    const resultRoot = hashMidgardCekDirectValueWitness(result);
    if (result.kind === "semanticConstant") {
      const witness = result.witness;
      const tree = midgardCekSemanticConstantTree(witness);
      if (tree !== undefined) this.store.installTree(tree);
      const node = {
        kind: "constant",
        typeRoot: hashMidgardCekBlobChunk(witness.typeCbor),
        payloadRoot: witness.payload.root,
        payloadLength: witness.payload.cborLength,
        semanticRoot: witness.payload.root,
        memory: witness.memory,
      } as const;
      if (!sameBytes(this.addValue(node), resultRoot))
        throw new Error("CEK semantic builtin result constant root mismatch");
      this.setConstant(rootHex(resultRoot), result);
    } else if (result.kind === "blsMillerLoop") {
      const node = {
        kind: "blsMillerLoop",
        expressionRoot: result.expressionRoot,
      } as const;
      if (!sameBytes(this.addValue(node), resultRoot))
        throw new Error("CEK builtin BLS expression root mismatch");
    } else {
      this.value(resultRoot);
    }
    return resultRoot;
  }

  private runtimeValueWitness(root: Bytes): MidgardCekRuntimeValueWitness {
    const value = this.value(root);
    switch (value.kind) {
      case "constant": {
        const witness = this.constants.get(rootHex(root));
        if (witness === undefined) {
          throw new Error(
            `missing authenticated CEK constant preimage ${rootHex(root)}`,
          );
        }
        return witness;
      }
      case "lambda":
        return {
          kind: "lambda",
          body: value.body,
          environment: value.environment,
        };
      case "delay":
        return {
          kind: "delay",
          body: value.body,
          environment: value.environment,
        };
      case "constr":
        return {
          kind: "constr",
          tag: value.tag,
          valuesCount: value.valuesCount,
          valuesRoot: value.valuesRoot,
        };
      case "builtin":
        return {
          kind: "builtin",
          tag: value.tag,
          forcesRemaining: value.forcesRemaining,
          argumentsCount: value.argumentsCount,
          argumentsRoot: value.argumentsRoot,
        };
      case "blsMillerLoop":
        return {
          kind: "blsMillerLoop",
          expressionRoot: value.expressionRoot,
        };
    }
  }

  private builtinArguments(
    root: Bytes,
    count: bigint,
  ): {
    readonly witnesses: readonly MidgardCekRuntimeValueWitness[];
    readonly roots: readonly Bytes[];
  } {
    const witnesses: MidgardCekRuntimeValueWitness[] = [];
    const roots: Bytes[] = [];
    let cursor = Buffer.from(root);
    let remaining = count;
    while (remaining > 0n) {
      const node = this.sequence(cursor, remaining);
      const witness = this.runtimeValueWitness(node.head);
      // A constant's witness is recorded only under the root it commits to;
      // every other witness is rebuilt from its value node here.
      if (
        witness.kind !== "constant" &&
        witness.kind !== "semanticConstant" &&
        !sameBytes(hashMidgardCekRuntimeValueWitness(witness), node.head)
      ) {
        throw new Error("CEK runtime argument witness root mismatch");
      }
      witnesses.push(witness);
      roots.push(node.head);
      cursor = Buffer.from(node.tail);
      remaining -= 1n;
    }
    if (!sameBytes(cursor, MIDGARD_CEK_EMPTY_SEQUENCE_ROOT)) {
      throw new Error("CEK builtin argument sequence has a non-empty tail");
    }
    return {
      witnesses: Object.freeze(witnesses.reverse()),
      roots: Object.freeze(roots.reverse()),
    };
  }

  private startMapConversion(
    pre: MidgardCekMachineState,
    tag: 38n | 43n,
    arguments_: readonly MidgardCekDirectValueWitness[],
    roots: readonly Bytes[],
  ): void {
    const source = arguments_[0];
    if (source?.kind !== "constant" && source?.kind !== "semanticConstant") {
      throw new Error("CEK map conversion requires a constant source");
    }
    const sourceRoot = this.store.constant(roots[0]!, source).dataRoot;
    const added = buildMidgardCekMapConversionResult(
      this.store,
      tag,
      sourceRoot,
    );
    const { sourceNode, resultNode } = added;
    const control = midgardCekMapConversionControl(
      tag,
      added.root,
      sourceNode,
      resultNode,
      this.budget(tag, arguments_),
    );
    const controlRoot = hashMidgardCekMapConversionControl(control);
    this.mapControls.set(rootHex(controlRoot), control);
    const { dataLists, dataPairs } = this.store;
    this.record(
      {
        kind: "startBuiltinMapConversion",
        tag,
        arguments: arguments_,
        result: added.result,
        material: {
          sourceNode,
          sourceList:
            sourceNode.kind === "list" && sourceNode.itemsCount > 0n
              ? (dataLists.get(rootHex(sourceNode.itemsRoot)) ?? null)
              : null,
          sourcePairs:
            sourceNode.kind === "map" && sourceNode.entriesCount > 0n
              ? (dataPairs.get(rootHex(sourceNode.entriesRoot)) ?? null)
              : null,
          resultNode,
          resultList:
            resultNode.kind === "list" && resultNode.itemsCount > 0n
              ? (dataLists.get(rootHex(resultNode.itemsRoot)) ?? null)
              : null,
          resultPairs:
            resultNode.kind === "map" && resultNode.entriesCount > 0n
              ? (dataPairs.get(rootHex(resultNode.entriesRoot)) ?? null)
              : null,
        },
      },
      exactState(pre, {
        mode: "semanticBuiltin",
        focusRoot: controlRoot,
        environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
        continuationRoot: pre.continuationRoot,
        auxiliary: 0n,
      }),
    );
  }

  protected executeSemanticBuiltinControl(): void {
    const pre = this.state;
    const control = this.mapControls.get(rootHex(pre.focusRoot));
    if (control === undefined) {
      throw new Error("missing authenticated CEK semantic control");
    }
    if (control.sourceRemaining === 0n) {
      this.record(
        { kind: "finishBuiltinMapConversion", control },
        exactState(pre, {
          mode: "return",
          focusRoot: control.resultRoot,
          environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
          continuationRoot: pre.continuationRoot,
          auxiliary: 0n,
          cpuDelta: control.budgetCpu,
          memoryDelta: control.budgetMemory,
        }),
      );
      return;
    }
    if (control.tag === 38n) {
      const source = this.store.dataLists.get(rootHex(control.sourceRoot));
      const destination = this.store.dataPairs.get(
        rootHex(control.destinationRoot),
      );
      if (source === undefined || destination === undefined) {
        throw new Error("CEK list-to-map control material is missing");
      }
      const material = midgardCekMapPairMaterial(this.store, source.head);
      const next = advanceMidgardCekMapConversionControl(
        control,
        source.headCborLength,
        source.headMemory,
        source.tail,
        destination.keyCborLength + destination.valueCborLength,
        destination.keyMemory + destination.valueMemory,
        destination.tail,
      );
      const nextRoot = hashMidgardCekMapConversionControl(next);
      this.mapControls.set(rootHex(nextRoot), next);
      this.record(
        {
          kind: "stepBuiltinListToMap",
          control,
          source,
          ...material,
          destination,
        },
        exactState(pre, {
          mode: "semanticBuiltin",
          focusRoot: nextRoot,
          environmentRoot: pre.environmentRoot,
          continuationRoot: pre.continuationRoot,
          auxiliary: 0n,
        }),
      );
      return;
    }
    const source = this.store.dataPairs.get(rootHex(control.sourceRoot));
    const destination = this.store.dataLists.get(
      rootHex(control.destinationRoot),
    );
    if (source === undefined || destination === undefined) {
      throw new Error("CEK map-to-list control material is missing");
    }
    const material = midgardCekMapPairMaterial(this.store, destination.head);
    const next = advanceMidgardCekMapConversionControl(
      control,
      source.keyCborLength + source.valueCborLength,
      source.keyMemory + source.valueMemory,
      source.tail,
      destination.headCborLength,
      destination.headMemory,
      destination.tail,
    );
    const nextRoot = hashMidgardCekMapConversionControl(next);
    this.mapControls.set(rootHex(nextRoot), next);
    this.record(
      {
        kind: "stepBuiltinMapToList",
        control,
        source,
        destination,
        ...material,
      },
      exactState(pre, {
        mode: "semanticBuiltin",
        focusRoot: nextRoot,
        environmentRoot: pre.environmentRoot,
        continuationRoot: pre.continuationRoot,
        auxiliary: 0n,
      }),
    );
  }

  private recordSemanticResult(
    pre: MidgardCekMachineState,
    tag: bigint,
    arguments_: readonly MidgardCekDirectValueWitness[],
    result: MidgardCekDirectValueWitness,
    resultRoot: Bytes,
    material: MidgardCekSemanticStepMaterial,
  ): void {
    const presentedArgs = presentMidgardCekSemanticArguments(tag, arguments_);
    const presentedResult = presentMidgardCekSemanticResult(tag, result);
    const budget =
      tag === 90n && presentedResult.kind === "semanticConstant"
        ? computeMidgardCekBuiltinBudget(90, [presentedResult.witness.memory])
        : this.budget(tag, arguments_);
    this.record(
      {
        kind: "executeBuiltinSemantic",
        tag,
        arguments: presentedArgs,
        result: presentedResult,
        material,
      },
      builtinReturnSuccessor(pre, resultRoot, budget),
    );
  }

  private recordSemanticFailure(
    pre: MidgardCekMachineState,
    tag: bigint,
    arguments_: readonly MidgardCekDirectValueWitness[],
    material: MidgardCekSemanticStepMaterial,
  ): void {
    this.record(
      {
        kind: "executeBuiltinSemanticFailure",
        tag,
        arguments: presentMidgardCekSemanticArguments(tag, arguments_),
        material,
      },
      errorSuccessor(pre, MidgardCekErrorCodes.BuiltinFailure),
    );
  }

  private executeSemanticBuiltin(
    pre: MidgardCekMachineState,
    tag: bigint,
    arguments_: readonly MidgardCekDirectValueWitness[],
    roots: readonly Bytes[],
  ): void {
    const memLoop = tryExecuteSemanticMemoryBuiltin(
      this.store,
      tag,
      arguments_,
      roots,
    );
    if (memLoop !== null) {
      this.record(
        memLoop.witness,
        builtinReturnSuccessor(pre, memLoop.resultRoot, memLoop.budget),
      );
      return;
    }
    const outcome = executeMidgardCekSemanticBuiltin(
      this.store,
      tag,
      arguments_,
      roots,
    );
    if (outcome.kind === "failure") {
      this.recordSemanticFailure(
        pre,
        tag,
        outcome.arguments ?? arguments_,
        outcome.material,
      );
      return;
    }
    this.recordSemanticResult(
      pre,
      tag,
      arguments_,
      outcome.result,
      outcome.root ?? this.addDirectResult(outcome.result),
      outcome.material,
    );
  }

  protected executeBuiltin(): void {
    const pre = this.state;
    const builtin = this.value(pre.focusRoot);
    if (
      builtin.kind !== "builtin" ||
      builtin.forcesRemaining !== 0n ||
      builtin.argumentsCount !== midgardCekBuiltinArgumentCount(builtin.tag)
    ) {
      throw new Error("CEK builtin mode has an incomplete builtin value");
    }
    const { witnesses: arguments_, roots } = this.builtinArguments(
      builtin.argumentsRoot,
      builtin.argumentsCount,
    );
    // The builtin value commits to exactly these argument roots, so only the
    // argument kinds decide a type failure here, at any argument size, as on
    // L1.
    if (
      midgardCekBuiltinArgumentsFailKinds(builtin.tag, arguments_, this.typeOf)
    ) {
      this.record(
        {
          kind: "executeBuiltinTypeFailure",
          tag: builtin.tag,
          arguments: arguments_,
        },
        errorSuccessor(pre, MidgardCekErrorCodes.BuiltinFailure),
      );
      return;
    }
    const directArguments = arguments_.map((argument, index) =>
      presentMidgardCekDirectArgument(
        builtin.tag,
        index,
        argument,
        roots[index]!,
      ),
    );
    if (
      (builtin.tag === 38n || builtin.tag === 43n) &&
      (directArguments[0]?.kind === "constant" ||
        directArguments[0]?.kind === "semanticConstant")
    ) {
      // `mapData`/`unMapData` always run through the pair-by-pair
      // map-conversion micro-machine, whatever the source constant's witness
      // kind: the L1 rule is constant-cost and total for every map or
      // pair-list width including empty, and only `unMapData` on a non-map
      // fails (the "Expected the Map constructor" failure).
      if (builtin.tag === 43n) {
        const source = this.store.constant(roots[0]!, directArguments[0]);
        if (this.store.node(source.dataRoot).kind !== "map") {
          this.recordSemanticFailure(
            pre,
            builtin.tag,
            directArguments,
            midgardCekSemanticTopMaterial(this.store, source.dataRoot),
          );
          return;
        }
      }
      this.startMapConversion(pre, builtin.tag, directArguments, roots);
      return;
    }
    // The route choice and the direct evaluation share one evaluation.
    const application = midgardCekDirectBuiltinApplication(
      builtin.tag,
      directArguments,
    );
    if (isMidgardCekSemanticStep(builtin.tag, directArguments, application)) {
      this.executeSemanticBuiltin(pre, builtin.tag, directArguments, roots);
      return;
    }
    if (builtin.tag === 70n) {
      const bls = executeBlsFinalStep(
        directArguments,
        this.blsExpressions,
        (res) => this.addDirectResult(res),
      );
      this.record(
        bls.witness,
        builtinReturnSuccessor(pre, bls.resultRoot, bls.budget),
      );
      return;
    }
    const dispatched = dispatchPv11OrCompactBuiltin(
      this.store,
      builtin.tag,
      directArguments,
      roots,
      () =>
        directArguments.every((arg) => arg.kind === "constant") &&
        midgardCekDirectBuiltinFits(builtin.tag, directArguments, application),
    );
    if (dispatched?.kind === "handled") {
      this.record(
        dispatched.witness,
        dispatched.resultRoot === undefined
          ? errorSuccessor(
              pre,
              MidgardCekErrorCodes.BuiltinFailure,
              dispatched.budget,
            )
          : builtinReturnSuccessor(
              pre,
              dispatched.resultRoot,
              dispatched.budget,
            ),
      );
      return;
    }
    if (isMidgardCekStagedStep(builtin.tag, directArguments, application)) {
      const staged = executeMidgardCekStagedBuiltin(
        this.store,
        builtin.tag,
        directArguments,
        roots,
      );
      this.record(
        staged.witness,
        staged.kind === "failure"
          ? errorSuccessor(
              pre,
              MidgardCekErrorCodes.BuiltinFailure,
              staged.budget,
            )
          : builtinReturnSuccessor(
              pre,
              staged.root ?? this.addDirectResult(staged.result),
              staged.budget ?? this.budget(builtin.tag, directArguments),
            ),
      );
      return;
    }
    const effectiveArgs =
      dispatched?.kind === "reveal" ? dispatched.arguments : directArguments;
    const presented = midgardCekDirectStepArguments(builtin.tag, effectiveArgs);
    const evaluated = evaluateMidgardCekDirectBuiltin(
      builtin.tag,
      presented,
      presented === directArguments ? application : undefined,
    );
    if (evaluated.kind === "failure") {
      this.record(
        {
          kind: "executeBuiltinFailure",
          tag: builtin.tag,
          arguments: presented,
        },
        exactState(pre, {
          mode: "haltError",
          focusRoot: hashMidgardCekTermNode({ kind: "error" }),
          environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
          continuationRoot: MIDGARD_CEK_EMPTY_CONTINUATION_ROOT,
          auxiliary: MidgardCekErrorCodes.BuiltinFailure,
          cpuDelta: evaluated.budget.cpu,
          memoryDelta: evaluated.budget.memory,
        }),
      );
      return;
    }
    const resultRoot = this.addDirectResult(evaluated.result);
    recordBlsDirectExpression(
      builtin.tag,
      directArguments,
      evaluated.result,
      this.blsExpressions,
    );
    this.record(
      {
        kind: "executeBuiltinDirect",
        tag: builtin.tag,
        arguments: effectiveArgs,
        result: evaluated.result,
      },
      builtinReturnSuccessor(pre, resultRoot, evaluated.budget),
    );
  }
}
