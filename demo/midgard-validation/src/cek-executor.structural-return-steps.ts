import {
  type Hash32,
  MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
  type MidgardCekMachineState,
  type MidgardCekValueNode,
} from "@al-ft/midgard-core";

import {
  type Bytes,
  errorSuccessor,
  exactState,
  rootHex,
} from "./cek-executor.build-midgard-cek-execution-graph.js";
import {
  type CaseConstantHost,
  returnCaseConstant,
} from "./cek-executor.case-constant.js";
import { StructuralBuiltinSteps } from "./cek-executor.structural-builtin-steps.js";
import {
  midgardCekBuiltinArgumentCount,
  type MidgardCekCoreStepWitness,
  MidgardCekErrorCodes,
  returnEmptySuccessor,
} from "./cek-machine.js";

/** The steps that return a value into a continuation frame or a case branch. */
export abstract class StructuralReturnSteps extends StructuralBuiltinSteps {
  private readonly caseConstantHost: CaseConstantHost = {
    store: this.store,
    constant: (root) => this.constants.get(rootHex(root)),
    addSequence: (node) => this.addSequence(node),
    addContinuation: (frame) => this.addContinuation(frame),
    record: (witness, post) => this.record(witness, post),
  };

  private applyBuiltin(
    pre: MidgardCekMachineState,
    argument: Bytes,
    builtin: Extract<MidgardCekValueNode, { readonly kind: "builtin" }>,
    tail: Bytes,
  ): MidgardCekMachineState {
    const required = midgardCekBuiltinArgumentCount(builtin.tag);
    if (builtin.forcesRemaining !== 0n || builtin.argumentsCount >= required) {
      throw new Error(
        `invalid CEK builtin application state tag=${builtin.tag.toString()} forces=${builtin.forcesRemaining.toString()} arguments=${builtin.argumentsCount.toString()} required=${required.toString()}`,
      );
    }
    const nextCount = builtin.argumentsCount + 1n;
    const nextRoot = this.addSequence({
      head: Buffer.from(argument) as Hash32,
      tail: Buffer.from(builtin.argumentsRoot) as Hash32,
      length: nextCount,
    });
    const nextValue = this.addValue({
      ...builtin,
      argumentsCount: nextCount,
      argumentsRoot: nextRoot,
    });
    return exactState(pre, {
      mode: nextCount === required ? "builtin" : "return",
      focusRoot: nextValue,
      environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
      continuationRoot: tail,
      auxiliary: 0n,
    });
  }

  protected returnValue(): void {
    const pre = this.state;
    const value = this.value(pre.focusRoot);
    const frame = this.continuation(pre.continuationRoot);
    if (frame === null) {
      this.record(
        { kind: "returnEmptyContinuation", value },
        returnEmptySuccessor(pre, value),
      );
      return;
    }
    switch (frame.kind) {
      case "applyArgument": {
        const continuation = this.addContinuation({
          kind: "applyFunction",
          functionValue: pre.focusRoot,
          tail: frame.tail,
        });
        this.record(
          {
            kind: "returnApplyArgument",
            argument: frame.argument,
            capturedEnvironment: frame.environment,
            tail: frame.tail,
          },
          exactState(pre, {
            mode: "compute",
            focusRoot: frame.argument,
            environmentRoot: frame.environment,
            continuationRoot: continuation,
            auxiliary: 0n,
          }),
        );
        return;
      }
      case "applyFunction": {
        const functionValue = this.value(frame.functionValue);
        if (functionValue.kind === "lambda") {
          const summary = this.environmentSummary(functionValue.environment);
          const environment = this.addEnvironment({
            value: Buffer.from(pre.focusRoot) as Hash32,
            tail: Buffer.from(functionValue.environment) as Hash32,
            length: (summary.kind === "empty" ? 0n : summary.length) + 1n,
          });
          this.record(
            {
              kind: "returnApplyLambda",
              body: functionValue.body,
              closureEnvironment: functionValue.environment,
              closureSummary: summary,
              tail: frame.tail,
            },
            exactState(pre, {
              mode: "compute",
              focusRoot: functionValue.body,
              environmentRoot: environment,
              continuationRoot: frame.tail,
              auxiliary: 0n,
            }),
          );
          return;
        }
        if (
          functionValue.kind === "builtin" &&
          functionValue.forcesRemaining === 0n
        ) {
          this.record(
            {
              kind: "returnApplyBuiltin",
              tag: functionValue.tag,
              forcesRemaining: functionValue.forcesRemaining,
              argumentsCount: functionValue.argumentsCount,
              argumentsRoot: functionValue.argumentsRoot,
              tail: frame.tail,
            },
            this.applyBuiltin(pre, pre.focusRoot, functionValue, frame.tail),
          );
          return;
        }
        this.record(
          {
            kind: "returnApplyInvalid",
            function: functionValue,
            tail: frame.tail,
          },
          errorSuccessor(pre, MidgardCekErrorCodes.InvalidApplication),
        );
        return;
      }
      case "applyValue": {
        if (value.kind === "lambda") {
          const summary = this.environmentSummary(value.environment);
          const environment = this.addEnvironment({
            value: Buffer.from(frame.value) as Hash32,
            tail: Buffer.from(value.environment) as Hash32,
            length: (summary.kind === "empty" ? 0n : summary.length) + 1n,
          });
          this.record(
            {
              kind: "returnApplyValueLambda",
              argument: frame.value,
              body: value.body,
              closureEnvironment: value.environment,
              closureSummary: summary,
              tail: frame.tail,
            },
            exactState(pre, {
              mode: "compute",
              focusRoot: value.body,
              environmentRoot: environment,
              continuationRoot: frame.tail,
              auxiliary: 0n,
            }),
          );
          return;
        }
        if (value.kind === "builtin" && value.forcesRemaining === 0n) {
          this.record(
            {
              kind: "returnApplyValueBuiltin",
              argument: frame.value,
              tag: value.tag,
              forcesRemaining: value.forcesRemaining,
              argumentsCount: value.argumentsCount,
              argumentsRoot: value.argumentsRoot,
              tail: frame.tail,
            },
            this.applyBuiltin(pre, frame.value, value, frame.tail),
          );
          return;
        }
        this.record(
          {
            kind: "returnApplyValueInvalid",
            argument: frame.value,
            function: value,
            tail: frame.tail,
          },
          errorSuccessor(pre, MidgardCekErrorCodes.InvalidApplication),
        );
        return;
      }
      case "force":
        if (value.kind === "delay") {
          this.record(
            {
              kind: "returnForceDelay",
              body: value.body,
              closureEnvironment: value.environment,
              tail: frame.tail,
            },
            exactState(pre, {
              mode: "compute",
              focusRoot: value.body,
              environmentRoot: value.environment,
              continuationRoot: frame.tail,
              auxiliary: 0n,
            }),
          );
          return;
        }
        if (value.kind === "builtin" && value.forcesRemaining > 0n) {
          const nextValue = this.addValue({
            ...value,
            forcesRemaining: value.forcesRemaining - 1n,
          });
          this.record(
            {
              kind: "returnForceBuiltin",
              tag: value.tag,
              forcesRemaining: value.forcesRemaining,
              argumentsCount: value.argumentsCount,
              argumentsRoot: value.argumentsRoot,
              tail: frame.tail,
            },
            exactState(pre, {
              mode: "return",
              focusRoot: nextValue,
              environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
              continuationRoot: frame.tail,
              auxiliary: 0n,
            }),
          );
          return;
        }
        this.record(
          {
            kind: "returnForceInvalid",
            value,
            tail: frame.tail,
          },
          errorSuccessor(pre, MidgardCekErrorCodes.InvalidForce),
        );
        return;
      case "constr": {
        if (frame.remainingTermsCount > 0n) {
          const next = this.sequence(
            frame.remainingTermsRoot,
            frame.remainingTermsCount,
          );
          const nextValuesCount = frame.valuesCount + 1n;
          const nextValuesRoot = this.addSequence({
            head: Buffer.from(pre.focusRoot) as Hash32,
            tail: Buffer.from(frame.valuesRoot) as Hash32,
            length: nextValuesCount,
          });
          const continuation = this.addContinuation({
            ...frame,
            remainingTermsCount: frame.remainingTermsCount - 1n,
            remainingTermsRoot: next.tail,
            valuesCount: nextValuesCount,
            valuesRoot: nextValuesRoot,
          });
          this.record(
            {
              kind: "returnConstrNext",
              tag: frame.tag,
              remainingTermsCount: frame.remainingTermsCount,
              nextTerm: next.head,
              remainingTermsTail: next.tail,
              valuesCount: frame.valuesCount,
              valuesRoot: frame.valuesRoot,
              capturedEnvironment: frame.environment,
              tail: frame.tail,
            },
            exactState(pre, {
              mode: "compute",
              focusRoot: next.head,
              environmentRoot: frame.environment,
              continuationRoot: continuation,
              auxiliary: 0n,
            }),
          );
          return;
        }
        const nextValuesCount = frame.valuesCount + 1n;
        const nextValuesRoot = this.addSequence({
          head: Buffer.from(pre.focusRoot) as Hash32,
          tail: Buffer.from(frame.valuesRoot) as Hash32,
          length: nextValuesCount,
        });
        const constr = this.addValue({
          kind: "constr",
          tag: frame.tag,
          valuesCount: nextValuesCount,
          valuesRoot: nextValuesRoot,
        });
        this.record(
          {
            kind: "returnConstrDone",
            tag: frame.tag,
            valuesCount: frame.valuesCount,
            valuesRoot: frame.valuesRoot,
            capturedEnvironment: frame.environment,
            tail: frame.tail,
          },
          exactState(pre, {
            mode: "return",
            focusRoot: constr,
            environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
            continuationRoot: frame.tail,
            auxiliary: 0n,
          }),
        );
        return;
      }
      case "case": {
        if (value.kind === "constant") {
          returnCaseConstant(this.caseConstantHost, pre, frame);
          return;
        }
        if (value.kind !== "constr") {
          this.record(
            {
              kind: "returnCaseInvalid",
              value,
              branchesCount: frame.branchesCount,
              branchesRoot: frame.branchesRoot,
              capturedEnvironment: frame.environment,
              tail: frame.tail,
            },
            errorSuccessor(pre, MidgardCekErrorCodes.InvalidCaseScrutinee),
          );
          return;
        }
        if (value.tag >= frame.branchesCount) {
          this.record(
            {
              kind: "returnCaseConstr",
              tag: value.tag,
              valuesCount: value.valuesCount,
              valuesRoot: value.valuesRoot,
              branchesCount: frame.branchesCount,
              branchesRoot: frame.branchesRoot,
              capturedEnvironment: frame.environment,
              tail: frame.tail,
            },
            errorSuccessor(pre, MidgardCekErrorCodes.CaseBranchMissing),
          );
          return;
        }
        const work = this.addContinuation({
          kind: "caseSelect",
          environment: frame.environment,
          tail: frame.tail,
          valuesCount: value.valuesCount,
        });
        this.record(
          {
            kind: "returnCaseConstr",
            tag: value.tag,
            valuesCount: value.valuesCount,
            valuesRoot: value.valuesRoot,
            branchesCount: frame.branchesCount,
            branchesRoot: frame.branchesRoot,
            capturedEnvironment: frame.environment,
            tail: frame.tail,
          },
          exactState(pre, {
            mode: "caseSelect",
            focusRoot: frame.branchesRoot,
            environmentRoot: value.valuesRoot,
            continuationRoot: work,
            auxiliary: value.tag,
          }),
        );
        return;
      }
      case "caseSelect":
      case "caseApply":
        throw new Error("case work continuation cannot be returned directly");
    }
  }

  protected selectCase(): void {
    const pre = this.state;
    const frame = this.continuation(pre.continuationRoot);
    if (frame?.kind !== "caseSelect") {
      throw new Error("CEK case-select state has the wrong continuation");
    }
    // The branch walk starts at the head of all the branches, so the node
    // only has to be longer than the steps still to take.
    const branch = this.sequences.get(rootHex(pre.focusRoot));
    if (branch === undefined || branch.length <= pre.auxiliary) {
      throw new Error(`missing CEK case branch ${rootHex(pre.focusRoot)}`);
    }
    const witness: MidgardCekCoreStepWitness = {
      kind: "selectCaseBranch",
      branch: branch.head,
      remainingBranchesRoot: branch.tail,
      length: branch.length,
      capturedEnvironment: frame.environment,
      tail: frame.tail,
      valuesCount: frame.valuesCount,
    };
    if (pre.auxiliary > 0n) {
      this.record(
        witness,
        exactState(pre, {
          mode: "caseSelect",
          focusRoot: branch.tail,
          environmentRoot: pre.environmentRoot,
          continuationRoot: pre.continuationRoot,
          auxiliary: pre.auxiliary - 1n,
        }),
      );
      return;
    }
    if (frame.valuesCount === 0n) {
      this.record(
        witness,
        exactState(pre, {
          mode: "compute",
          focusRoot: branch.head,
          environmentRoot: frame.environment,
          continuationRoot: frame.tail,
          auxiliary: 0n,
        }),
      );
      return;
    }
    const continuation = this.addContinuation({
      kind: "caseApply",
      environment: frame.environment,
      builtContinuation: frame.tail,
    });
    this.record(
      witness,
      exactState(pre, {
        mode: "caseApply",
        focusRoot: pre.environmentRoot,
        environmentRoot: branch.head,
        continuationRoot: continuation,
        auxiliary: frame.valuesCount,
      }),
    );
  }

  protected applyCase(): void {
    const pre = this.state;
    const frame = this.continuation(pre.continuationRoot);
    if (frame?.kind !== "caseApply") {
      throw new Error("CEK case-apply state has the wrong continuation");
    }
    const value = this.sequence(pre.focusRoot, pre.auxiliary);
    const nextContinuation = this.addContinuation({
      kind: "applyValue",
      value: value.head,
      tail: frame.builtContinuation,
    });
    const witness: MidgardCekCoreStepWitness = {
      kind: "applyCaseValue",
      value: value.head,
      remainingValuesRoot: value.tail,
      length: value.length,
      capturedEnvironment: frame.environment,
      builtContinuation: frame.builtContinuation,
    };
    if (value.length === 1n) {
      this.record(
        witness,
        exactState(pre, {
          mode: "compute",
          focusRoot: pre.environmentRoot,
          environmentRoot: frame.environment,
          continuationRoot: nextContinuation,
          auxiliary: 0n,
        }),
      );
      return;
    }
    const continuation = this.addContinuation({
      kind: "caseApply",
      environment: frame.environment,
      builtContinuation: nextContinuation,
    });
    this.record(
      witness,
      exactState(pre, {
        mode: "caseApply",
        focusRoot: value.tail,
        environmentRoot: pre.environmentRoot,
        continuationRoot: continuation,
        auxiliary: value.length - 1n,
      }),
    );
  }
}
