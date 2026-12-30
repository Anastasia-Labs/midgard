import {
  MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
  MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
} from "@al-ft/midgard-core";

import { sameBytes } from "./bytes.js";
import {
  errorSuccessor,
  exactComputeSuccessor,
  exactState,
  type MidgardCekStructuralExecution,
  rootHex,
} from "./cek-executor.build-midgard-cek-execution-graph.js";
import { type MidgardCekStructuralVerdict } from "./cek-executor.step-recorder.js";
import { StructuralReturnSteps } from "./cek-executor.structural-return-steps.js";
import {
  midgardCekBuiltinForceCount,
  MidgardCekErrorCodes,
} from "./cek-machine.js";

/** Runs a program from its start state to a halt, one recorded step at a time. */
export class StructuralExecutor extends StructuralReturnSteps {
  public run(executionBudget?: {
    readonly cpu: bigint;
    readonly memory: bigint;
  }): MidgardCekStructuralExecution | MidgardCekStructuralVerdict {
    if (
      executionBudget !== undefined &&
      (executionBudget.cpu < 0n || executionBudget.memory < 0n)
    ) {
      throw new Error("CEK execution budget must be non-negative");
    }
    const initialState = this.state;
    while (
      this.state.mode !== "haltSuccess" &&
      this.state.mode !== "haltError"
    ) {
      this.recorder.assertWithinBound();
      this.step();
      if (
        executionBudget !== undefined &&
        (this.state.cpu > executionBudget.cpu ||
          this.state.memory > executionBudget.memory)
      ) {
        return this.recorder.finish(initialState, this.state, "budgetExceeded");
      }
    }
    return this.recorder.finish(initialState, this.state, "halted");
  }

  private step(): void {
    switch (this.state.mode) {
      case "compute":
        this.compute();
        return;
      case "lookup":
        this.lookup();
        return;
      case "return":
        this.returnValue();
        return;
      case "caseSelect":
        this.selectCase();
        return;
      case "caseApply":
        this.applyCase();
        return;
      case "builtin":
        this.executeBuiltin();
        return;
      case "semanticBuiltin":
        this.executeSemanticBuiltinControl();
        return;
      case "haltSuccess":
      case "haltError":
        throw new Error("cannot step a halted CEK machine");
    }
  }

  private compute(): void {
    const pre = this.state;
    const term = this.term(pre.focusRoot);
    switch (term.kind) {
      case "variable":
        this.record(
          { kind: "computeVariable", index: term.index },
          term.index === 0n // Cardano index 0 is never bound
            ? errorSuccessor(pre, MidgardCekErrorCodes.UnboundVariable)
            : exactComputeSuccessor(pre, {
                mode: "lookup",
                focusRoot: pre.environmentRoot,
                environmentRoot: pre.environmentRoot,
                continuationRoot: pre.continuationRoot,
                auxiliary: term.index - 1n,
              }),
        );
        return;
      case "constant":
        this.value(term.value);
        this.record(
          { kind: "computeConstant", valueRoot: term.value },
          exactComputeSuccessor(pre, {
            mode: "return",
            focusRoot: term.value,
            environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
            continuationRoot: pre.continuationRoot,
            auxiliary: 0n,
          }),
        );
        return;
      case "contextConstant":
        this.value(term.value);
        this.record(
          { kind: "computeContextConstant", valueRoot: term.value },
          exactComputeSuccessor(pre, {
            mode: "return",
            focusRoot: term.value,
            environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
            continuationRoot: pre.continuationRoot,
            auxiliary: 0n,
          }),
        );
        return;
      case "unaryTerm": {
        if (term.termKind === "lambda" || term.termKind === "delay") {
          const value = this.addValue({
            kind: term.termKind,
            body: term.child,
            environment: pre.environmentRoot,
          });
          this.record(
            term.termKind === "lambda"
              ? { kind: "computeLambda", body: term.child }
              : { kind: "computeDelay", body: term.child },
            exactComputeSuccessor(pre, {
              mode: "return",
              focusRoot: value,
              environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
              continuationRoot: pre.continuationRoot,
              auxiliary: 0n,
            }),
          );
          return;
        }
        const continuation = this.addContinuation({
          kind: "force",
          tail: pre.continuationRoot,
        });
        this.record(
          { kind: "computeForce", term: term.child },
          exactComputeSuccessor(pre, {
            mode: "compute",
            focusRoot: term.child,
            environmentRoot: pre.environmentRoot,
            continuationRoot: continuation,
            auxiliary: 0n,
          }),
        );
        return;
      }
      case "application": {
        const continuation = this.addContinuation({
          kind: "applyArgument",
          argument: term.argument,
          environment: pre.environmentRoot,
          tail: pre.continuationRoot,
        });
        this.record(
          {
            kind: "computeApplication",
            function: term.function,
            argument: term.argument,
          },
          exactComputeSuccessor(pre, {
            mode: "compute",
            focusRoot: term.function,
            environmentRoot: pre.environmentRoot,
            continuationRoot: continuation,
            auxiliary: 0n,
          }),
        );
        return;
      }
      case "error":
        this.record(
          { kind: "computeError" },
          errorSuccessor(pre, MidgardCekErrorCodes.Explicit),
        );
        return;
      case "builtin": {
        const value = this.addValue({
          kind: "builtin",
          tag: term.tag,
          forcesRemaining: midgardCekBuiltinForceCount(term.tag),
          argumentsCount: 0n,
          argumentsRoot: MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
        });
        this.record(
          { kind: "computeBuiltin", tag: term.tag },
          exactComputeSuccessor(pre, {
            mode: "return",
            focusRoot: value,
            environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
            continuationRoot: pre.continuationRoot,
            auxiliary: 0n,
          }),
        );
        return;
      }
      case "constr": {
        if (term.count === 0n) {
          if (!sameBytes(term.sequence, MIDGARD_CEK_EMPTY_SEQUENCE_ROOT)) {
            throw new Error("empty CEK constructor has a non-canonical root");
          }
          const value = this.addValue({
            kind: "constr",
            tag: term.tag,
            valuesCount: 0n,
            valuesRoot: MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
          });
          this.record(
            { kind: "computeConstrEmpty", tag: term.tag },
            exactComputeSuccessor(pre, {
              mode: "return",
              focusRoot: value,
              environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
              continuationRoot: pre.continuationRoot,
              auxiliary: 0n,
            }),
          );
          return;
        }
        const sequence = this.sequence(term.sequence, term.count);
        const continuation = this.addContinuation({
          kind: "constr",
          tag: term.tag,
          remainingTermsCount: term.count - 1n,
          remainingTermsRoot: sequence.tail,
          valuesCount: 0n,
          valuesRoot: MIDGARD_CEK_EMPTY_SEQUENCE_ROOT,
          environment: pre.environmentRoot,
          tail: pre.continuationRoot,
        });
        this.record(
          {
            kind: "computeConstrNonempty",
            tag: term.tag,
            termsCount: term.count,
            firstTerm: sequence.head,
            remainingTermsRoot: sequence.tail,
          },
          exactComputeSuccessor(pre, {
            mode: "compute",
            focusRoot: sequence.head,
            environmentRoot: pre.environmentRoot,
            continuationRoot: continuation,
            auxiliary: 0n,
          }),
        );
        return;
      }
      case "case": {
        if (term.count > 0n) this.sequence(term.sequence, term.count);
        if (
          term.count === 0n &&
          !sameBytes(term.sequence, MIDGARD_CEK_EMPTY_SEQUENCE_ROOT)
        ) {
          throw new Error("empty CEK case has a non-canonical branch root");
        }
        const continuation = this.addContinuation({
          kind: "case",
          branchesCount: term.count,
          branchesRoot: term.sequence,
          environment: pre.environmentRoot,
          tail: pre.continuationRoot,
        });
        this.record(
          {
            kind: "computeCase",
            scrutinee: term.scrutinee,
            branchesCount: term.count,
            branchesRoot: term.sequence,
          },
          exactComputeSuccessor(pre, {
            mode: "compute",
            focusRoot: term.scrutinee,
            environmentRoot: pre.environmentRoot,
            continuationRoot: continuation,
            auxiliary: 0n,
          }),
        );
        return;
      }
    }
  }

  private lookup(): void {
    const pre = this.state;
    if (sameBytes(pre.focusRoot, MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT)) {
      this.record(
        { kind: "lookupEmptyEnvironment" },
        errorSuccessor(pre, MidgardCekErrorCodes.UnboundVariable),
      );
      return;
    }
    const node = this.environments.get(rootHex(pre.focusRoot));
    if (node === undefined) {
      throw new Error(
        `missing authenticated CEK environment ${rootHex(pre.focusRoot)}`,
      );
    }
    this.record(
      {
        kind: "lookupEnvironment",
        value: node.value,
        tail: node.tail,
        length: node.length,
      },
      pre.auxiliary === 0n
        ? exactState(pre, {
            mode: "return",
            focusRoot: node.value,
            environmentRoot: MIDGARD_CEK_EMPTY_ENVIRONMENT_ROOT,
            continuationRoot: pre.continuationRoot,
            auxiliary: 0n,
          })
        : exactState(pre, {
            mode: "lookup",
            focusRoot: node.tail,
            environmentRoot: node.tail,
            continuationRoot: pre.continuationRoot,
            auxiliary: pre.auxiliary - 1n,
          }),
    );
  }
}
