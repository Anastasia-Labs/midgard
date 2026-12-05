import {
  computeScriptIntegrityHashForLanguages,
  verifyMidgardNativeScript,
} from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { Effect } from "effect";

import { findRedeemerByPointer } from "../midgard-redeemers.js";
import { PhaseBConfig, RejectCodes } from "../types.js";
import { type CandidateNode } from "./candidate-graph.js";
import {
  evaluateMidgardCekVerdictAsync,
  evaluateTxScriptsNativeBatch,
  runScriptExecution,
  ScriptEvaluationIndeterminateError,
  scriptExecutionContextCbor,
} from "./cek-evaluation.js";
import {
  discoverLocalScriptExecutions,
  PURPOSE_KIND,
} from "./script-discovery.js";
import {
  collectScriptSources,
  type LocalScriptValidationResult,
  requiredScriptLanguages,
  type ResolvedReferenceInputs,
} from "./script-sources.js";

const EMPTY_BYTES = Buffer.alloc(0);

export const runLocalScriptEvaluation = (
  node: CandidateNode,
  resolvedInputs: ResolvedReferenceInputs,
  witnessKeyHashes: ReadonlySet<string>,
  config: PhaseBConfig,
): Effect.Effect<LocalScriptValidationResult, Error> =>
  Effect.gen(function* () {
    const candidate = node.candidate;
    const { ledgerTx } = candidate;
    const sources = collectScriptSources(node, resolvedInputs);
    const inlineSources = sources.filter(
      (source) => source.origin === "inline",
    );
    const discovered = discoverLocalScriptExecutions(
      node,
      sources,
      resolvedInputs,
      witnessKeyHashes,
      config.l1SlotConfig,
    );
    if (discovered.kind === "rejected") {
      return discovered;
    }
    const usedInlineSourceIds = new Set(
      discovered.executions
        .filter((execution) => execution.resolved.source.origin === "inline")
        .map((execution) => execution.resolved.source.sourceId),
    );
    for (const [position, source] of inlineSources.entries()) {
      if (!usedInlineSourceIds.has(source.sourceId)) {
        const kind =
          source.nativeScript === undefined ? "non-native" : "native";
        return {
          kind: "rejected",
          code: RejectCodes.InvalidFieldType,
          detail: `extraneous ${kind} script witness ${source.sourceId}`,
          consensusPhase: "scriptSources",
          subject: {
            arm: "UnusedScriptWitness",
            index: BigInt(ledgerTx.scriptWitnesses[position]!.index),
          },
        };
      }
    }
    // Stage 12 follows stage 11: an unused redeemer is refused only once every
    // inline witness is used.
    if (discovered.unusedRedeemer !== undefined) {
      return discovered.unusedRedeemer;
    }

    // Execution ordinals are positions in the discovered execution list
    // (spend, mint, observe, receive), native and non-native alike.
    const executionIndexOf = new Map(
      discovered.executions.map((execution, index) => [
        execution,
        BigInt(index),
      ]),
    );
    // A rejected execution is cited by its purpose key: the purpose kind and
    // the redeemer pointer index of that purpose.
    const purposeKeyOf = (
      execution: (typeof discovered.executions)[number],
    ): { readonly purposeKind: bigint; readonly purposeIndex: bigint } => ({
      purposeKind: PURPOSE_KIND[execution.purpose.kind],
      purposeIndex: execution.pointer.index,
    });
    for (const execution of discovered.executions) {
      if (execution.resolved.version !== "NativeCardano") {
        continue;
      }
      const nativeScript = execution.resolved.source.nativeScript!;
      if (
        !verifyMidgardNativeScript(nativeScript, {
          validityIntervalStart: ledgerTx.validityIntervalStart,
          validityIntervalEnd: ledgerTx.validityIntervalEnd,
          witnessSigners: witnessKeyHashes,
        })
      ) {
        return {
          kind: "rejected",
          code: RejectCodes.NativeScriptInvalid,
          detail: `native script verification failed for ${execution.purpose.kind} ${execution.purpose.scriptHash}`,
          consensusPhase: "nativeScripts",
          subject: {
            arm: "ExecutionNativeScriptFalse",
            ...purposeKeyOf(execution),
          },
        };
      }
    }

    const nonNativeExecutions = discovered.executions.filter(
      (execution) => execution.resolved.version !== "NativeCardano",
    );

    const languages = requiredScriptLanguages(discovered.executions);
    const expectedScriptIntegrityHash = computeScriptIntegrityHashForLanguages(
      candidate.derived.redeemerWitnessHash,
      languages,
    );
    if (!ledgerTx.scriptIntegrityHash.equals(expectedScriptIntegrityHash)) {
      const expectedHex = expectedScriptIntegrityHash.toString("hex");
      const actualHex = ledgerTx.scriptIntegrityHash.toString("hex");
      return {
        kind: "rejected",
        code: RejectCodes.InvalidFieldType,
        detail: `script_integrity_hash mismatch: expected ${expectedHex} actual ${actualHex} required_languages=${languages.join(",")}`,
        consensusPhase: "scriptIntegrity",
        subject: { arm: "ScriptIntegrityHashMismatch" },
      };
    }

    const maxSteps =
      config.maxScriptExecutionSteps ??
      MIDGARD_CONSENSUS_LIMITS.maxValidationMachineStepCount;
    const redeemers = discovered.contextView.redeemers.map(
      (entry) => entry.redeemer,
    );

    const buildTask = (execution: (typeof nonNativeExecutions)[number]) => {
      const redeemer = findRedeemerByPointer(redeemers, execution.pointer)!;
      if (
        execution.resolved.version === "PlutusV3" &&
        execution.purpose.kind === "receive"
      ) {
        return { kind: "receive_forbidden" as const, execution };
      }
      const executionBudget =
        config.enforceScriptBudget === false
          ? undefined
          : {
              cpu: redeemer.exUnits.steps,
              memory: redeemer.exUnits.memory,
            };
      const executionIndex = executionIndexOf.get(execution)!;
      return {
        kind: "run" as const,
        execution,
        redeemer,
        executionBudget,
        executionIndex,
      };
    };

    type NonNativeTask = ReturnType<typeof buildTask>;
    type RunTask = Extract<NonNativeTask, { readonly kind: "run" }>;
    type ScriptRunOutcome = Effect.Effect.Success<
      ReturnType<typeof runScriptExecution>
    >;
    type EvaluatedTask =
      | {
          readonly kind: "receive_forbidden";
          readonly execution: RunTask["execution"];
        }
      | {
          readonly kind: "ran";
          readonly task: RunTask;
          readonly contextCbor: Uint8Array;
          readonly outcome: ScriptRunOutcome;
        };

    const executeRunTask = (
      task: RunTask,
    ): Effect.Effect<
      Extract<EvaluatedTask, { readonly kind: "ran" }>,
      Error
    > => {
      const contextCbor = scriptExecutionContextCbor(
        discovered.contextView,
        task.execution,
        task.redeemer,
      );
      return runScriptExecution(
        {
          scriptBytes: task.execution.resolved.source.scriptBytes,
          scriptLanguage: task.execution.resolved.version as
            | "PlutusV3"
            | "MidgardV1",
          contextCbor,
          executionBudget: task.executionBudget,
          executionIndex: task.executionIndex,
          maxSteps,
        },
        config,
      ).pipe(
        Effect.map((outcome) => ({
          kind: "ran" as const,
          task,
          contextCbor,
          outcome,
        })),
      );
    };

    const inspectRunOutcome = (
      task: RunTask,
      contextCbor: Uint8Array,
      outcome: ScriptRunOutcome,
    ): Effect.Effect<
      | Extract<LocalScriptValidationResult, { readonly kind: "rejected" }>
      | undefined,
      Error
    > =>
      Effect.gen(function* () {
        const { result, phase2Class, graph, execution: cek } = outcome;
        config.onScriptEvaluated?.(candidate.ledgerTx.txId, {
          scriptBytes: Buffer.from(task.execution.resolved.source.scriptBytes),
          contextCbor: Buffer.from(contextCbor),
          executionIndex: task.executionIndex,
          executionBudget: task.executionBudget,
          result,
          ...(phase2Class === undefined ? {} : { phase2Class }),
          graph,
          execution: cek,
        });
        if (result.kind === "indeterminate") {
          return yield* Effect.fail(
            new ScriptEvaluationIndeterminateError(
              candidate.ledgerTx.txId,
              `${task.execution.purpose.kind} ${task.execution.purpose.scriptHash}: ${result.detail}`,
              { cause: result.cause },
            ),
          );
        }
        if (result.kind === "script_invalid") {
          return {
            kind: "rejected" as const,
            code: RejectCodes.PlutusScriptInvalid,
            detail: `${task.execution.purpose.kind} ${task.execution.purpose.scriptHash}: ${result.detail}`,
            consensusPhase: "cek" as const,
            subject: {
              arm: "PlutusExecutionFailed" as const,
              ...purposeKeyOf(task.execution),
            },
          };
        }
        if (
          config.enforceScriptBudget !== false &&
          (result.budget.cpu > task.redeemer.exUnits.steps ||
            result.budget.memory > task.redeemer.exUnits.memory)
        ) {
          return {
            kind: "rejected" as const,
            code: RejectCodes.PlutusScriptInvalid,
            detail: `${task.execution.purpose.kind} ${task.execution.purpose.scriptHash}: budget exceeded (spent mem=${result.budget.memory} cpu=${result.budget.cpu}, declared mem=${task.redeemer.exUnits.memory} cpu=${task.redeemer.exUnits.steps})`,
            consensusPhase: "cek" as const,
            subject: {
              arm: "PlutusExecutionFailed" as const,
              ...purposeKeyOf(task.execution),
            },
          };
        }
        return undefined;
      });

    const receiveForbiddenResult = (
      execution: RunTask["execution"],
    ): Extract<LocalScriptValidationResult, { readonly kind: "rejected" }> => ({
      kind: "rejected",
      code: RejectCodes.PlutusScriptInvalid,
      detail: "ReceivingScript requires MidgardV1 context",
      consensusPhase: "cek",
      subject: {
        arm: "ReceivePurposePlutusV3Forbidden",
        ...purposeKeyOf(execution),
      },
    });

    const tasks = nonNativeExecutions.map(buildTask);
    const useNativeBatch =
      config.committedScriptRun === undefined &&
      config.evaluateProofScript === undefined &&
      config.onScriptEvaluated === undefined &&
      (config.cekExecutionMode ?? "verdict") === "verdict" &&
      config.evaluateCekVerdict === evaluateMidgardCekVerdictAsync &&
      tasks.length > 0 &&
      tasks.every((task): task is RunTask => task.kind === "run");

    if (useNativeBatch) {
      const runTasks = tasks as readonly RunTask[];
      const batchResults = yield* evaluateTxScriptsNativeBatch(
        discovered.contextView,
        runTasks,
      );
      if (batchResults !== undefined) {
        for (let i = 0; i < runTasks.length; i += 1) {
          const rejected = yield* inspectRunOutcome(runTasks[i]!, EMPTY_BYTES, {
            result: batchResults[i]!,
            graph: null,
            execution: null,
          });
          if (rejected !== undefined) {
            return rejected;
          }
        }
        return { kind: "accepted" };
      }
    }

    const runConcurrently =
      config.committedScriptRun === undefined &&
      config.evaluateCekVerdict !== undefined &&
      config.bucketConcurrency !== 1 &&
      tasks.length > 1;

    if (runConcurrently) {
      const concurrency =
        config.bucketConcurrency <= 0 ? "unbounded" : config.bucketConcurrency;
      const evaluated: readonly EvaluatedTask[] = yield* Effect.forEach(
        tasks,
        (task): Effect.Effect<EvaluatedTask, Error> =>
          task.kind === "receive_forbidden"
            ? Effect.succeed({
                kind: "receive_forbidden" as const,
                execution: task.execution,
              })
            : executeRunTask(task),
        { concurrency },
      );
      for (const entry of evaluated) {
        if (entry.kind === "receive_forbidden") {
          return receiveForbiddenResult(entry.execution);
        }
        const rejected = yield* inspectRunOutcome(
          entry.task,
          entry.contextCbor,
          entry.outcome,
        );
        if (rejected !== undefined) {
          return rejected;
        }
      }
      return { kind: "accepted" };
    }

    for (const task of tasks) {
      if (task.kind === "receive_forbidden") {
        return receiveForbiddenResult(task.execution);
      }
      if (config.committedScriptRun !== undefined) {
        config.committedScriptRun({
          scriptBytes: task.execution.resolved.source.scriptBytes,
          scriptLanguage: task.execution.resolved.version as
            | "PlutusV3"
            | "MidgardV1",
          executionBudget: task.executionBudget,
          executionIndex: task.executionIndex,
          maxSteps,
        });
        continue;
      }
      const { contextCbor, outcome } = yield* executeRunTask(task);
      const rejected = yield* inspectRunOutcome(task, contextCbor, outcome);
      if (rejected !== undefined) {
        return rejected;
      }
    }

    return { kind: "accepted" };
  });
