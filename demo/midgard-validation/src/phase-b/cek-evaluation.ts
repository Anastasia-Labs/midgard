import { availableParallelism } from "node:os";

import { Effect } from "effect";

import {
  buildMidgardCekExecutionGraph,
  executeMidgardCekStructuralProgram,
  type MidgardCekExecutionGraph,
  type MidgardCekExecutionMode,
  type MidgardCekStructuralExecution,
} from "../cek-executor.js";
import { buildMidgardCanonicalCekProgram } from "../cek-program.js";
import { MidgardUplcCapabilityError } from "../plutus-script-evaluator.capability-error.js";
import {
  evaluateStoredMidgardPlutusScript,
  evaluateStoredMidgardPlutusScriptAsync,
  evaluateStoredMidgardPlutusTxBatchAsync,
  hasNativeUplcTxBatchEvaluator,
  storedMidgardPlutusScriptPhase2Class,
} from "../plutus-script-evaluator.js";
import {
  encodeMidgardScriptContextCbor,
  encodeMidgardScriptInfoCbor,
  encodeMidgardTxInfoCbor,
  encodePlutusV3ScriptContextCbor,
  encodePlutusV3ScriptInfoCbor,
  encodePlutusV3TxInfoCbor,
  type ScriptContextView,
} from "../script-context.js";
import { type ScriptDecodePhase2Class } from "../script-decode.step-types.js";
import { scriptDecodeRecordOfScript } from "../script-decode.step-walk.js";
import { type LocalScriptEvalResult, type PhaseBConfig } from "../types.js";
import { type RequiredScriptExecution } from "./script-sources.js";

/** One Phase B script execution: its program, context and limits. */
export type MidgardCekScriptRun = {
  readonly scriptBytes: Uint8Array;
  readonly scriptLanguage: "PlutusV3" | "MidgardV1";
  readonly contextCbor: Uint8Array;
  readonly executionBudget?: {
    readonly cpu: bigint;
    readonly memory: bigint;
  };
  readonly executionIndex: bigint;
  readonly maxSteps: number;
};

/**
 * A transaction whose script run has no verdict because the evaluator
 * itself failed: a throw, one of its own bounds (the step bound, an internal
 * payload bound) or a proof-mode self-check. The script's bytes were checked
 * before the run, so the failure is never the transaction's verdict: no
 * caller rejects the transaction for it. `cause` is the evaluator's own
 * failure, kept so a caller can tell a node fault (memory, the runtime) apart.
 */
export class ScriptEvaluationIndeterminateError extends Error {
  readonly _tag = "ScriptEvaluationIndeterminate";
  constructor(
    readonly txId: Buffer,
    detail: string,
    options?: { readonly cause?: unknown },
  ) {
    super(
      `transaction ${txId.toString("hex")} has no script verdict: ${detail}`,
      options?.cause === undefined ? undefined : { cause: options.cause },
    );
    this.name = "ScriptEvaluationIndeterminateError";
  }
}

/** Exact worker request; the carried script is sufficient for evaluation. */
export type MidgardCekVerdictRequest = MidgardCekScriptRun;

const indeterminate = (cause: unknown): LocalScriptEvalResult => ({
  kind: "indeterminate",
  detail: `Plutus evaluation stopped without a verdict: ${String(cause)}`,
  cause,
});

/**
 * Runs one Phase B script. Verdict mode runs the carried Flat program on the
 * PV11 evaluator. Proof mode derives the local structural trace; a budget
 * stop records the spent budget for the caller to compare with the declared
 * ex-units.
 *
 * Phase A decodes every carried Plutus script before any run, so a script
 * that reaches here decodes. A throw is the evaluator's own failure, never
 * the script's: `indeterminate`. That includes a local capability failure
 * (`MidgardUplcCapabilityError`), every bound of the evaluator and a proof
 * self-check.
 */
export const evaluateMidgardCekScript = (
  run: MidgardCekScriptRun,
  mode: MidgardCekExecutionMode,
): {
  readonly result: LocalScriptEvalResult;
  readonly phase2Class?: ScriptDecodePhase2Class;
  readonly graph: MidgardCekExecutionGraph | null;
  readonly execution: MidgardCekStructuralExecution | null;
} => {
  if (mode === "verdict") {
    const result = evaluateMidgardCekVerdict(run);
    // A run with a verdict decoded, so its class is the cached record's.
    return {
      result,
      ...(result.kind === "indeterminate"
        ? {}
        : { phase2Class: storedMidgardPlutusScriptPhase2Class(run) }),
      graph: null,
      execution: null,
    };
  }
  let graph: MidgardCekExecutionGraph | null = null;
  try {
    const decoded = scriptDecodeRecordOfScript(
      run.scriptLanguage === "PlutusV3" ? 3 : 128,
      run.scriptBytes,
    );
    if (decoded.k === "refused")
      throw new MidgardUplcCapabilityError(
        "Proof evaluation received a Plutus script that failed phase-one decoding",
      );
    if (decoded.phase2Class !== 0)
      return {
        result: {
          kind: "script_invalid",
          detail: `UPLC PV11 phase-two class ${decoded.phase2Class}`,
        },
        phase2Class: decoded.phase2Class,
        graph: null,
        execution: null,
      };
    const program = buildMidgardCanonicalCekProgram(run.scriptBytes);
    if (!decoded.termRoot.equals(program.termRoot))
      throw new Error(
        "Derived CEK material differs from the decoded record term root",
      );
    graph = buildMidgardCekExecutionGraph(
      program.termRoot,
      program.material.values(),
      run.contextCbor,
    );
    const outcome = executeMidgardCekStructuralProgram({
      root: graph.root,
      material: graph.material.values(),
      constantWitnesses: graph.constantWitnesses,
      executionIndex: run.executionIndex,
      maxSteps: run.maxSteps,
      executionBudget: run.executionBudget,
      mode,
    });
    return {
      phase2Class: 0,
      graph,
      // Only a proof-mode run carries the per-step evidence a trace consumer
      // needs; a verdict-mode run is reported without it.
      execution: "steps" in outcome ? outcome : null,
      result:
        outcome.stopReason === "budgetExceeded" ||
        outcome.terminalState.mode === "haltSuccess"
          ? {
              kind: "accepted",
              budget: {
                cpu: outcome.terminalState.cpu,
                memory: outcome.terminalState.memory,
              },
            }
          : {
              kind: "script_invalid",
              detail: `V1 CEK halted with error ${outcome.terminalState.auxiliary.toString(10)}`,
            },
    };
  } catch (cause) {
    return { graph, execution: null, result: indeterminate(cause) };
  }
};

/**
 * The verdict of one script run, as Phase B computes it in process. A pool
 * worker runs this same function, so a verdict never depends on where it was
 * computed. An evaluator failure is `indeterminate`, not a verdict.
 */
export const evaluateMidgardCekVerdict = (
  request: MidgardCekVerdictRequest,
): LocalScriptEvalResult => {
  try {
    return evaluateStoredMidgardPlutusScript(request);
  } catch (cause) {
    return indeterminate(cause);
  }
};

/**
 * Off-thread verdict evaluation on the native Rust UPLC pool (falling back to
 * synchronous evaluation when native async is unavailable). Evaluator failures
 * are surfaced as `indeterminate`, matching `evaluateMidgardCekVerdict`.
 */
export const evaluateMidgardCekVerdictAsync = (
  request: MidgardCekVerdictRequest,
): Effect.Effect<LocalScriptEvalResult> =>
  Effect.promise(() =>
    evaluateStoredMidgardPlutusScriptAsync(request).catch(indeterminate),
  );

/**
 * Concurrency bound for parallel block/event replay (watcher replayed ledger
 * and fraud-proof classifier). Reads `MIDGARD_REPLAY_CONCURRENCY` when set
 * (positive safe integer), else `clamp(availableParallelism() - 2, 1, 32)` to
 * match the native Rust async UPLC pool cap.
 */
export const resolveReplayConcurrency = (
  configured = process.env.MIDGARD_REPLAY_CONCURRENCY,
  availableCpus = availableParallelism(),
): number => {
  const trimmed = configured?.trim();
  if (trimmed !== undefined && trimmed.length > 0) {
    const parsed = Number(trimmed);
    if (!Number.isSafeInteger(parsed) || parsed <= 0) {
      throw new Error(
        `MIDGARD_REPLAY_CONCURRENCY must be a positive safe integer (got ${trimmed})`,
      );
    }
    return parsed;
  }
  return Math.min(32, Math.max(1, availableCpus - 2));
};

/**
 * Splits a fixed concurrency budget across `batchSize` concurrent transactions:
 * a single multi-redeemer transaction gets the full budget, while a full batch
 * uses 1 worker per transaction to avoid head-of-line interleaving.
 */
export const adaptiveScriptConcurrency = (
  totalConcurrency: number,
  batchSize: number,
): number =>
  Math.max(
    1,
    Math.floor(
      totalConcurrency / Math.max(1, Math.min(batchSize, totalConcurrency)),
    ),
  );

/** The canonical script context bytes one non-native execution runs over. */
export const scriptExecutionContextCbor = (
  view: ScriptContextView,
  execution: RequiredScriptExecution,
  redeemer: Parameters<typeof encodeMidgardScriptContextCbor>[2],
): Buffer =>
  execution.resolved.version === "MidgardV1"
    ? encodeMidgardScriptContextCbor(view, execution.purpose, redeemer)
    : encodePlutusV3ScriptContextCbor(view, execution.purpose, redeemer);

/**
 * Evaluates a transaction's non-native scripts in one native Rust N-API call
 * per script language (almost always 1 call total), sharing `txInfoCbor` and
 * unique script buffers without concatenating per-redeemer context CBORs.
 * Returns `undefined` when the native tx-batch entrypoint is unavailable.
 */
export const evaluateTxScriptsNativeBatch = (
  view: ScriptContextView,
  tasks: readonly {
    readonly execution: RequiredScriptExecution;
    readonly redeemer: Parameters<typeof encodeMidgardScriptContextCbor>[2];
    readonly executionBudget?: {
      readonly cpu: bigint;
      readonly memory: bigint;
    };
  }[],
): Effect.Effect<readonly LocalScriptEvalResult[] | undefined> => {
  if (tasks.length === 0) return Effect.succeed([]);
  if (!hasNativeUplcTxBatchEvaluator()) return Effect.succeed(undefined);
  return Effect.promise(
    async (): Promise<readonly LocalScriptEvalResult[] | undefined> => {
      const plutusIndices: number[] = [];
      const midgardIndices: number[] = [];
      for (let i = 0; i < tasks.length; i += 1) {
        if (tasks[i]!.execution.resolved.version === "MidgardV1") {
          midgardIndices.push(i);
        } else {
          plutusIndices.push(i);
        }
      }
      const results = new Array<LocalScriptEvalResult>(tasks.length);
      const runGroup = async (
        language: "PlutusV3" | "MidgardV1",
        indices: readonly number[],
      ): Promise<boolean> => {
        if (indices.length === 0) return true;
        const txInfoCbor =
          language === "MidgardV1"
            ? encodeMidgardTxInfoCbor(view)
            : encodePlutusV3TxInfoCbor(view);
        const batchResults = await evaluateStoredMidgardPlutusTxBatchAsync({
          txInfoCbor,
          tasks: indices.map((index) => {
            const task = tasks[index]!;
            return {
              scriptLanguage: language,
              scriptBytes: task.execution.resolved.source.scriptBytes,
              redeemerCbor: task.redeemer.dataCbor,
              scriptInfoCbor:
                language === "MidgardV1"
                  ? encodeMidgardScriptInfoCbor(task.execution.purpose)
                  : encodePlutusV3ScriptInfoCbor(view, task.execution.purpose),
              executionBudget: task.executionBudget,
            };
          }),
        }).catch((cause) => indices.map(() => indeterminate(cause)));
        if (batchResults === undefined) return false;
        for (let i = 0; i < indices.length; i += 1) {
          results[indices[i]!] = batchResults[i]!;
        }
        return true;
      };
      if (midgardIndices.length === 0) {
        return (await runGroup("PlutusV3", plutusIndices))
          ? results
          : undefined;
      }
      if (plutusIndices.length === 0) {
        return (await runGroup("MidgardV1", midgardIndices))
          ? results
          : undefined;
      }
      const [plutusOk, midgardOk] = await Promise.all([
        runGroup("PlutusV3", plutusIndices),
        runGroup("MidgardV1", midgardIndices),
      ]);
      return plutusOk && midgardOk ? results : undefined;
    },
  );
};

/**
 * Runs one script the way Phase B does: through the proof hook when one is
 * set, through the out-of-process verdict hook in verdict mode, and
 * otherwise through the in-process evaluator for the requested mode.
 */
export const runScriptExecution = (
  run: MidgardCekScriptRun,
  config: Pick<
    PhaseBConfig,
    "evaluateProofScript" | "evaluateCekVerdict" | "cekExecutionMode"
  >,
): Effect.Effect<
  {
    readonly result: LocalScriptEvalResult;
    readonly phase2Class?: ScriptDecodePhase2Class;
    readonly graph: MidgardCekExecutionGraph | null;
    readonly execution: MidgardCekStructuralExecution | null;
  },
  Error
> =>
  Effect.gen(function* () {
    const mode = config.cekExecutionMode ?? "verdict";
    if (config.evaluateProofScript !== undefined) {
      const result = yield* config.evaluateProofScript(
        run.scriptBytes,
        run.contextCbor,
        run.executionBudget,
        run.executionIndex,
      );
      return { result, graph: null, execution: null };
    }
    if (mode === "verdict" && config.evaluateCekVerdict !== undefined) {
      const result = yield* config.evaluateCekVerdict(run);
      return { result, graph: null, execution: null };
    }
    return yield* Effect.try({
      try: () => evaluateMidgardCekScript(run, mode),
      catch: (cause) =>
        cause instanceof Error
          ? cause
          : new Error("Local script evaluation failed", { cause }),
    });
  });
