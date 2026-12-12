import {
  evaluateMidgardCekVerdictAsync,
  type MidgardCekVerdictRequest,
  resolveReplayConcurrency,
  ScriptEvaluationIndeterminateError,
} from "@al-ft/midgard-validation/phase-b";
import type { LocalScriptEvalResult } from "@al-ft/midgard-validation/types";
import { Effect, Fiber } from "effect";

import { blockFault, locally } from "./block-replay.faults.js";

type PendingScriptRun = {
  readonly txIdHex: string;
  readonly executionBudget: MidgardCekVerdictRequest["executionBudget"];
  readonly fiber: Fiber.RuntimeFiber<LocalScriptEvalResult, never>;
};

/**
 * Coordinates bounded concurrent off-thread Plutus script replay across a
 * block's steps while preserving deterministic `(stepIndex, executionIndex)`
 * fault ordering.
 *
 * Because steps execute sequentially and L2 transactions fork scripts with
 * `bucketConcurrency: 1`, every fiber present in `pending` at the moment an
 * error occurs logically preceded that error (including earlier scripts in the
 * same step). Callers must guard `verifyPending` with `Effect.ensuring(interruptAll)`
 * so early failures or external interrupts never leak background fibers.
 */
export const makeParallelScriptReplay = (enabled: boolean) =>
  Effect.gen(function* () {
    const concurrency = enabled
      ? locally("replay concurrency", () => resolveReplayConcurrency())
      : 1;
    const semaphore = yield* Effect.makeSemaphore(concurrency);
    const pending: PendingScriptRun[] = [];

    const evaluate = (run: MidgardCekVerdictRequest) =>
      semaphore.withPermits(1)(evaluateMidgardCekVerdictAsync(run));

    const forkL2Script = (
      txIdHex: string,
      run: MidgardCekVerdictRequest,
    ): Effect.Effect<LocalScriptEvalResult> =>
      Effect.gen(function* () {
        const fiber = yield* Effect.fork(evaluate(run));
        pending.push({
          txIdHex,
          executionBudget: run.executionBudget,
          fiber,
        });
        return { kind: "accepted" as const, budget: { cpu: 0n, memory: 0n } };
      });

    const interruptAll = () =>
      Effect.forEach(pending, (entry) => Fiber.interrupt(entry.fiber), {
        concurrency: "unbounded",
        discard: true,
      });

    const verifyPending = () =>
      Effect.gen(function* () {
        for (const entry of pending) {
          const result = yield* Fiber.join(entry.fiber);
          if (result.kind === "indeterminate") {
            return yield* Effect.fail(
              new ScriptEvaluationIndeterminateError(
                Buffer.from(entry.txIdHex, "hex"),
                result.detail,
                { cause: result.cause },
              ),
            );
          }
          if (
            result.kind === "script_invalid" ||
            (entry.executionBudget !== undefined &&
              (result.budget.cpu > entry.executionBudget.cpu ||
                result.budget.memory > entry.executionBudget.memory))
          ) {
            throw blockFault(
              "foreign normal transaction was rejected by replay",
            );
          }
        }
      });

    return {
      concurrency,
      evaluate,
      forkL2Script,
      interruptAll,
      verifyPending,
    };
  });

export type ParallelScriptReplay = Effect.Effect.Success<
  ReturnType<typeof makeParallelScriptReplay>
>;
