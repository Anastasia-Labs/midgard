import { Worker } from "node:worker_threads";

import { Duration, Effect, Ref, Runtime, Schedule } from "effect";

import { Globals } from "../services/globals.globals.js";
import type { SettlementHealth } from "../services/settlement.types.js";
import { SETTLEMENT_WORKER_RECOVERY_TICKS } from "../services/settlement-readiness.js";
import { resolveWorkerEntry } from "./resolve-worker-entry.js";

/** Old-generation cap of the settlement worker. Reference scripts are fetched
 * per role token and cached in memory so heap stays well under 256 MB. */
export const SETTLEMENT_WORKER_HEAP_MB = 256;

export type SettlementSupervision = {
  readonly spacing: Duration.DurationInput;
  readonly watchdogMs: number;
};

const DEFAULT_SETTLEMENT_SUPERVISION: SettlementSupervision = {
  spacing: "10 seconds",
  watchdogMs: 180_000,
};

const spawnSettlementWorker = () =>
  new Worker(resolveWorkerEntry(import.meta.url, "settlement.js"), {
    env: { ...process.env, POSTGRES_WORKER_POOL_SIZE: "2" },
    resourceLimits: { maxOldGenerationSizeMb: SETTLEMENT_WORKER_HEAP_MB },
  });

/** One stateless worker run after another, each awaited to termination before
 * the next starts. Crash-loop streaks surface to readiness once
 * `SETTLEMENT_WORKER_FAILURE_STREAK` consecutive runs fail over the window. */
export const superviseSettlementWorker = (
  health: Ref.Ref<SettlementHealth>,
  spawn: () => Worker,
  {
    spacing,
    watchdogMs,
  }: SettlementSupervision = DEFAULT_SETTLEMENT_SUPERVISION,
) =>
  Effect.gen(function* () {
    const runSync = Runtime.runSync(yield* Effect.runtime<never>());
    let streak: SettlementHealth["workerFailures"];
    const attempt = Effect.scoped(
      Effect.gen(function* () {
        const worker = yield* Effect.acquireRelease(
          Effect.try(() => spawn()),
          (worker) => Effect.promise(() => worker.terminate()),
        );
        let detach = () => {};
        yield* Effect.async<void, Error>((resume) => {
          let lastProgress = Date.now();
          let completedTicks = 0;
          let lastError: string | undefined;
          const withLastError = (message: string) =>
            lastError === undefined
              ? message
              : `${message} (last reported error: ${lastError})`;
          const watchdog = setInterval(
            () => {
              if (Date.now() - lastProgress > watchdogMs)
                resume(
                  Effect.fail(
                    new Error(
                      withLastError(
                        "Settlement worker stopped reporting progress",
                      ),
                    ),
                  ),
                );
            },
            Math.min(30_000, watchdogMs),
          );
          const onMessage = ({
            tickCompleted,
            ...report
          }: SettlementHealth) => {
            lastProgress = Date.now();
            if (report.state === "error" && report.detail !== lastError)
              runSync(
                Effect.logWarning(
                  `Settlement worker reported an error: ${report.detail}`,
                ),
              );
            lastError = report.state === "error" ? report.detail : undefined;
            completedTicks = tickCompleted === true ? completedTicks + 1 : 0;
            if (
              streak !== undefined &&
              completedTicks >= SETTLEMENT_WORKER_RECOVERY_TICKS
            ) {
              runSync(
                Effect.logInfo(
                  `Settlement worker recovered after ${streak.count} failed runs`,
                ),
              );
              streak = undefined;
            }
            runSync(
              Ref.set(
                health,
                streak === undefined
                  ? report
                  : { ...report, workerFailures: streak },
              ),
            );
          };
          const onError = (error: Error) =>
            resume(Effect.fail(new Error(withLastError(error.message))));
          const onExit = (code: number) =>
            resume(
              Effect.fail(
                new Error(
                  `${lastError ?? "no error reported"} (worker exited ${code})`,
                ),
              ),
            );
          worker.on("message", onMessage);
          worker.once("error", onError);
          worker.once("exit", onExit);
          detach = () => {
            clearInterval(watchdog);
            worker.off("message", onMessage);
            worker.off("exit", onExit);
          };
        }).pipe(Effect.ensuring(Effect.sync(() => detach())));
      }),
    ).pipe(
      Effect.catchAll((error) =>
        Effect.gen(function* () {
          const observedAt = Date.now();
          streak = {
            count: (streak?.count ?? 0) + 1,
            since: streak?.since ?? observedAt,
            last: error.message,
          };
          yield* Effect.logWarning(
            `Settlement worker failed (${streak.count} in a row): ${error.message}`,
          );
          yield* Ref.set(health, {
            observedAt,
            state: "error" as const,
            detail: error.message,
            workerFailures: streak,
          });
        }),
      ),
    );
    yield* Effect.repeat(attempt, Schedule.spaced(spacing));
  });

/** Separate JS heap/event loop with a two-connection SQL pool; completely
 * stateless — restarts recover directly from L1 + mempool overlay. */
export const settlementFiber = Effect.gen(function* () {
  const globals = yield* Globals;
  yield* superviseSettlementWorker(
    globals.SETTLEMENT_HEALTH,
    spawnSettlementWorker,
    DEFAULT_SETTLEMENT_SUPERVISION,
  );
});
