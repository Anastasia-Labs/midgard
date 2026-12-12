import { Effect, Ref } from "effect";
import { describe, expect, it, vi } from "vitest";

import { shouldSkipIdleCommitPipelineBeforeSchedulerAlignment } from "../src/fibers/block-commitment.should-skip-for-detailed-scheduler-due-work.js";
import { Globals } from "../src/services/globals.globals.js";
import {
  activeLivenessReasons,
  FIBER_HALT_SOURCES,
  raiseLivenessIncident,
} from "../src/services/liveness-halt.js";
import { Lucid } from "../src/services/lucid.js";
import { modelSlotLucid } from "./helpers/driver-recompute.js";
import { provideDatabaseLayers, resetApplicationTables } from "./utils.js";

const backlog = vi.hoisted(() => ({
  mempool: 0n,
  deposits: 0,
  forced: 0,
  withdrawals: 0,
}));
vi.mock("../src/database/index.js", async (importOriginal) => {
  const actual =
    await importOriginal<typeof import("../src/database/index.js")>();
  const { Effect } = await import("effect");
  return {
    ...actual,
    MempoolDB: {
      ...actual.MempoolDB,
      retrievePendingSummary: () =>
        Effect.succeed({
          count: backlog.mempool,
          totalBytes: 0,
        }),
    },
    DepositsDB: {
      ...actual.DepositsDB,
      retrievePendingHeaderCountUpTo: () => Effect.succeed(backlog.deposits),
    },
    ForcedTransactionsDB: {
      ...actual.ForcedTransactionsDB,
      retrievePendingHeaderCountUpTo: () => Effect.succeed(backlog.forced),
    },
    WithdrawalsDB: {
      ...actual.WithdrawalsDB,
      retrievePendingHeaderCountUpTo: () => Effect.succeed(backlog.withdrawals),
    },
  };
});
vi.mock("../src/fibers/queue-metrics.js", async () => {
  const { Effect } = await import("effect");
  return { emitQueueStateMetrics: Effect.void };
});

// The worker's no-op can exclude events behind its source-owned end time.
// Only the parent's independent pending-work query proves the node is idle.
describe("failed commit worker readiness at the canonical idle preflight", () => {
  it.each([
    ["empty chain", {}, 0, true, []],
    [
      "due projected deposits",
      { deposits: 5 },
      0,
      false,
      ["commit_worker_failed"],
    ],
    ["queued transfers", { mempool: 2n }, 0, false, ["commit_worker_failed"]],
    ["processed transfers", {}, 2, false, ["commit_worker_failed"]],
  ] as const)(
    "%s",
    async (_name, pending, processed, expectedSkip, expectedReasons) => {
      Object.assign(
        backlog,
        { mempool: 0n, deposits: 0, forced: 0, withdrawals: 0 },
        pending,
      );
      const result = await Effect.runPromise(
        Effect.gen(function* () {
          yield* resetApplicationTables;
          const globals = yield* Globals;
          yield* Ref.set(globals.PROCESSED_UNSUBMITTED_TXS_COUNT, processed);
          yield* raiseLivenessIncident(
            globals,
            "commit_worker",
            "commit_worker_failed",
            "worker failed",
          );
          const skipped =
            yield* shouldSkipIdleCommitPipelineBeforeSchedulerAlignment;
          return {
            skipped,
            reasons: (yield* activeLivenessReasons(globals)).map(
              ({ reason }) => reason,
            ),
          };
        }).pipe(
          Effect.provide(Globals.Default),
          Effect.provideService(Lucid, modelSlotLucid),
          provideDatabaseLayers,
        ),
      );
      expect(result.skipped).toBe(expectedSkip);
      expect(result.reasons).toEqual(expectedReasons);
    },
  );

  it("does not hold any retrying fiber", () => {
    for (const sources of Object.values(FIBER_HALT_SOURCES)) {
      expect(sources as readonly string[]).not.toContain("commit_worker");
    }
  });
});
