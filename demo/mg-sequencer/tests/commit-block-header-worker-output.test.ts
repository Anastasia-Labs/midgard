import * as SDK from "@al-ft/midgard-sdk/core";
import {
  Emulator,
  generateEmulatorAccount,
  Lucid,
  type LucidEvolution,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  decideCommitPipelineAttempt,
  preLeaseCommitSchedulerTargetMs,
} from "../src/fibers/block-commitment.should-skip-for-detailed-scheduler-due-work.js";
import {
  releaseCommitMutationWorkerPhase,
  releaseCommitSchedulerAlignmentPhase,
  shouldRunPreLeaseSchedulerAlignment,
  tryAcquireCommitMutationWorkerPhase,
  tryAcquireCommitSchedulerAlignmentPhase,
} from "../src/fibers/block-commitment.should-skip-for-registered-commit-due-work.js";
import { Globals } from "../src/services/globals.globals.js";
import { HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS } from "../src/services/history-commit-window.js";
import { workerPreIngestionDueWorkOutputFromPlan } from "../src/workers/commit-block-header.commit-explicit-block-header-program.js";
import {
  COMMIT_MINIMUM_FUTURE_BUFFER_MS,
  HISTORY_COMMIT_LANDING_MARGIN_MS,
  resolveHistoryCommitBlockTime,
  resolveLatestFeasibleCommitEndTime,
} from "../src/workers/utils/commit-end-time.js";
import { resolveSchedulerFirstAppointmentValidityWindow } from "../src/workers/utils/scheduler-refresh.resolve-scheduler-refresh-witness-selection.js";
import {
  captureSchedulerSlotSnapshot,
  schedulerStateCoversCommitTarget,
} from "../src/workers/utils/scheduler-refresh.scheduler-refresh-due-work-from-no-inline-submit-defer.js";

const dueWork = {
  kind: "commit_scheduler_refresh",
  key: "block_commitment",
  callerLabel: "scheduler-refresh",
  reason: "scheduler_transition_not_reached",
  observedSlot: 10,
  dueSlot: 20,
  dueAtMs: 2_000,
  waitMs: 10_000,
  slotSource: "test",
  dependencyKey: "dep",
  invalidationKey: "dep",
} as const;

describe("commit block worker output handling", () => {
  it("materializes worker pre-ingestion scheduler due-work as normal worker output", () => {
    expect(
      workerPreIngestionDueWorkOutputFromPlan({
        status: "register_due_work",
        reason: "scheduler_transition_not_reached",
        discoveryStage: "worker_pre_ingestion",
        dueWork,
      }),
    ).toStrictEqual({
      type: "RegisteredDueWorkOutput",
      dueWork,
    });

    expect(
      workerPreIngestionDueWorkOutputFromPlan({
        status: "ambiguous",
        reason: "slot_source_unavailable",
      }),
    ).toBeUndefined();
  });

  it("keeps scheduler alignment outside the active mutation-worker phase", async () => {
    const result = await Effect.runPromise(
      Effect.gen(function* () {
        const globals = yield* Globals;

        const workerAcquire =
          yield* tryAcquireCommitMutationWorkerPhase(globals);
        const workerActiveAfterAcquire = yield* globals.COMMIT_WORKER_ACTIVE;
        const alignmentBlockedByWorker =
          yield* tryAcquireCommitSchedulerAlignmentPhase(globals);
        yield* releaseCommitMutationWorkerPhase(globals);

        const alignmentAcquire =
          yield* tryAcquireCommitSchedulerAlignmentPhase(globals);
        const workerActiveDuringAlignment = yield* globals.COMMIT_WORKER_ACTIVE;
        const workerBlockedByAlignment =
          yield* tryAcquireCommitMutationWorkerPhase(globals);
        yield* releaseCommitSchedulerAlignmentPhase(globals);

        return {
          workerAcquire,
          workerActiveAfterAcquire,
          alignmentBlockedByWorker,
          alignmentAcquire,
          workerActiveDuringAlignment,
          workerBlockedByAlignment,
        };
      }).pipe(Effect.provide(Globals.Default)),
    );

    expect(result.workerAcquire).toStrictEqual({ acquired: true });
    expect(result.workerActiveAfterAcquire).toBe(true);
    expect(result.alignmentBlockedByWorker).toStrictEqual({
      acquired: false,
      activePhase: "mutation_worker",
    });
    expect(result.alignmentAcquire).toStrictEqual({ acquired: true });
    expect(result.workerActiveDuringAlignment).toBe(false);
    expect(result.workerBlockedByAlignment).toStrictEqual({
      acquired: false,
      activePhase: "scheduler_alignment",
    });
  });

  it("still runs detailed pre-lease alignment when the current operator is active", () => {
    expect(
      shouldRunPreLeaseSchedulerAlignment({
        status: "proceed",
        reason: "current_operator_already_active",
        dependencyKey: "dep",
        invalidationKey: "dep",
      }),
    ).toBe(true);

    expect(
      shouldRunPreLeaseSchedulerAlignment({
        status: "proceed",
        reason: "scheduler_submit_timing_wait",
        dependencyKey: "dep",
        invalidationKey: "dep",
      }),
    ).toBe(false);
  });

  it("applies hybrid size-or-time commit pacing and proven-fraud holds", () => {
    const prodBase = {
      mempoolTxCount: 10n,
      mempoolPayloadBytes: 5_000,
      pendingUserEventCount: 0,
      hasProvenFraud: false,
      elapsedMs: 30_000,
      maxL2TxCount: 10_000,
      targetDaPayloadBytes: 64 * 1024 * 1024,
      waitBetweenCommitMs: 900_000,
    };

    expect(
      decideCommitPipelineAttempt({ ...prodBase, mempoolTxCount: 0n }),
    ).toBe("no_pending_work");
    // Partial L2-only batch waits until 15 min (does not early-trigger below tx/DA caps).
    expect(decideCommitPipelineAttempt(prodBase)).toBe("pacing_wait");
    expect(
      decideCommitPipelineAttempt({ ...prodBase, elapsedMs: 600_000 }),
    ).toBe("pacing_wait");
    expect(
      decideCommitPipelineAttempt({ ...prodBase, elapsedMs: 899_999 }),
    ).toBe("pacing_wait");
    expect(
      decideCommitPipelineAttempt({ ...prodBase, elapsedMs: 900_000 }),
    ).toBe("attempt");

    // The same count and byte thresholds scale with the fitted prefix.
    const full = { ...prodBase, commitBlocks: 15, elapsedMs: 1_000 };
    const bytes = full.targetDaPayloadBytes * full.commitBlocks;
    expect(
      decideCommitPipelineAttempt({ ...full, mempoolTxCount: 149_999n }),
    ).toBe("pacing_wait");
    expect(
      decideCommitPipelineAttempt({
        ...full,
        mempoolTxCount: 150_000n,
      }),
    ).toBe("attempt");
    expect(
      decideCommitPipelineAttempt({ ...full, mempoolPayloadBytes: bytes - 1 }),
    ).toBe("pacing_wait");
    expect(
      decideCommitPipelineAttempt({ ...full, mempoolPayloadBytes: bytes }),
    ).toBe("attempt");

    // Pending L1 user event clamps at min(900_000, 600_000) = 10 min.
    expect(
      decideCommitPipelineAttempt({
        ...prodBase,
        mempoolTxCount: 0n,
        mempoolPayloadBytes: 0,
        pendingUserEventCount: 1,
        elapsedMs: 599_999,
      }),
    ).toBe("pacing_wait");
    expect(
      decideCommitPipelineAttempt({
        ...prodBase,
        mempoolTxCount: 0n,
        mempoolPayloadBytes: 0,
        pendingUserEventCount: 1,
        elapsedMs: 600_000,
      }),
    ).toBe("attempt");

    // Non-production 1 s profile flushes L1 events at min(1_000, 600_000) = 1_000 ms.
    expect(
      decideCommitPipelineAttempt({
        ...prodBase,
        waitBetweenCommitMs: 1_000,
        pendingUserEventCount: 1,
        elapsedMs: 999,
      }),
    ).toBe("pacing_wait");
    expect(
      decideCommitPipelineAttempt({
        ...prodBase,
        waitBetweenCommitMs: 1_000,
        pendingUserEventCount: 1,
        elapsedMs: 1_000,
      }),
    ).toBe("attempt");

    // Empty queue (elapsedMs = Infinity) commits immediately.
    expect(
      decideCommitPipelineAttempt({
        ...prodBase,
        elapsedMs: Number.POSITIVE_INFINITY,
      }),
    ).toBe("attempt");

    // Live proven_fraud halts commits even when the block is full and elapsed >= 15 min.
    expect(
      decideCommitPipelineAttempt({
        ...prodBase,
        mempoolTxCount: 10_000n,
        elapsedMs: 900_000,
        hasProvenFraud: true,
      }),
    ).toBe("proven_fraud_present");
  });
});

describe("pre-lease scheduler target", () => {
  const operator = "aa";
  const shiftCovers = (startTime: bigint, targetMs: number): boolean =>
    schedulerStateCoversCommitTarget({
      currentSchedulerState: { operator, startTime },
      operatorKeyHash: operator,
      targetStartTime: BigInt(targetMs),
    });

  it("keeps the current shift aligned while a history commit still fits inside it", () => {
    const secondSlotLucid = {
      slotToUnixTime: (slot: number) => slot * 1_000,
      unixTimeToSlot: (unixTime: number) => Math.floor(unixTime / 1_000),
    } as unknown as LucidEvolution;
    const startTime = 1_000_000_000n;
    const shiftEndMs = Number(startTime + SDK.SHIFT_DURATION_MS);
    // A target of now + the long-window buffer left the shift from here on,
    // and the scheduler admits a refresh only after the shift ends.
    const midShiftNowMs = shiftEndMs - COMMIT_MINIMUM_FUTURE_BUFFER_MS + 1_000;
    expect(
      shiftCovers(startTime, preLeaseCommitSchedulerTargetMs(midShiftNowMs)),
    ).toBe(true);
    expect(
      resolveLatestFeasibleCommitEndTime({
        lucid: secondSlotLucid,
        latestEndTime: Number(startTime),
        nowMs: midShiftNowMs,
        minimumFutureBufferMs: HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
        maximumEndTimeMs: shiftEndMs,
      }).status,
    ).toBe("fits");
    // A refresh is required only once the shift leaves less than the landing
    // margin, which is also the least TTL a commit capped to the shift keeps.
    const lastCoveredNowMs = shiftEndMs - HISTORY_COMMIT_LANDING_MARGIN_MS;
    expect(
      shiftCovers(startTime, preLeaseCommitSchedulerTargetMs(lastCoveredNowMs)),
    ).toBe(true);
    expect(
      shiftCovers(
        startTime,
        preLeaseCommitSchedulerTargetMs(lastCoveredNowMs + 1),
      ),
    ).toBe(false);
  });

  it("appoints the first shift no later than the history end the worker builds next", async () => {
    const account = generateEmulatorAccount({ lovelace: 50_000_000n });
    const emulator = new Emulator([account]);
    const lucid = await Lucid(emulator, "Custom");
    emulator.awaitSlot(60);
    const snapshot = captureSchedulerSlotSnapshot(lucid);
    const nowMs = emulator.now();
    const window = resolveSchedulerFirstAppointmentValidityWindow(
      lucid,
      BigInt(preLeaseCommitSchedulerTargetMs(nowMs)),
      snapshot,
    );
    // AppointFirstOperator starts the shift at the inclusive upper bound, so
    // the appointment keeps the landing margin to land.
    const startTime = window.validTo - 1n;
    expect(Number(window.validTo) - nowMs).toBe(
      HISTORY_COMMIT_LANDING_MARGIN_MS,
    );
    // Coverage lag can select an event-only slice without backdating the scheduler clock.
    const blockTimeMs =
      resolveHistoryCommitBlockTime({
        lucid,
        currentSlot: snapshot.currentSlot,
        latestEndTime: 0,
        nowMs,
        minimumFutureBufferMs: HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
        schedulerWindowEndTimeMs: Number(startTime + SDK.SHIFT_DURATION_MS),
      }).resolvedEndTime - 1;
    expect(shiftCovers(startTime, blockTimeMs)).toBe(true);
    expect(blockTimeMs).toBeGreaterThan(nowMs);
  });
});
