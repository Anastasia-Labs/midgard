import { performance } from "node:perf_hooks";

import {
  Data,
  Duration,
  Effect,
  Exit,
  Metric,
  Option,
  Ref,
  Schedule,
} from "effect";

import { FollowerWriteFixture } from "../services/follower-write-gate.js";
import { Globals } from "../services/globals.globals.js";
import { Database, NodeConfig } from "../services/index.js";
import { type IntentJournal, openPlan } from "../services/intent-journal.js";
import {
  awaitPostMergeSnapshot,
  isLandedStateQueueHeaderLive,
  LANDED_QUEUE_VISIBILITY_BUDGET_MS,
} from "../services/landed-state-queue.js";
import { Lucid } from "../services/lucid.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import {
  mergeBlockCounter,
  mergeDurationTimer,
} from "../transactions/state-queue/merge-to-confirmed-state.merge-options.js";
import {
  recordMergeTickIdleness,
  skipIdleMergeTick,
} from "./merge.idle-backoff.js";
import {
  type MergeActionResult,
  type SubmittedMerge,
} from "./merge.registered-merge-due-work-skip.js";
import { runMergeAttempt } from "./merge.run-merge-attempt.js";
import { emitQueueStateMetrics } from "./queue-metrics.js";

/**
 * The merge refused because no intent journal can record it: the process
 * runs no L1 follower (`IntentJournalWithoutFollower`), or the follower has
 * no view yet. None of its work ran: no L1 read, no transaction.
 */
export class MergeIntentJournalUnavailable extends Data.TaggedError(
  "MergeIntentJournalUnavailable",
)<{
  readonly message: string;
  readonly reason: string;
  readonly detail: string;
}> {}

/**
 * Refuses a merge no intent journal can record, so a merge never goes out
 * unjournaled. Only the explicit model-fixture capability runs one without
 * a journal view.
 */
const requireMergeIntentJournal = Effect.gen(function* () {
  const plan = yield* openPlan;
  if (plan.kind !== "none") return;
  if (Option.isSome(yield* Effect.serviceOption(FollowerWriteFixture))) return;
  return yield* Effect.fail(
    new MergeIntentJournalUnavailable({
      message: "The merge needs an intent journal with a follower view",
      reason: plan.reason,
      detail: plan.detail,
    }),
  );
});

/**
 * The single entry point for a merge attempt; the scheduled merge fiber runs
 * it on the dedicated `lucid.mergeApi` handle without contending with
 * `L1_CONTROL_PLANE` or `StateQueueMutationLeasesDB`.
 *
 * In-process merge attempts serialize on `globals.MERGE_EXECUTION_LOCK` for
 * the pre-landing phase (readiness check through L1 confirmation); the wait
 * for the follower's landed queue to show the merge follows it. The merge
 * writes no local ledger: landed-block processing folds the block into
 * `confirmed_ledger` once the landed queue shows the merge.
 *
 * The process keeps a record of the latest merge it submitted that reached
 * the landing wait (`MERGE_AWAITING_LANDING`). A scheduled attempt skips
 * while the landed queue still shows that merge's header, and clears the
 * record once it no longer does, so a landing wait that timed out does not
 * start a second merge of the same header. The record is stamped, on the
 * monotonic clock, only when its landing wait fails, and an unstamped record
 * never expires, so a wait still running is never cut short. A stamped
 * record expires one landing-wait budget after its wait failed: a merge
 * whose header the queue still shows by then was dropped or rolled back,
 * and the next scheduled attempt clears the record and runs. The skip is not
 * what keeps the chain safe: a second merge of the same header spends the
 * queue inputs the first spent, so it fails at L1 either way.
 */
export const mergeAction = () =>
  Effect.gen(function* () {
    const globals = yield* Globals;
    yield* Ref.set(globals.HEARTBEAT_MERGE, Date.now());
    yield* requireMergeIntentJournal;
    const landingPending = yield* mergeLandingPendingSkip(globals);
    if (landingPending !== undefined) return landingPending;
    const held =
      yield* globals.MERGE_EXECUTION_LOCK.withPermits(1)(runMergeAttempt());
    if (held.status !== "submitted") return held;
    const { txHash } = held;
    yield* Ref.set(globals.MERGE_AWAITING_LANDING, {
      txHash,
      headerHash: held.headerHash,
      waitFailedAtMonotonicMs: null,
    });
    return yield* awaitMergeLanded(held).pipe(
      Effect.onExit((exit) =>
        Exit.isSuccess(exit)
          ? clearMergeAwaitingLanding(globals, txHash)
          : stampMergeLandingWaitFailed(globals, txHash),
      ),
    );
  });

/** Starts the awaited merge's expiry: its landing wait failed or stopped. */
const stampMergeLandingWaitFailed = (globals: Globals, txHash: string) =>
  Ref.update(globals.MERGE_AWAITING_LANDING, (current) =>
    current?.txHash === txHash && current.waitFailedAtMonotonicMs === null
      ? { ...current, waitFailedAtMonotonicMs: performance.now() }
      : current,
  );

/** Clears the awaited merge, unless a newer one replaced it. */
const clearMergeAwaitingLanding = (globals: Globals, txHash: string) =>
  Ref.update(globals.MERGE_AWAITING_LANDING, (current) =>
    current?.txHash === txHash ? null : current,
  );

/**
 * The skip of a scheduled merge while the landed queue still shows the
 * header of this process's latest merge awaiting landing; undefined, after
 * clearing that record, once the queue no longer shows it (stamped or not)
 * or one landing-wait budget has passed since its landing wait failed.
 */
const mergeLandingPendingSkip = (globals: Globals) =>
  Effect.gen(function* () {
    const awaiting = yield* Ref.get(globals.MERGE_AWAITING_LANDING);
    if (awaiting === null) return undefined;
    const headerLive = yield* isLandedStateQueueHeaderLive(
      awaiting.headerHash,
      "merge_landing_pending",
    );
    if (!headerLive) {
      yield* clearMergeAwaitingLanding(globals, awaiting.txHash);
      return undefined;
    }
    const failedAt = awaiting.waitFailedAtMonotonicMs;
    const sinceFailedMs = failedAt === null ? 0 : performance.now() - failedAt;
    if (
      failedAt !== null &&
      sinceFailedMs >= LANDED_QUEUE_VISIBILITY_BUDGET_MS
    ) {
      yield* Effect.logWarning(
        `🔸 Running scheduled merge: the previous merge did not land within its budget, so it was dropped or rolled back (tx=${awaiting.txHash},headerHash=${awaiting.headerHash},sinceWaitFailedMs=${Math.round(sinceFailedMs).toString()}).`,
      );
      yield* clearMergeAwaitingLanding(globals, awaiting.txHash);
      return undefined;
    }
    const reason = `awaiting_landing_tx=${awaiting.txHash}`;
    yield* Effect.logInfo(
      `🔸 Skipping scheduled merge while this node's previous merge awaits landing (${reason},headerHash=${awaiting.headerHash}).`,
    );
    return {
      status: "skipped_merge_landing_pending",
      reason,
      headerHash: awaiting.headerHash,
    } satisfies MergeActionResult;
  });

/**
 * Ends a submitted merge's attempt once the follower's landed queue shows
 * the merge, records the merge's metrics, and updates the cached queue
 * length without touching `L1_CONTROL_PLANE` or commitment's cached tail.
 */
const awaitMergeLanded = ({
  count,
  headerHash,
  txHash,
  startedAtMs,
  trigger,
}: SubmittedMerge) =>
  Effect.gen(function* () {
    const contracts = yield* MidgardContracts;
    const globals = yield* Globals;
    const landed = yield* awaitPostMergeSnapshot(
      contracts.stateQueue,
      headerHash,
    );
    yield* Metric.incrementBy(mergeBlockCounter, BigInt(count)).pipe(
      Effect.withSpan("increment-merge-block-counter"),
    );
    yield* mergeDurationTimer(
      Effect.succeed(Duration.millis(Date.now() - startedAtMs)),
    );
    yield* Ref.set(globals.BLOCKS_IN_QUEUE, landed.blockCount);
    yield* emitQueueStateMetrics;
    return {
      status: "merged",
      postMergeSnapshot: landed,
      headerHash,
      txHash,
      trigger,
    } satisfies MergeActionResult;
  });

/**
 * Fiber wrapper that repeats merge attempts on the provided schedule.
 */
export const mergeFiber = (
  schedule: Schedule.Schedule<number>,
): Effect.Effect<
  void,
  never,
  Lucid | MidgardContracts | Database | Globals | NodeConfig | IntentJournal
> =>
  Effect.gen(function* () {
    yield* Effect.logInfo("🟠 Merge fiber started.");
    const globals = yield* Globals;
    const nodeConfig = yield* NodeConfig;
    const action = Effect.gen(function* () {
      if (yield* skipIdleMergeTick(globals)) return;
      const result = yield* mergeAction().pipe(
        Effect.tapErrorCause(() =>
          recordMergeTickIdleness(globals, undefined, 0),
        ),
      );
      yield* recordMergeTickIdleness(
        globals,
        result,
        nodeConfig.WAIT_BETWEEN_MERGE_TXS,
      );
    }).pipe(
      Effect.withSpan("merge-confirmed-state-fiber"),
      Effect.catchAllCause(Effect.logWarning),
    );
    yield* Effect.repeat(action, schedule);
  });
