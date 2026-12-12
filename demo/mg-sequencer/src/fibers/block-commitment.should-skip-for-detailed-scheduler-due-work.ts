import { maxDaBlockEntryBytes } from "@al-ft/midgard-core/da-payload-sizing";
import { Effect, Option, Ref } from "effect";

import { resolveMaxDaEnvelopeBytes } from "../da/da-backend.js";
import {
  DepositsDB,
  ForcedTransactionsDB,
  MempoolDB,
  WithdrawalsDB,
} from "../database/index.js";
import { DatabaseError } from "../database/utils/common.js";
import { successorHoldsAllPendingHere } from "../l2-peer/successor-holds-pending.js";
import { L1_EVENT_COMMIT_CLAMP_MS } from "../services/config.commit.js";
import { NodeConfig } from "../services/config.make-config.js";
import { idleCommitBuildAlarms } from "../services/globals.commit-build-alarms.js";
import { Globals } from "../services/globals.globals.js";
import {
  forgetLoggedState,
  logOnStateChange,
} from "../services/globals.liveness-reasons.js";
import { markMempoolLedgerStale } from "../services/globals.with-l1-control-plane-held.js";
import { Database } from "../services/index.js";
import type { IntentJournal } from "../services/intent-journal.js";
import {
  landedStateQueueSnapshot,
  readLandedStateQueuePacing,
  type StateQueueSnapshot,
} from "../services/landed-state-queue.js";
import { Lucid } from "../services/lucid.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { WorkerOutput } from "../workers/utils/commit-block-header.js";
import type { CommitSchedulerStateQueueEvidence } from "../workers/utils/commit-block-planner.js";
import {
  COMMIT_MINIMUM_FUTURE_BUFFER_MS,
  HISTORY_COMMIT_LANDING_MARGIN_MS,
} from "../workers/utils/commit-end-time.js";
import {
  fetchRealStateQueueWitnessContext,
  resolveEarliestCommitSchedulerDueWorkPlan,
} from "../workers/utils/scheduler-refresh.js";
import {
  BLOCK_COMMITMENT_DUE_WORK_KEY,
  BLOCK_COMMITMENT_DUE_WORK_KIND,
} from "./block-commitment.promote-or-recover-native-mpf.js";
import { clearCommitWorkerFailure } from "./block-commitment.worker-readiness.js";
import { emitQueueStateMetrics } from "./queue-metrics.js";
import {
  checkSlotAwareDueWork,
  clearSlotAwareDueWork,
  type SlotAwareDueWork,
} from "./slot-aware-due-work.js";

export const publishCommitMempoolLedgerMutation = (
  globals: Globals,
  workerOutput: WorkerOutput,
): Effect.Effect<void> =>
  // A failed attempt may have committed a commit-stage rejection's
  // mempool_ledger revert without its notice reaching the parent, and which
  // rows it changed is unknown.
  workerOutput.type === "FailureOutput"
    ? markMempoolLedgerStale(globals, "all")
    : Effect.void;

const stateQueueEvidenceFromSnapshot = (
  snapshot: StateQueueSnapshot,
): CommitSchedulerStateQueueEvidence => ({
  tailCommitBaseOutRef: snapshot.tailCommitBase.outRef,
  tailBlockEndTimeMs: snapshot.tailCommitBase.blockEndTimeMs,
  stateQueueHasUnmergedTail:
    snapshot.root.outRef !== snapshot.tailCommitBase.outRef,
});

export const planPreLeaseCommitSchedulerDueWork = Effect.gen(function* () {
  const lucid = yield* Lucid;
  const contracts = yield* MidgardContracts;
  const snapshot = yield* landedStateQueueSnapshot(
    contracts.stateQueue,
    "commit_preflight",
  );
  yield* lucid.switchToOperatorsMainWallet;
  return yield* resolveEarliestCommitSchedulerDueWorkPlan({
    lucid: lucid.api,
    contracts,
    submitSlotSnapshot: lucid.submitSlotSnapshot,
    stateQueueEvidence: stateQueueEvidenceFromSnapshot(snapshot),
    callerLabel: "commit-scheduler-preflight",
    discoveryStage: "pre_lease",
  });
});

export const clearRegisteredCommitDueWork = (): void => {
  clearSlotAwareDueWork(
    BLOCK_COMMITMENT_DUE_WORK_KIND,
    BLOCK_COMMITMENT_DUE_WORK_KEY,
  );
};

const pendingUserEventCountUpTo = (
  effectiveEndTime: Date,
): Effect.Effect<number, DatabaseError, Database> =>
  Effect.gen(function* () {
    const [depositCount, forcedTransactionCount, withdrawalCount] =
      yield* Effect.all(
        [
          DepositsDB.retrievePendingHeaderCountUpTo(effectiveEndTime),
          ForcedTransactionsDB.retrievePendingHeaderCountUpTo(effectiveEndTime),
          WithdrawalsDB.retrievePendingHeaderCountUpTo(effectiveEndTime),
        ],
        { concurrency: "unbounded" },
      );
    return depositCount + forcedTransactionCount + withdrawalCount;
  });

export type CommitPipelineDecision =
  | "attempt"
  | "no_pending_work"
  | "proven_fraud_present"
  | "pacing_wait";

export type CommitPipelineDecisionInput = Readonly<{
  mempoolTxCount: bigint;
  mempoolPayloadBytes?: number;
  processedUnsubmittedTxCount: number;
  pendingUserEventCount: number;
  /** True when any live queue node carries a completed fraud proof. */
  hasProvenFraud?: boolean;
  /** Elapsed ms since the tail landed; `Infinity` when queue is empty or unreadable. */
  elapsedMs?: number;
  /** Per-block L2 tx cap (`COMMIT_MAX_L2_TX_COUNT`). */
  maxL2TxCount?: number;
  /** Target inner DA payload byte cap for a full block (from active DA backend). */
  targetDaPayloadBytes?: number;
  /** Maximum time wait before flushing non-empty work (`WAIT_BETWEEN_BLOCK_COMMITMENT`). */
  waitBetweenCommitMs?: number;
  /** Maximum time wait when L1 user events are pending (default 10 min). */
  l1EventCommitClampMs?: number;
}>;

/**
 * Decides whether a block-commitment tick should run the commit pipeline.
 *
 * Non-empty work commits (when no live node carries `proven_fraud`) if ANY of:
 * 1. Full block by tx count (`COMMIT_MAX_L2_TX_COUNT`) or DA payload bytes
 *    (`targetDaPayloadBytes`) — explicitly NOT `BLOCK_EX_UNITS_BUDGET`;
 * 2. Pending L1 user event (deposit/withdrawal/forced tx) and
 *    `elapsedMs >= min(waitBetweenCommitMs, l1EventCommitClampMs)`;
 * 3. `elapsedMs >= waitBetweenCommitMs`.
 */
export const decideCommitPipelineAttempt = ({
  mempoolTxCount,
  mempoolPayloadBytes = 0,
  processedUnsubmittedTxCount,
  pendingUserEventCount,
  hasProvenFraud = false,
  elapsedMs = Number.POSITIVE_INFINITY,
  maxL2TxCount = Number.POSITIVE_INFINITY,
  targetDaPayloadBytes = Number.POSITIVE_INFINITY,
  waitBetweenCommitMs = 0,
  l1EventCommitClampMs = L1_EVENT_COMMIT_CLAMP_MS,
}: CommitPipelineDecisionInput): CommitPipelineDecision => {
  const totalPendingL2TxCount =
    mempoolTxCount + BigInt(Math.max(0, processedUnsubmittedTxCount));
  const hasPendingWork =
    totalPendingL2TxCount > 0n || pendingUserEventCount > 0;
  if (!hasPendingWork) return "no_pending_work";
  if (hasProvenFraud) return "proven_fraud_present";

  const fullByTxCount =
    Number.isFinite(maxL2TxCount) &&
    totalPendingL2TxCount >= BigInt(Math.max(1, Math.floor(maxL2TxCount)));
  const fullByDaBytes =
    Number.isFinite(targetDaPayloadBytes) &&
    mempoolPayloadBytes >= targetDaPayloadBytes;
  if (fullByTxCount || fullByDaBytes) return "attempt";

  const effectiveL1EventWaitMs = Math.min(
    waitBetweenCommitMs,
    l1EventCommitClampMs,
  );
  if (pendingUserEventCount > 0 && elapsedMs >= effectiveL1EventWaitMs) {
    return "attempt";
  }
  if (elapsedMs >= waitBetweenCommitMs) return "attempt";
  return "pacing_wait";
};

export const shouldAttemptCommitPipeline = (
  input: CommitPipelineDecisionInput,
): boolean => decideCommitPipelineAttempt(input) === "attempt";

const COMMIT_PIPELINE_SKIP_LOG_KEY = "block_commitment_idle_skip";

/**
 * True when the tick should skip before the L1 control plane: either there is
 * no pending work (marks `COMMIT_PIPELINE_IDLE = true`), a live queue node
 * holds `proven_fraud` awaiting removal, or hybrid size-or-time commit pacing
 * is waiting for either a full block or the commit interval (`900_000 ms` on
 * production profiles, `600_000 ms` clamp for pending L1 user events).
 * Skipping never exposes the operator to a strike: production strike grace
 * (20 min) and negligence timeout (30 min) both exceed the 10-min event clamp
 * plus `max_validity_range_ms` (8 min).
 */
export const shouldSkipIdleCommitPipelineBeforeSchedulerAlignment = Effect.gen(
  function* () {
    const globals = yield* Globals;
    const nodeConfig = yield* NodeConfig;
    const processedUnsubmittedTxCount = yield* Ref.get(
      globals.PROCESSED_UNSUBMITTED_TXS_COUNT,
    );
    const { count: mempoolTxCount, totalBytes: pendingMempoolBytes } =
      yield* MempoolDB.retrievePendingSummary(
        nodeConfig.COMMIT_MAX_L2_TX_COUNT,
      );
    const pendingUserEventCount = yield* pendingUserEventCountUpTo(
      new Date(Date.now() + COMMIT_MINIMUM_FUTURE_BUFFER_MS),
    );
    yield* Ref.set(globals.COMMIT_PIPELINE_BACKLOG, {
      mempoolTxCount: Number(mempoolTxCount),
      pendingUserEventCount,
    });
    const hasPendingWork =
      mempoolTxCount > 0n ||
      processedUnsubmittedTxCount > 0 ||
      pendingUserEventCount > 0;
    if (!hasPendingWork) {
      yield* Ref.set(globals.COMMIT_PIPELINE_IDLE, true);
      yield* clearCommitWorkerFailure(globals);
      yield* Ref.update(globals.COMMIT_BUILD_ALARMS, idleCommitBuildAlarms);
      yield* logOnStateChange(
        globals,
        COMMIT_PIPELINE_SKIP_LOG_KEY,
        "no_pending_work",
        "🔹 No pending tx/user-event work for block commitment; skipping pre-lease scheduler alignment.",
      );
      yield* emitQueueStateMetrics;
      return true;
    }

    const processedUnsubmittedTxBytes = yield* Ref.get(
      globals.PROCESSED_UNSUBMITTED_TXS_SIZE,
    );
    const mempoolPayloadBytes =
      pendingMempoolBytes + Math.max(0, processedUnsubmittedTxBytes);

    const pacingRead = yield* Effect.either(readLandedStateQueuePacing());
    let hasProvenFraud = false;
    let elapsedMs = Number.POSITIVE_INFINITY;
    if (
      pacingRead._tag === "Right" &&
      pacingRead.right.kind === "ok" &&
      pacingRead.right.healthy
    ) {
      hasProvenFraud = pacingRead.right.hasProvenFraud;
      const { tail } = pacingRead.right;
      if (tail !== null) {
        // block_time is the commit TTL, often minutes after inclusion.
        // Only use it to cap a later re-output (e.g. a DA status update).
        const landedAt = (yield* Lucid).api.slotToUnixTime(tail.fromSlot);
        elapsedMs = Math.max(
          0,
          Date.now() - Math.min(landedAt, tail.blockTimeMs),
        );
      }
    }

    const deploymentIdentity = Option.getOrUndefined(
      yield* Effect.serviceOption(ContractDeploymentIdentity),
    );
    const targetDaPayloadBytes = maxDaBlockEntryBytes(
      resolveMaxDaEnvelopeBytes(deploymentIdentity, nodeConfig),
    );

    const decision = decideCommitPipelineAttempt({
      mempoolTxCount,
      mempoolPayloadBytes,
      processedUnsubmittedTxCount,
      pendingUserEventCount,
      hasProvenFraud,
      elapsedMs,
      maxL2TxCount: nodeConfig.COMMIT_MAX_L2_TX_COUNT,
      targetDaPayloadBytes,
      waitBetweenCommitMs: nodeConfig.WAIT_BETWEEN_BLOCK_COMMITMENT,
    });

    if (decision === "attempt") {
      yield* Ref.set(globals.COMMIT_PIPELINE_IDLE, false);
      yield* forgetLoggedState(globals, COMMIT_PIPELINE_SKIP_LOG_KEY);
      return false;
    }

    yield* Ref.set(globals.COMMIT_PIPELINE_IDLE, false);
    if (decision === "proven_fraud_present") {
      yield* logOnStateChange(
        globals,
        COMMIT_PIPELINE_SKIP_LOG_KEY,
        "proven_fraud_present",
        "🔹 Skipping block commitment ticks: landed state queue holds a proven-fraud block awaiting removal.",
      );
      return true;
    }
    yield* logOnStateChange(
      globals,
      COMMIT_PIPELINE_SKIP_LOG_KEY,
      "pacing_wait",
      `🔹 Deferring partial block commit for hybrid pacing (elapsed_ms=${Math.round(elapsedMs).toString()}, wait_ms=${nodeConfig.WAIT_BETWEEN_BLOCK_COMMITMENT.toString()}, mempool_txs=${mempoolTxCount.toString()}, mempool_bytes=${mempoolPayloadBytes.toString()}, pending_l1_events=${pendingUserEventCount.toString()}).`,
    );
    return true;
  },
);

export const isDetailedSchedulerAlignmentDueWork = (
  entry: SlotAwareDueWork,
): boolean =>
  entry.kind === BLOCK_COMMITMENT_DUE_WORK_KIND &&
  entry.key === BLOCK_COMMITMENT_DUE_WORK_KEY &&
  entry.dependencyKey.startsWith("scheduler=");

/**
 * The commit end the scheduler must cover before the mutation worker runs.
 * Every runtime commit is source-owned and the worker caps its end to the
 * current shift, so the shift must still leave the history landing margin.
 * A later target would demand a refresh the scheduler admits only after the
 * shift ends, and an AppointFirst aimed further out would start the first
 * shift after ends the worker may build, which then fail until it begins.
 */
export const preLeaseCommitSchedulerTargetMs = (nowMs: number): number =>
  nowMs + HISTORY_COMMIT_LANDING_MARGIN_MS;

const resolveFreshDetailedSchedulerDueWork = Effect.gen(function* () {
  const lucid = yield* Lucid;
  const contracts = yield* MidgardContracts;
  const alignedEndTime = preLeaseCommitSchedulerTargetMs(Date.now());
  const alignment = yield* fetchRealStateQueueWitnessContext(
    lucid.api,
    contracts,
    alignedEndTime,
    lucid.referenceScriptsAddress,
    lucid.submitSlotSnapshot,
    false,
    yield* successorHoldsAllPendingHere,
    { alignmentOnly: true },
  );
  if ("dueWork" in alignment) {
    return alignment.dueWork;
  }
  return undefined;
});

export const shouldSkipForDetailedSchedulerDueWork: Effect.Effect<
  boolean,
  never,
  Globals | Lucid | MidgardContracts | IntentJournal | Database
> = Effect.gen(function* () {
  const freshDueWork = yield* Effect.either(
    resolveFreshDetailedSchedulerDueWork,
  );
  if (freshDueWork._tag === "Left") {
    clearRegisteredCommitDueWork();
    yield* Effect.logWarning(
      `🔹 Clearing detailed scheduler due work before re-plan because fresh scheduler alignment evidence failed: ${String(freshDueWork.left)}`,
    );
    return false;
  }
  if (freshDueWork.right === undefined) {
    clearRegisteredCommitDueWork();
    yield* Effect.logInfo(
      "🔹 Clearing detailed scheduler due work before re-plan because scheduler alignment is no longer required.",
    );
    return false;
  }
  const decision = checkSlotAwareDueWork({
    kind: BLOCK_COMMITMENT_DUE_WORK_KIND,
    key: BLOCK_COMMITMENT_DUE_WORK_KEY,
    currentSlot: freshDueWork.right.observedSlot,
    dependencyKey: freshDueWork.right.dependencyKey,
    invalidationKey: freshDueWork.right.invalidationKey,
  });
  switch (decision.status) {
    case "skip":
      yield* Effect.logInfo(
        `🔹 Skipping block commitment trigger because registered detailed scheduler due work is not due (kind=${decision.entry.kind},key=${decision.entry.key},current_slot=${decision.currentSlot.toString()},due_slot=${decision.entry.dueSlot.toString()},wait_ms=${decision.entry.waitMs.toString()},dependency_key=${freshDueWork.right.dependencyKey}).`,
      );
      return true;
    case "due":
      yield* Effect.logInfo(
        `🔹 Waking detailed scheduler due work (kind=${decision.entry.kind},key=${decision.entry.key},current_slot=${decision.currentSlot.toString()},due_slot=${decision.entry.dueSlot.toString()}).`,
      );
      return false;
    case "invalidated":
      yield* Effect.logInfo(
        `🔹 Clearing detailed scheduler due work before re-plan (${decision.reason}).`,
      );
      return false;
    case "missing":
      return false;
  }
}).pipe(
  Effect.catchAll((error) =>
    Effect.gen(function* () {
      clearRegisteredCommitDueWork();
      yield* Effect.logWarning(
        `🔹 Clearing detailed scheduler due work before re-plan after unexpected fresh-evidence failure: ${String(error)}`,
      );
      return false;
    }),
  ),
);
