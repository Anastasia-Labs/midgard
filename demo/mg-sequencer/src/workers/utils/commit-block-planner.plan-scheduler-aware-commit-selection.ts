import { Columns as TxColumns } from "../../database/utils/tx.js";
import { HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS } from "../../services/history-commit-window.js";
import {
  type CommitTxCandidateSelection,
  type CurrentOperatorSchedulerWindow,
} from "./commit-block-planner.commit-scheduler-evidence-key.js";
import { type SchedulerAwareCommitSelectionPlan } from "./commit-block-planner.plan-earliest-commit-scheduler-due-work.js";
import {
  COMMIT_MIN_PRE_WITNESS_BUDGET_MS,
  COMMIT_MINIMUM_FUTURE_BUFFER_MS,
  type CommitEndTimeFit,
  HISTORY_COMMIT_LANDING_MARGIN_MS,
} from "./commit-end-time.js";

/** The budgets `planSchedulerAwareCommitSelection` applies. A source-owned
 * commit caps its end, which is its inclusive TTL, to the current shift only
 * while the shift still leaves the history landing margin. */
export const schedulerAwareCommitWindowBudgets = (
  sourceOwned: boolean,
): {
  readonly minimumCurrentWindowBudgetMs: number;
  readonly productionMinimumFutureBufferMs: number;
} =>
  sourceOwned
    ? {
        minimumCurrentWindowBudgetMs: HISTORY_COMMIT_LANDING_MARGIN_MS,
        productionMinimumFutureBufferMs:
          HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
      }
    : {
        minimumCurrentWindowBudgetMs: COMMIT_MIN_PRE_WITNESS_BUDGET_MS,
        productionMinimumFutureBufferMs: COMMIT_MINIMUM_FUTURE_BUFFER_MS,
      };

export const planSchedulerAwareCommitSelection = ({
  candidateTxs,
  userEventOnlyEndTime,
  currentSchedulerWindow,
  currentBlockStartTimeMs,
  nowMs,
  minimumCurrentWindowBudgetMs,
  productionMinimumFutureBufferMs: minimumFutureBufferMs,
  currentWindowCommitEndTimeFit,
}: {
  readonly candidateTxs: CommitTxCandidateSelection;
  readonly userEventOnlyEndTime: Date;
  readonly currentSchedulerWindow?: CurrentOperatorSchedulerWindow;
  readonly currentBlockStartTimeMs: number;
  readonly nowMs: number;
  readonly minimumCurrentWindowBudgetMs: number;
  readonly productionMinimumFutureBufferMs?: number;
  readonly currentWindowCommitEndTimeFit?: CommitEndTimeFit;
}): SchedulerAwareCommitSelectionPlan => {
  if (currentSchedulerWindow === undefined) {
    return {
      candidateTxs,
      userEventOnlyEndTime,
      status: "no_current_scheduler_window",
      prunedTxCount: 0,
      reason: "current operator is not active in the scheduler window",
    };
  }

  const remainingCurrentWindowMs = currentSchedulerWindow.endTimeMs - nowMs;
  if (remainingCurrentWindowMs < minimumCurrentWindowBudgetMs) {
    return {
      candidateTxs,
      userEventOnlyEndTime,
      currentSchedulerWindow,
      status: "current_scheduler_budget_too_low",
      prunedTxCount: 0,
      reason: `remaining_current_window_ms=${remainingCurrentWindowMs.toString()},minimum_current_window_budget_ms=${minimumCurrentWindowBudgetMs.toString()}`,
    };
  }

  if (currentSchedulerWindow.endTimeMs <= currentBlockStartTimeMs) {
    return {
      candidateTxs,
      userEventOnlyEndTime,
      currentSchedulerWindow,
      status: "current_scheduler_window_not_ahead",
      prunedTxCount: 0,
      reason: `current_scheduler_end_ms=${currentSchedulerWindow.endTimeMs.toString()},current_block_start_ms=${currentBlockStartTimeMs.toString()}`,
    };
  }

  const commitEndTimeFitUsesSchedulerCap =
    currentWindowCommitEndTimeFit?.maximumEndTimeMs ===
    currentSchedulerWindow.endTimeMs;
  const commitEndTimeFitExceedsSchedulerWindow =
    currentWindowCommitEndTimeFit === undefined ||
    currentWindowCommitEndTimeFit.status === "exceeds_cap" ||
    currentWindowCommitEndTimeFit.resolvedEndTime - 1 >
      currentSchedulerWindow.endTimeMs;
  if (
    !commitEndTimeFitUsesSchedulerCap ||
    commitEndTimeFitExceedsSchedulerWindow
  ) {
    const resolvedEndTimeMs =
      currentWindowCommitEndTimeFit?.resolvedEndTime ?? "missing";
    const fitReason =
      currentWindowCommitEndTimeFit === undefined
        ? "commit_end_time_fit=missing"
        : currentWindowCommitEndTimeFit.status === "exceeds_cap"
          ? currentWindowCommitEndTimeFit.reason
          : !commitEndTimeFitUsesSchedulerCap
            ? `commit_end_time_fit_cap_mismatch=${String(currentWindowCommitEndTimeFit.maximumEndTimeMs)}`
            : "commit_inclusive_end_time_fit_exceeds_scheduler_window";
    return {
      candidateTxs,
      userEventOnlyEndTime,
      currentSchedulerWindow,
      status: "current_scheduler_end_time_floor_exceeds_window",
      prunedTxCount: 0,
      reason: `resolved_valid_to_ms=${resolvedEndTimeMs.toString()},resolved_inclusive_end_time_ms=${typeof resolvedEndTimeMs === "number" ? (resolvedEndTimeMs - 1).toString() : "missing"},current_scheduler_end_ms=${currentSchedulerWindow.endTimeMs.toString()},minimum_future_buffer_ms=${(minimumFutureBufferMs ?? 0).toString()},remaining_current_window_ms=${remainingCurrentWindowMs.toString()},${fitReason}`,
    };
  }

  // Pages arrive in timestamp order. The common case keeps the whole page.
  let end = candidateTxs.length;
  while (
    end > 0 &&
    candidateTxs[end - 1]![TxColumns.TIMESTAMPTZ].getTime() >
      currentSchedulerWindow.endTimeMs
  )
    end--;
  const cappedUserEventOnlyEndTime =
    userEventOnlyEndTime.getTime() > currentSchedulerWindow.endTimeMs
      ? new Date(currentSchedulerWindow.endTimeMs)
      : userEventOnlyEndTime;
  const prunedTxCount = candidateTxs.length - end;
  return {
    candidateTxs:
      prunedTxCount === 0 ? candidateTxs : candidateTxs.slice(0, end),
    userEventOnlyEndTime: cappedUserEventOnlyEndTime,
    currentSchedulerWindow,
    status: "using_current_scheduler_window",
    prunedTxCount,
    blockEndTimeCapMs: currentSchedulerWindow.endTimeMs,
    reason: `scheduler_out_ref=${currentSchedulerWindow.schedulerOutRef},current_scheduler_end_ms=${currentSchedulerWindow.endTimeMs.toString()},resolved_valid_to_ms=${currentWindowCommitEndTimeFit.resolvedEndTime.toString()},resolved_inclusive_end_time_ms=${(currentWindowCommitEndTimeFit.resolvedEndTime - 1).toString()},pruned_tx_count=${prunedTxCount.toString()}`,
  };
};

export type CommitRootSelectionInput = {
  readonly computedUtxoRoot: string;
  readonly computedTxRoot: string;
  readonly emptyRoot: string;
};

export const selectCommitRoots = ({
  computedUtxoRoot,
  computedTxRoot,
  emptyRoot,
}: CommitRootSelectionInput): {
  readonly utxoRoot: string;
  readonly txRoot: string;
} => {
  if (computedUtxoRoot.length > 0 && computedTxRoot.length > 0) {
    return {
      utxoRoot: computedUtxoRoot,
      txRoot: computedTxRoot,
    };
  }
  return {
    utxoRoot: emptyRoot,
    txRoot: emptyRoot,
  };
};
