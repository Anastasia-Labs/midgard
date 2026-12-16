import { Columns as TxColumns } from "../../database/utils/tx.js";
import type { NodeConfigDep } from "../../services/config.make-config.js";
import {
  type CommitBatchBudgetLimits,
  type CommitBatchPlan,
  type CommitBatchStopReason,
  type CommitTxCandidateSelection,
  DEFAULT_COMMIT_BATCH_BUDGET_LIMITS,
  type PlannedCommitBatchSelection,
} from "./commit-block-planner.commit-scheduler-evidence-key.js";
import { DeclaredExUnitsTally } from "./commit-block-planner.declared-ex-units.js";
import { daTransactionEntryBytes } from "./commit-da-entries.js";

/** One header takes at most one page. Apply the planner's fixed limits
 * before fetching candidates and use the same capacity for commit pacing. */
export const commitPageLimit = (config: NodeConfigDep): number => {
  const { estimatedLedgerOpsPerTx, estimatedTransitionStepsPerTx } =
    DEFAULT_COMMIT_BATCH_BUDGET_LIMITS;
  return Math.max(
    1,
    Math.min(
      config.MEMPOOL_RETRIEVE_PAGE_SIZE,
      config.COMMIT_MAX_L2_TX_COUNT,
      Math.floor(config.COMMIT_MAX_LEDGER_OP_COUNT / estimatedLedgerOpsPerTx),
      Math.floor(
        config.COMMIT_MAX_TRANSITION_STEP_COUNT / estimatedTransitionStepsPerTx,
      ),
    ),
  );
};

/** One full transaction plus the estimated transition and event-to-step entries. */
export const estimatedTxDaPayloadBytes = (
  txBytes: number,
  limits: CommitBatchBudgetLimits,
): number =>
  daTransactionEntryBytes(txBytes) + limits.estimatedDaOverheadBytesPerTx;

const firstExceededBudget = (
  count: number,
  bytes: number,
  daBytes: number,
  limits: CommitBatchBudgetLimits,
  enforceDaBudget: boolean,
): CommitBatchStopReason | null => {
  if (count > limits.maxL2TxCount) {
    return "tx_count_budget";
  }
  if (bytes > limits.maxCanonicalTxBytes) {
    return "tx_bytes_budget";
  }
  if (count * limits.estimatedLedgerOpsPerTx > limits.maxLedgerOpCount) {
    return "ledger_ops_budget";
  }
  if (
    count * limits.estimatedTransitionStepsPerTx >
    limits.maxTransitionStepCount
  ) {
    return "transition_steps_budget";
  }
  if (enforceDaBudget && daBytes > limits.maxDaPayloadBytes) {
    return "da_payload_budget";
  }
  return null;
};

export const planCommitBatchBudgets = ({
  candidateTxs,
  limits = DEFAULT_COMMIT_BATCH_BUDGET_LIMITS,
  streamed = false,
}: {
  readonly candidateTxs: CommitTxCandidateSelection;
  readonly limits?: CommitBatchBudgetLimits;
  readonly streamed?: boolean;
}): PlannedCommitBatchSelection => {
  let selectedTxCount = 0;
  let stopReason: CommitBatchStopReason = "mempool_exhausted";
  let selectedTxBytes = 0;
  let estimatedDaPayloadBytes = 0;
  const exUnits = new DeclaredExUnitsTally(limits.blockExUnitsBudget);

  for (const candidate of candidateTxs) {
    const nextSelectedTxBytes =
      selectedTxBytes + candidate[TxColumns.TX].length;
    const nextEstimatedDaPayloadBytes =
      estimatedDaPayloadBytes +
      estimatedTxDaPayloadBytes(candidate[TxColumns.TX].length, limits);
    // The DA estimate never keeps out the first transaction: whether one
    // transaction fits is for the exact post-build measurement to decide, so
    // an allowance alone can never hold the head of the queue out of a block.
    const exceeded = firstExceededBudget(
      selectedTxCount + 1,
      nextSelectedTxBytes,
      nextEstimatedDaPayloadBytes,
      limits,
      !streamed && selectedTxCount > 0,
    );
    if (exceeded !== null) {
      stopReason = exceeded;
      break;
    }
    if (!exUnits.admit(candidate[TxColumns.TX])) {
      stopReason = "ex_units_budget";
      break;
    }
    selectedTxCount++;
    selectedTxBytes = nextSelectedTxBytes;
    estimatedDaPayloadBytes = nextEstimatedDaPayloadBytes;
  }

  // Empty is the only safe result when the first candidate does not fit:
  // including it anyway would exceed consensus bounds.
  const finalPlan: CommitBatchPlan = {
    selectedTxCount,
    selectedTxBytes,
    selectedLedgerOpCount: selectedTxCount * limits.estimatedLedgerOpsPerTx,
    selectedTransitionStepCount:
      selectedTxCount * limits.estimatedTransitionStepsPerTx,
    estimatedDaPayloadBytes,
    stopReason,
  };
  return {
    candidateTxs:
      selectedTxCount === candidateTxs.length
        ? candidateTxs
        : candidateTxs.slice(0, selectedTxCount),
    plan: finalPlan,
    prunedTxCount: candidateTxs.length - selectedTxCount,
  };
};
