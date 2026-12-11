import {
  Columns as TxColumns,
  EntryWithTimeStamp,
} from "../../database/utils/tx.js";
import {
  type CommitBatchBudgetLimits,
  type CommitBatchPlan,
  type CommitBatchStopReason,
  type CommitTxCandidateSelection,
  type CommitTxSourceTable,
  DEFAULT_COMMIT_BATCH_BUDGET_LIMITS,
  type PlannedCommitBatchSelection,
} from "./commit-block-planner.commit-scheduler-evidence-key.js";
import { DeclaredExUnitsTally } from "./commit-block-planner.declared-ex-units.js";
import { daTransactionEntryBytes } from "./commit-da-entries.js";

export const selectCommitTxCandidates = ({
  mempoolTxs,
  processedMempoolTxs,
}: {
  readonly mempoolTxs: readonly EntryWithTimeStamp[];
  readonly processedMempoolTxs: readonly EntryWithTimeStamp[];
}): CommitTxCandidateSelection => {
  const candidateTxs =
    processedMempoolTxs.length > 0 ? processedMempoolTxs : mempoolTxs;
  const sourceTable =
    processedMempoolTxs.length > 0
      ? "processed_mempool"
      : mempoolTxs.length > 0
        ? "mempool"
        : "none";

  return {
    candidateTxs,
    candidateTxHashes: candidateTxs.map((entry) =>
      Buffer.from(entry[TxColumns.TX_ID]),
    ),
    candidateTxsSize: candidateTxs.reduce(
      (total, entry) => total + entry[TxColumns.TX].length,
      0,
    ),
    sourceTable,
  };
};

export const buildCommitTxCandidateSelection = (
  candidateTxs: readonly EntryWithTimeStamp[],
  sourceTable: CommitTxSourceTable,
): CommitTxCandidateSelection => ({
  candidateTxs,
  candidateTxHashes: candidateTxs.map((entry) =>
    Buffer.from(entry[TxColumns.TX_ID]),
  ),
  candidateTxsSize: candidateTxs.reduce(
    (total, entry) => total + entry[TxColumns.TX].length,
    0,
  ),
  sourceTable: candidateTxs.length > 0 ? sourceTable : "none",
});

/** One full transaction plus the estimated transition and event-to-step entries. */
export const estimatedTxDaPayloadBytes = (
  txBytes: number,
  limits: CommitBatchBudgetLimits,
): number =>
  daTransactionEntryBytes(txBytes) + limits.estimatedDaOverheadBytesPerTx;

const firstExceededBudget = (
  plan: CommitBatchPlan,
  limits: CommitBatchBudgetLimits,
  enforceDaBudget: boolean,
): CommitBatchStopReason | null => {
  if (plan.selectedTxCount > limits.maxL2TxCount) {
    return "tx_count_budget";
  }
  if (plan.selectedTxBytes > limits.maxCanonicalTxBytes) {
    return "tx_bytes_budget";
  }
  if (plan.selectedLedgerOpCount > limits.maxLedgerOpCount) {
    return "ledger_ops_budget";
  }
  if (plan.selectedTransitionStepCount > limits.maxTransitionStepCount) {
    return "transition_steps_budget";
  }
  if (
    enforceDaBudget &&
    plan.estimatedDaPayloadBytes > limits.maxDaPayloadBytes
  ) {
    return "da_payload_budget";
  }
  return null;
};

export const planCommitBatchBudgets = ({
  candidateSelection,
  limits = DEFAULT_COMMIT_BATCH_BUDGET_LIMITS,
}: {
  readonly candidateSelection: CommitTxCandidateSelection;
  readonly limits?: CommitBatchBudgetLimits;
}): PlannedCommitBatchSelection => {
  const selected: EntryWithTimeStamp[] = [];
  let stopReason: CommitBatchStopReason = "mempool_exhausted";
  let selectedTxBytes = 0;
  let estimatedDaPayloadBytes = 0;
  const exUnits = new DeclaredExUnitsTally(limits.blockExUnitsBudget);

  for (const candidate of candidateSelection.candidateTxs) {
    const selectedTxCount = selected.length + 1;
    const nextSelectedTxBytes =
      selectedTxBytes + candidate[TxColumns.TX].length;
    const nextEstimatedDaPayloadBytes =
      estimatedDaPayloadBytes +
      estimatedTxDaPayloadBytes(candidate[TxColumns.TX].length, limits);
    const nextPlan: CommitBatchPlan = {
      selectedTxCount,
      selectedTxBytes: nextSelectedTxBytes,
      selectedLedgerOpCount: selectedTxCount * limits.estimatedLedgerOpsPerTx,
      selectedTransitionStepCount:
        selectedTxCount * limits.estimatedTransitionStepsPerTx,
      estimatedDaPayloadBytes: nextEstimatedDaPayloadBytes,
      stopReason: "mempool_exhausted",
    };
    // The DA estimate never keeps out the first transaction: whether one
    // transaction fits is for the exact post-build measurement to decide, so
    // an allowance alone can never hold the head of the queue out of a block.
    const exceeded = firstExceededBudget(nextPlan, limits, selectedTxCount > 1);
    if (exceeded !== null) {
      stopReason = exceeded;
      break;
    }
    if (!exUnits.admit(candidate[TxColumns.TX])) {
      stopReason = "ex_units_budget";
      break;
    }
    selected.push(candidate);
    selectedTxBytes = nextSelectedTxBytes;
    estimatedDaPayloadBytes = nextEstimatedDaPayloadBytes;
  }

  // Empty is the only safe result when the first candidate does not fit:
  // including it anyway would exceed consensus bounds.
  const selectedTxCount = selected.length;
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
    candidateSelection: buildCommitTxCandidateSelection(
      selected,
      candidateSelection.sourceTable,
    ),
    plan: finalPlan,
    originalTxCount: candidateSelection.candidateTxs.length,
    prunedTxCount: Math.max(
      0,
      candidateSelection.candidateTxs.length - selectedTxCount,
    ),
  };
};
