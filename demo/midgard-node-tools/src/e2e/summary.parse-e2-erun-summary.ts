import { type StepSummary } from "./runner.parse-child-process-cleanup.js";
import {
  E2E_SUMMARY_SCHEMA_VERSION,
  type E2ERunSummary,
  type NextSafeAction,
  type RunVerdict,
  stepTxObservations,
  type TransactionEvidence,
} from "./summary.parse-step-retry-summary.js";

export const createE2ERunSummary = ({
  runId,
  mode = "unknown",
  now = new Date(),
}: {
  readonly runId: string;
  readonly mode?: E2ERunSummary["mode"];
  readonly now?: Date;
}): E2ERunSummary => {
  const timestamp = now.toISOString();
  return {
    schemaVersion: E2E_SUMMARY_SCHEMA_VERSION,
    runId,
    mode,
    verdict: "unknown",
    cleanRunVerdict: "unknown",
    functionalVerdict: "unknown",
    nextSafeAction: "investigate_unknown",
    startedAt: timestamp,
    updatedAt: timestamp,
    steps: [],
    stepRetrySummary: [],
    txObservations: [],
    finalFunctionalGates: [],
    cleanRunGates: [],
    transactions: [],
    http: [],
    db: [],
    rawEvidence: [],
    notes: [],
  };
};

const unresolvedTransactionStatuses = new Set(["submitted", "unknown"]);

const reconciledTransactionStatuses = new Set([
  "confirmed",
  "committed",
  "rejected",
]);

const hasReconciledTransactionHash = (
  transactions: readonly TransactionEvidence[],
  txHash: string,
): boolean =>
  transactions.some(
    (tx) =>
      tx.txHash.toLowerCase() === txHash.toLowerCase() &&
      reconciledTransactionStatuses.has(tx.status),
  );

const hasUnresolvedTransaction = (
  transactions: readonly TransactionEvidence[],
): boolean =>
  transactions.some(
    (tx) =>
      unresolvedTransactionStatuses.has(tx.status) &&
      !hasReconciledTransactionHash(transactions, tx.txHash),
  );

const stepHasUnresolvedTxObservation = (
  step: StepSummary,
  transactions: readonly TransactionEvidence[],
): boolean =>
  stepTxObservations(step).some(
    (observation) =>
      unresolvedTransactionStatuses.has(observation.role) &&
      !hasReconciledTransactionHash(transactions, observation.txHash),
  );

export const operatorVerdict = ({
  cleanRunVerdict,
  functionalVerdict,
}: {
  readonly cleanRunVerdict: RunVerdict;
  readonly functionalVerdict: RunVerdict;
}): RunVerdict =>
  functionalVerdict === "unknown" ? cleanRunVerdict : functionalVerdict;

const hasUnresolvedTransactionRisk = ({
  steps,
  transactions,
  cleanRunGates,
}: Pick<E2ERunSummary, "steps" | "transactions" | "cleanRunGates">): boolean =>
  cleanRunGates.some((gate) => gate.status === "blocked") ||
  hasUnresolvedTransaction(transactions) ||
  steps.some(
    (step) =>
      (step.status === "timeout" || step.status === "signaled") &&
      stepHasUnresolvedTxObservation(step, transactions),
  );

export const classifyNextSafeAction = (
  summary: Pick<
    E2ERunSummary,
    | "verdict"
    | "functionalVerdict"
    | "steps"
    | "transactions"
    | "http"
    | "db"
    | "cleanRunGates"
    | "notes"
  >,
): NextSafeAction => {
  if (hasUnresolvedTransactionRisk(summary)) {
    return "reconcile_submitted_tx_before_rerun";
  }
  if (
    summary.verdict === "success" ||
    summary.functionalVerdict === "success"
  ) {
    return "none_run_complete";
  }
  if (
    summary.http.some(
      (entry) =>
        entry.label === "pipeline-status" &&
        entry.semanticStatus !== "satisfied",
    ) ||
    summary.notes.some((note) => note.includes("state_queue_lease"))
  ) {
    return "inspect_state_queue_lease";
  }
  if (
    summary.db.some(
      (entry) =>
        entry.label === "deposit_projection" && entry.status === "pending",
    )
  ) {
    return "wait_until_deposit_projection_due";
  }
  if (summary.steps.some((step) => step.status === "failed")) {
    return "fix_pre_submit_and_rerun_step";
  }
  return "investigate_unknown";
};
