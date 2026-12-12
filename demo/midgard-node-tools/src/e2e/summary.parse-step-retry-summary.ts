import {
  type StepStatus,
  type StepSummary,
  type TxObservation,
} from "./runner.parse-child-process-cleanup.js";

export const E2E_SUMMARY_SCHEMA_VERSION = "midgard-e2e-summary-v1";

export type RunVerdict =
  | "success"
  | "failed"
  | "blocked"
  | "interrupted"
  | "unknown";

export type NextSafeAction =
  | "none_run_complete"
  | "fix_pre_submit_and_rerun_step"
  | "reconcile_submitted_tx_before_rerun"
  | "wait_until_deposit_projection_due"
  | "inspect_state_queue_lease"
  | "investigate_unknown";

export type TransactionEvidence = {
  readonly label: string;
  readonly txHash: string;
  readonly status:
    | "submitted"
    | "confirmed"
    | "queued"
    | "accepted"
    | "committed"
    | "rejected"
    | "unknown";
  readonly source: string;
};

export type StepRetrySummary = {
  readonly stepId: string;
  readonly attempts: number;
  readonly failedAttempts: number;
  readonly latestStatus: StepStatus;
  readonly latestError: string | null;
  readonly firstSuccessAt: string | null;
  readonly lastFinishedAt: string;
};

export type FinalFunctionalGate = {
  readonly label: string;
  readonly status: "satisfied" | "pending" | "blocked" | "failed";
  readonly source: string;
  readonly details: Readonly<Record<string, string>>;
};

export type CleanRunGate = {
  readonly label: string;
  readonly status:
    | "satisfied"
    | "failed"
    | "blocked"
    | "interrupted"
    | "unknown";
  readonly source: string;
  readonly details: Readonly<Record<string, string>>;
};

export type HttpEvidence = {
  readonly label: string;
  readonly method: string;
  readonly url: string;
  readonly statusCode: number;
  readonly semanticStatus: "satisfied" | "pending" | "blocked" | "failed";
  readonly source: string;
};

export type DbEvidence = {
  readonly label: string;
  readonly status: "satisfied" | "pending" | "blocked" | "failed";
  readonly source: string;
  readonly details: Readonly<Record<string, string>>;
};

export type RawEvidenceRef = {
  readonly label: string;
  readonly path: string;
};

export type E2ERunSummary = {
  readonly schemaVersion: typeof E2E_SUMMARY_SCHEMA_VERSION;
  readonly runId: string;
  readonly mode: "attach" | "resume" | "fresh" | "unknown";
  readonly verdict: RunVerdict;
  readonly cleanRunVerdict: RunVerdict;
  readonly functionalVerdict: RunVerdict;
  readonly nextSafeAction: NextSafeAction;
  readonly startedAt: string;
  readonly updatedAt: string;
  readonly steps: readonly StepSummary[];
  readonly stepRetrySummary: readonly StepRetrySummary[];
  readonly txObservations: readonly TxObservation[];
  readonly finalFunctionalGates: readonly FinalFunctionalGate[];
  readonly cleanRunGates: readonly CleanRunGate[];
  readonly transactions: readonly TransactionEvidence[];
  readonly http: readonly HttpEvidence[];
  readonly db: readonly DbEvidence[];
  readonly rawEvidence: readonly RawEvidenceRef[];
  readonly notes: readonly string[];
};

export const stepTxObservations = (
  step: StepSummary,
): readonly TxObservation[] =>
  (step as StepSummary & { readonly txObservations?: readonly TxObservation[] })
    .txObservations ?? [];
