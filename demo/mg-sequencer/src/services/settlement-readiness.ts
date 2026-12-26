import type { SettlementHealth } from "./settlement.types.js";

/** Worker runs that must die back to back before readiness names settlement. */
export const SETTLEMENT_WORKER_FAILURE_STREAK = 3;

/** How long the streak must last before surfacing to `/readyz`. */
export const SETTLEMENT_WORKER_FAILURE_WINDOW_MS = 120_000;

/** Completed settlement ticks in a row within one run that clear the streak. */
export const SETTLEMENT_WORKER_RECOVERY_TICKS = 3;

const shortDetail = (detail: string) =>
  (detail.split("\n", 1)[0] ?? "").trim().slice(0, 160);

/** Settlement tick delays stay out of readiness reasons; only a worker that
 * keeps crashing across the failure window takes the node unready. */
export const settlementReadinessReason = (
  health: SettlementHealth,
  now: number,
): string | undefined => {
  const failures = health.workerFailures;
  if (
    failures === undefined ||
    failures.count < SETTLEMENT_WORKER_FAILURE_STREAK ||
    now - failures.since < SETTLEMENT_WORKER_FAILURE_WINDOW_MS
  )
    return undefined;
  return `settlement_worker_failing:${failures.count}:${shortDetail(failures.last)}`;
};
