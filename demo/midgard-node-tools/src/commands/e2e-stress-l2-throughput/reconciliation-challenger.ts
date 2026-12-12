const DEFAULT_CHALLENGER_PROBE_TIMEOUT_MS = 5_000;

/**
 * Challenger alert codes that indicate a real fault, root disagreement, or
 * verification failure during a throughput run (as opposed to informational
 * operational notices like `da_bond_pool_under_backed` or `chain_rollback`).
 */
const FATAL_CHALLENGER_ALERT_CODES = new Set<string>([
  "root_mismatch",
  "fault_detector_failed",
  "unproven_fault_merged",
  "validation_trace_replay_stuck",
  "prover_funding_unavailable",
  "provider_disagreement",
  "da_fetch_failure",
  "proof_submission_failure",
  "deployment_fingerprint_mismatch",
  "maturity_deadline_risk",
  "l1_source_stale",
]);

/** Durable alerts that stay listed across clean runs once historically observed. */
const DURABLE_HISTORICAL_ALERT_CODES = new Set<string>([
  "unproven_fault_merged",
]);

export type E2EL2StressChallengerReconciliation = {
  readonly endpoint: string;
  readonly probeLatencyMs: number;
  readonly readyzStatus: number;
  readonly ready: boolean;
  readonly liveness: string;
  readonly readiness: string;
  readonly readinessReasons: readonly string[];
  readonly activeAlertCodes: readonly string[];
  readonly replayRefusalCount: number;
  readonly baselineReplayRefusalCount?: number;
  readonly deltaReplayRefusalCount: number;
  readonly healthy: boolean;
};

const sumReplayRefusals = (replayRefusals: unknown): number => {
  if (typeof replayRefusals !== "object" || replayRefusals === null) return 0;
  const totals = (replayRefusals as { readonly totals?: unknown }).totals;
  if (typeof totals !== "object" || totals === null) return 0;
  let sum = 0;
  for (const phaseTotals of Object.values(totals as Record<string, unknown>)) {
    if (typeof phaseTotals !== "object" || phaseTotals === null) continue;
    for (const rawCount of Object.values(
      phaseTotals as Record<string, unknown>,
    )) {
      const parsed = Number(rawCount);
      if (Number.isFinite(parsed) && parsed > 0) sum += parsed;
    }
  }
  return sum;
};

/**
 * Probes `mg-challenger`'s operations HTTP surface (`/readyz` and `/v1/status`)
 * to verify it stayed responsive, caught up, and free of new replay refusals or
 * fatal alerts during the stress run. When `baseline` is supplied (captured
 * before the run), cumulative lifetime refusal totals and durable historical
 * alerts are attributed strictly as deltas for this run.
 */
export const probeChallengerHealth = async ({
  endpoint,
  baseline,
  timeoutMs = DEFAULT_CHALLENGER_PROBE_TIMEOUT_MS,
  fetchImpl = fetch,
}: {
  readonly endpoint: string;
  readonly baseline?: E2EL2StressChallengerReconciliation;
  readonly timeoutMs?: number;
  readonly fetchImpl?: typeof fetch;
}): Promise<E2EL2StressChallengerReconciliation> => {
  const baseUrl = endpoint.replace(/\/+$/u, "");
  const startedAt = performance.now();
  const controller = new AbortController();
  const timer = setTimeout(() => controller.abort(), timeoutMs);
  timer.unref?.();
  try {
    const [readyzResp, statusResp] = await Promise.all([
      fetchImpl(`${baseUrl}/readyz`, { signal: controller.signal }),
      fetchImpl(`${baseUrl}/v1/status`, { signal: controller.signal }),
    ]);
    const readyzBody = (await readyzResp.json().catch(() => ({}))) as {
      readonly ready?: unknown;
      readonly reasons?: unknown;
    };
    const statusBody = (await statusResp.json().catch(() => ({}))) as {
      readonly liveness?: unknown;
      readonly readiness?: unknown;
      readonly readinessReasons?: unknown;
      readonly activeAlerts?: unknown;
      readonly replayRefusals?: {
        readonly rootMismatch?: unknown;
        readonly totals?: unknown;
      };
    };
    const probeLatencyMs = Number(
      Math.max(0, performance.now() - startedAt).toFixed(2),
    );
    const ready = readyzResp.status === 200 && readyzBody.ready === true;
    const liveness =
      typeof statusBody.liveness === "string" ? statusBody.liveness : "unknown";
    const readiness =
      typeof statusBody.readiness === "string"
        ? statusBody.readiness
        : ready
          ? "ready"
          : "not_ready";
    const rawReasons = Array.isArray(statusBody.readinessReasons)
      ? statusBody.readinessReasons
      : Array.isArray(readyzBody.reasons)
        ? readyzBody.reasons
        : [];
    const readinessReasons = rawReasons.map(String);
    const activeAlertCodes = Array.isArray(statusBody.activeAlerts)
      ? statusBody.activeAlerts
          .map((entry) =>
            typeof entry === "object" &&
            entry !== null &&
            typeof (entry as { readonly code?: unknown }).code === "string"
              ? (entry as { readonly code: string }).code
              : undefined,
          )
          .filter((code): code is string => code !== undefined)
      : [];
    const replayRefusalCount = sumReplayRefusals(statusBody.replayRefusals);
    const baselineReplayRefusalCount = baseline?.replayRefusalCount;
    const deltaReplayRefusalCount =
      baselineReplayRefusalCount === undefined
        ? replayRefusalCount
        : Math.max(0, replayRefusalCount - baselineReplayRefusalCount);
    const hasRootMismatch =
      statusBody.replayRefusals !== undefined &&
      statusBody.replayRefusals.rootMismatch !== null &&
      statusBody.replayRefusals.rootMismatch !== undefined;
    const baselineAlertSet = new Set(baseline?.activeAlertCodes ?? []);
    const hasFatalAlert = activeAlertCodes.some(
      (code) =>
        FATAL_CHALLENGER_ALERT_CODES.has(code) &&
        !(
          DURABLE_HISTORICAL_ALERT_CODES.has(code) && baselineAlertSet.has(code)
        ),
    );
    const healthy =
      ready &&
      statusResp.status === 200 &&
      liveness === "live" &&
      readiness === "ready" &&
      readinessReasons.length === 0 &&
      deltaReplayRefusalCount === 0 &&
      !hasRootMismatch &&
      !hasFatalAlert;
    return {
      endpoint: baseUrl,
      probeLatencyMs,
      readyzStatus: readyzResp.status,
      ready,
      liveness,
      readiness,
      readinessReasons,
      activeAlertCodes,
      replayRefusalCount,
      ...(baselineReplayRefusalCount === undefined
        ? {}
        : { baselineReplayRefusalCount }),
      deltaReplayRefusalCount,
      healthy,
    };
  } catch (error) {
    const probeLatencyMs = Number(
      Math.max(0, performance.now() - startedAt).toFixed(2),
    );
    const detail = error instanceof Error ? error.message : String(error);
    return {
      endpoint: baseUrl,
      probeLatencyMs,
      readyzStatus: 0,
      ready: false,
      liveness: "unreachable",
      readiness: "not_ready",
      readinessReasons: [`probe_failed:${detail}`],
      activeAlertCodes: [],
      replayRefusalCount: 0,
      ...(baseline === undefined
        ? {}
        : { baselineReplayRefusalCount: baseline.replayRefusalCount }),
      deltaReplayRefusalCount: 0,
      healthy: false,
    };
  } finally {
    clearTimeout(timer);
  }
};
