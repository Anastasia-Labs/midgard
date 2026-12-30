import fs from "node:fs";
import path from "node:path";
import { performance } from "node:perf_hooks";

import { runDeadlineBatchedSchedule } from "./lib/deadline-batched-schedule.mjs";
import { summarizeLatency } from "./throughput-benchmark-utils.mjs";
import {
  collectCalibrationRows,
  summarizeScheduleSlip,
} from "./throughput-valid-stress.create-runtime-sampler.mjs";
import {
  httpClient,
  submitTxHex,
} from "./throughput-valid-stress.node-client.mjs";
import { writeEngineEvent } from "./throughput-valid-stress.run-records.mjs";
import {
  calibrationDurationSec,
  calibrationHeadroomMultiplier,
  clientSelfCheckDurationSec,
  clientSelfCheckEnabled,
  clientSelfCheckMinRatio,
  clientSelfCheckMultiplier,
  clientSelfCheckRequired,
  httpConnections,
  missedStartMaxRatio,
  noOpCalibrationPath,
  noOpEndpoint,
  openLoopRate,
  requireNoOpCalibration,
  scheduleLagP95MaxMs,
  scheduleLagP99MaxMs,
  submitConcurrency,
  submitEndpoint,
  targetAcceptedTps,
} from "./throughput-valid-stress.settings.mjs";

export const runNoOpCalibrationStage = async ({ cursors, targetRateTps }) => {
  if (noOpEndpoint === null) {
    if (requireNoOpCalibration) {
      throw new Error(
        "STRESS_REQUIRE_NOOP_CALIBRATION=true but STRESS_NOOP_ENDPOINT is unset",
      );
    }
    return { enabled: false, required: false };
  }
  const calibrationRate = targetRateTps * calibrationHeadroomMultiplier;
  const count = Math.max(
    1,
    Math.ceil(calibrationRate * calibrationDurationSec),
  );
  const rows = await collectCalibrationRows(cursors, count);
  const warmupRequestCount = Math.min(
    httpConnections,
    submitConcurrency,
    rows.length,
  );
  const warmupResults = await Promise.all(
    rows.slice(0, warmupRequestCount).map((txHex) =>
      submitTxHex(txHex, {
        retryLimit: 0,
        endpoint: noOpEndpoint,
        calibrationMode: true,
      }),
    ),
  );
  const warmupFailures = warmupResults.filter((result) => !result.ok).length;
  if (warmupFailures > 0) {
    throw new Error(
      `no-op calibration warmup failed: ${warmupFailures.toString()}/${warmupRequestCount.toString()} requests`,
    );
  }
  const startedAtDate = new Date();
  const startedAtMs = Date.now();
  const startedPerfMs = performance.now();
  const intervalMs = 1000 / calibrationRate;
  const cpuBefore = process.cpuUsage();
  const eluBefore = performance.eventLoopUtilization();
  const scheduleSlipMs = [];
  let submittedCount = 0;
  let failedCount = 0;

  writeEngineEvent("calibration_started", {
    endpoint: noOpEndpoint,
    targetRateTps,
    calibrationRateTps: calibrationRate,
    count,
  });

  const schedule = await runDeadlineBatchedSchedule({
    totalStarts: rows.length,
    startedAtPerfMs: startedPerfMs,
    deadlinePerfMs: startedPerfMs + calibrationDurationSec * 1000,
    intervalMs,
    maxInFlight: submitConcurrency,
    allowPostDeadlineCatchUp: true,
    dispatchStart: ({ startIndex, scheduledAtPerfMs }) => {
      const submittedPerfMs = performance.now();
      scheduleSlipMs.push(Math.max(0, submittedPerfMs - scheduledAtPerfMs));
      return submitTxHex(rows[startIndex], {
        retryLimit: 0,
        endpoint: noOpEndpoint,
        calibrationMode: true,
      })
        .then((result) => {
          if (result.ok) {
            submittedCount += 1;
          } else {
            failedCount += 1;
          }
        })
        .catch(() => {
          failedCount += 1;
        });
    },
  });
  const finishedAtDate = new Date();
  const finishedAtMs = Date.now();
  const elapsedMs = Math.max(1, finishedAtMs - startedAtMs);
  const cpuAfter = process.cpuUsage(cpuBefore);
  const eluAfter = performance.eventLoopUtilization(eluBefore);
  const schedulingElapsedMs = Math.max(
    1,
    (schedule.lastDispatchedAtPerfMs ?? startedPerfMs) - startedPerfMs,
  );
  const achievedRateTps = submittedCount / (schedulingElapsedMs / 1000);
  // The hard count and zero-miss checks still require every calibration start.
  // Apply the formal scheduler's 0.1% wall-clock tolerance to the rate only so
  // a final coarse timer wake does not make an otherwise exact 2x run fail.
  const minRequiredRateTps =
    targetRateTps * calibrationHeadroomMultiplier * (1 - missedStartMaxRatio);
  const p95ScheduleSlipLimitMs = scheduleLagP95MaxMs;
  const p99ScheduleSlipLimitMs = scheduleLagP99MaxMs;
  const slip = summarizeScheduleSlip(scheduleSlipMs);
  const passed =
    achievedRateTps >= minRequiredRateTps &&
    slip.p95 <= p95ScheduleSlipLimitMs &&
    slip.p99 <= p99ScheduleSlipLimitMs &&
    schedule.missedStarts === 0 &&
    failedCount === 0;
  const summary = {
    warmupRequestCount,
    warmupFailures,
    offeredCount: rows.length,
    submittedCount,
    failedCount,
    targetRateTps: calibrationRate,
    maxInFlight: submitConcurrency,
    maxObservedInFlight: schedule.maxObservedInFlight,
    scheduledStarts: schedule.scheduledStarts,
    missedStarts: schedule.missedStarts,
    startedAtIso: startedAtDate.toISOString(),
    finishedAtIso: finishedAtDate.toISOString(),
    durationMs: elapsedMs,
    schedulingDurationMs: schedulingElapsedMs,
    achievedRateTps,
    submittedOfferedRatio: rows.length === 0 ? 0 : submittedCount / rows.length,
    scheduleSlipMs: slip,
    endpoint: noOpEndpoint,
    minRequiredRateTps,
    p95ScheduleSlipLimitMs,
    p99ScheduleSlipLimitMs,
    passed,
    eventLoopUtilization: eluAfter.utilization,
    cpuUserMicros: cpuAfter.user,
    cpuSystemMicros: cpuAfter.system,
    notes: passed ? [] : ["no_op_calibration_gate_failed"],
  };
  fs.mkdirSync(path.dirname(noOpCalibrationPath), { recursive: true });
  fs.writeFileSync(
    noOpCalibrationPath,
    `${JSON.stringify(summary, null, 2)}\n`,
  );
  writeEngineEvent("calibration_finished", { calibration: summary });
  if (requireNoOpCalibration && !passed) {
    throw new Error("no-op calibration failed required gate");
  }
  return summary;
};

export const runClientSelfCheck = async () => {
  if (!clientSelfCheckEnabled) {
    return { enabled: false, required: false };
  }
  const baseRate =
    Number.isFinite(targetAcceptedTps) && targetAcceptedTps > 0
      ? targetAcceptedTps
      : Number.isFinite(openLoopRate) && openLoopRate > 0
        ? openLoopRate
        : 100;
  const targetRate = Math.max(1, baseRate * clientSelfCheckMultiplier);
  const intervalMs = 1000 / targetRate;
  const endpoint =
    noOpEndpoint === null
      ? `${submitEndpoint}/readyz`
      : `${noOpEndpoint}/submit`;
  const requestOptions =
    noOpEndpoint === null
      ? undefined
      : {
          method: "POST",
          headers: {
            "content-type": "application/vnd.midgard.v1+cbor",
          },
          body: Buffer.from([0]),
        };
  const warmupRequestCount = Math.min(httpConnections, submitConcurrency);
  const warmupResponses = await Promise.all(
    Array.from({ length: warmupRequestCount }, () =>
      httpClient.request(endpoint, requestOptions),
    ),
  );
  const warmupFailures = warmupResponses.filter(
    (response) => response.ok !== true,
  ).length;
  if (warmupFailures > 0) {
    throw new Error(
      `benchmark client self-check warmup failed: ${warmupFailures}/${warmupRequestCount} requests`,
    );
  }
  const startedAt = performance.now();
  const deadline = startedAt + clientSelfCheckDurationSec * 1000;
  let ok = 0;
  let failed = 0;
  const latencies = [];
  const totalStarts = Math.ceil(
    (clientSelfCheckDurationSec * 1000) / intervalMs,
  );
  const schedule = await runDeadlineBatchedSchedule({
    totalStarts,
    startedAtPerfMs: startedAt,
    deadlinePerfMs: deadline,
    intervalMs,
    maxInFlight: submitConcurrency,
    dispatchStart: () =>
      httpClient
        .request(endpoint, requestOptions)
        .then((resp) => {
          latencies.push(resp.latencyMs);
          if (resp.ok) {
            ok += 1;
          } else {
            failed += 1;
          }
        })
        .catch(() => {
          failed += 1;
        }),
  });
  const elapsedSec = (performance.now() - startedAt) / 1000;
  const achievedRate = ok / elapsedSec;
  const result = {
    enabled: true,
    required: clientSelfCheckRequired,
    endpoint,
    warmupRequestCount,
    warmupFailures,
    targetRate,
    minRequiredRate: targetRate * clientSelfCheckMinRatio,
    achievedRate,
    scheduled: schedule.scheduledStarts,
    missed: schedule.missedStarts,
    maxObservedInFlight: schedule.maxObservedInFlight,
    ok,
    failed,
    elapsedSec,
    latencyMs: summarizeLatency(latencies),
  };
  if (
    clientSelfCheckRequired &&
    achievedRate < targetRate * clientSelfCheckMinRatio
  ) {
    throw new Error(
      `benchmark client self-check failed: achieved ${achievedRate.toFixed(2)} req/s < required ${(targetRate * clientSelfCheckMinRatio).toFixed(2)} req/s`,
    );
  }
  return result;
};
