import { performance } from "node:perf_hooks";

import { runDeadlineBatchedSchedule } from "./lib/deadline-batched-schedule.mjs";
import {
  acceptedStatuses,
  counterDelta,
  isDrainComplete,
  terminalStatuses,
} from "./throughput-benchmark-utils.mjs";
import {
  createStageStats,
  findAvailableCursor,
  remainingTxCount,
  sleep,
  snapshotCursorPositions,
  takeNextTx,
} from "./throughput-valid-stress.create-runtime-sampler.mjs";
import {
  fetchTxStatus,
  readCounters,
  submitTxHex,
} from "./throughput-valid-stress.node-client.mjs";
import {
  writeEngineEvent,
  writeSubmitRecord,
} from "./throughput-valid-stress.run-records.mjs";
import {
  drainTimeoutSec,
  metricsPollMs,
  retry503,
  statusSampleSize,
  submitConcurrency,
  txStatusRetryDelayMs,
  waitForCommit,
  waitForMerge,
} from "./throughput-valid-stress.settings.mjs";

const recordSubmitResult = (stage, tx, result) => {
  stage.logicalSubmitAttempts += 1;
  stage.physicalSubmitAttempts += result.physicalAttemptCount ?? 1;
  stage.bytesSent += Buffer.byteLength(tx.txHex, "hex");
  const key = String(result.status);
  stage.submitStatusCounts[key] = (stage.submitStatusCounts[key] ?? 0) + 1;
  stage.submitLatencyMs.push(result.latencyMs ?? 0);
  for (const attempt of result.attempts ?? []) {
    const attemptKey = String(attempt.status);
    stage.physicalSubmitStatusCounts[attemptKey] =
      (stage.physicalSubmitStatusCounts[attemptKey] ?? 0) + 1;
    stage.submitAttemptLatencyMs.push(attempt.latencyMs ?? 0);
    if (attempt.status === 429 || attempt.status === 503) {
      stage.queueFullResponses += 1;
    }
  }
  if (result.ok) {
    stage.submitted += 1;
    stage.submittedAtByTxId.set(tx.txIdHex, Date.now());
    if (stage.statusSampleTxIds.length < statusSampleSize) {
      stage.statusSampleTxIds.push(tx.txIdHex);
    }
    return;
  }

  stage.submitErrors += 1;
  if (stage.firstErrors.length < 10) {
    stage.firstErrors.push(
      `chain=${tx.chainIndex} index=${tx.txIndex} status=${result.status} error=${result.error ?? "submit_failed"} body=${result.body ?? ""}`,
    );
  }
};

const submitOne = async (
  cursor,
  stage,
  { scheduledAtPerfMs = null, retryLimit = retry503 } = {},
) => {
  const tx = await takeNextTx(cursor);
  if (tx === null) {
    return false;
  }
  const submittedAtMs = Date.now();
  const dispatchedPerfMs = performance.now();
  const scheduleSlipMs =
    scheduledAtPerfMs === null
      ? 0
      : Math.max(0, dispatchedPerfMs - scheduledAtPerfMs);
  const scheduledAtMs =
    scheduledAtPerfMs === null
      ? submittedAtMs
      : Math.round(submittedAtMs - (dispatchedPerfMs - scheduledAtPerfMs));
  if (scheduledAtPerfMs !== null) {
    stage.scheduleLagMs.push(scheduleSlipMs);
  }
  stage.sentStarts += 1;
  const submittedResult = await submitTxHex(tx.txHex, {
    retryLimit,
    expectedTxIdHex: tx.txIdHex,
  });
  recordSubmitResult(stage, tx, submittedResult);
  writeSubmitRecord({
    txHash: tx.txIdHex,
    scheduledAtMs,
    submittedAtMs,
    scheduleSlipMs,
    latencyMs: submittedResult.latencyMs ?? 0,
    statusCode: submittedResult.status ?? null,
    responseTxId: submittedResult.responseTxId ?? null,
    error:
      submittedResult.ok === true
        ? null
        : (submittedResult.error ?? `submit_failed_${submittedResult.status}`),
  });
  if (!submittedResult.ok) {
    cursor.stopped = true;
  }
  return true;
};

export const runClosedLoopStage = async ({
  name,
  cursors,
  durationSec,
  maxTxs = Number.POSITIVE_INFINITY,
  retryLimit = retry503,
}) => {
  const stage = createStageStats({ name, mode: "closed" });
  writeEngineEvent("stage_started", {
    name,
    mode: "closed",
    durationSec,
    maxTxs: Number.isFinite(maxTxs) ? maxTxs : null,
  });
  stage.counterStart = await readCounters();
  stage.startedAtMs = Date.now();
  const deadlineMs = stage.startedAtMs + durationSec * 1000;
  let started = 0;

  await Promise.all(
    cursors.map(async (cursor) => {
      while (Date.now() < deadlineMs && started < maxTxs) {
        if (remainingTxCount([cursor]) <= 0) {
          break;
        }
        started += 1;
        const hadTx = await submitOne(cursor, stage, { retryLimit });
        if (!hadTx || cursor.stopped) {
          break;
        }
      }
    }),
  );

  stage.endedAtMs = Date.now();
  stage.counterEnd = await readCounters();
  writeEngineEvent("stage_finished", {
    name,
    mode: "closed",
    submitted: stage.submitted,
    submitErrors: stage.submitErrors,
    exhausted: remainingTxCount(cursors) <= 0,
  });
  return stage;
};

export const runOpenLoopStage = async ({
  name,
  cursors,
  rateTps,
  durationSec,
  maxTxs = Number.POSITIVE_INFINITY,
  retryLimit = retry503,
}) => {
  if (!Number.isFinite(rateTps) || rateTps <= 0) {
    throw new Error("open-loop stages require a positive target rate");
  }
  const stage = createStageStats({
    name,
    mode: "open",
    targetRateTps: rateTps,
  });
  writeEngineEvent("stage_started", {
    name,
    mode: "open",
    targetRateTps: rateTps,
    durationSec,
    maxTxs: Number.isFinite(maxTxs) ? maxTxs : null,
  });
  stage.counterStart = await readCounters();
  stage.startedAtMs = Date.now();
  stage.cursorPositionsAtStart = snapshotCursorPositions(cursors);
  const startedAt = performance.now();
  const deadline = startedAt + durationSec * 1000;
  const intervalMs = 1000 / rateTps;
  const busy = new Set();
  let nextCursorIndex = 0;
  const durationScheduledStarts = Math.ceil((durationSec * 1000) / intervalMs);
  const totalStarts = Number.isFinite(maxTxs)
    ? Math.min(durationScheduledStarts, Math.floor(maxTxs))
    : durationScheduledStarts;
  const schedule = await runDeadlineBatchedSchedule({
    totalStarts,
    startedAtPerfMs: startedAt,
    deadlinePerfMs: deadline,
    intervalMs,
    maxInFlight: submitConcurrency,
    dispatchStart: ({ scheduledAtPerfMs }) => {
      const selected = findAvailableCursor(cursors, busy, nextCursorIndex);
      if (selected === null) {
        return null;
      }
      const { cursor } = selected;
      nextCursorIndex = selected.nextIndex;
      stage.scheduledStarts += 1;
      busy.add(cursor.chainIndex);
      return submitOne(cursor, stage, {
        scheduledAtPerfMs,
        retryLimit,
      }).finally(() => {
        busy.delete(cursor.chainIndex);
      });
    },
  });
  stage.missedStarts += schedule.missedStarts;
  stage.inFlightHighWater = Math.max(
    stage.inFlightHighWater,
    schedule.maxObservedInFlight,
  );
  stage.endedAtMs = Date.now();
  stage.cursorPositionsAtEnd = snapshotCursorPositions(cursors);
  stage.counterEnd = await readCounters();
  const exhausted =
    remainingTxCount(cursors) <= 0 && performance.now() < deadline;
  stage.abortedCorpusExhausted = exhausted;
  writeEngineEvent("stage_finished", {
    name,
    mode: "open",
    targetRateTps: rateTps,
    submitted: stage.submitted,
    submitErrors: stage.submitErrors,
    aborted_corpus_exhausted: exhausted,
  });
  return stage;
};

export const waitForStageDrain = async (stage) => {
  const startedAt = Date.now();
  let lastCounters = stage.counterEnd ?? (await readCounters());
  while (Date.now() - startedAt <= drainTimeoutSec * 1000) {
    const acceptedDelta = counterDelta(
      stage.counterStart,
      lastCounters,
      "accept",
    );
    const rejectedDelta = counterDelta(
      stage.counterStart,
      lastCounters,
      "reject",
    );
    const commitTxDelta = counterDelta(
      stage.counterStart,
      lastCounters,
      "commitBlockTx",
    );
    const commitBlockDelta = counterDelta(
      stage.counterStart,
      lastCounters,
      "commitBlock",
    );
    const mergeBlockDelta = counterDelta(
      stage.counterStart,
      lastCounters,
      "mergeBlock",
    );
    const settled = isDrainComplete({
      submitted: stage.submitted,
      acceptedDelta,
      rejectedDelta,
    });
    const committed = !waitForCommit || commitTxDelta >= acceptedDelta;
    const merged =
      !waitForMerge || mergeBlockDelta >= Math.max(1, commitBlockDelta);

    if (settled && committed && merged) {
      stage.drainCounters = lastCounters;
      stage.drain = {
        completed: true,
        elapsedMs: Date.now() - startedAt,
        acceptedDelta,
        rejectedDelta,
        commitTxDelta,
        commitBlockDelta,
        mergeBlockDelta,
      };
      return stage.drain;
    }

    await sleep(metricsPollMs);
    lastCounters = await readCounters();
  }

  const acceptedDelta = counterDelta(
    stage.counterStart,
    lastCounters,
    "accept",
  );
  const rejectedDelta = counterDelta(
    stage.counterStart,
    lastCounters,
    "reject",
  );
  stage.drainCounters = lastCounters;
  stage.drain = {
    completed: false,
    elapsedMs: Date.now() - startedAt,
    acceptedDelta,
    rejectedDelta,
    commitTxDelta: counterDelta(
      stage.counterStart,
      lastCounters,
      "commitBlockTx",
    ),
    commitBlockDelta: counterDelta(
      stage.counterStart,
      lastCounters,
      "commitBlock",
    ),
    mergeBlockDelta: counterDelta(
      stage.counterStart,
      lastCounters,
      "mergeBlock",
    ),
  };
  return stage.drain;
};

export const collectStatusLatencies = async (stage) => {
  if (stage.statusSampleTxIds.length === 0) {
    return;
  }
  await Promise.all(
    stage.statusSampleTxIds.map(async (txIdHex) => {
      const submittedAt = stage.submittedAtByTxId.get(txIdHex);
      if (submittedAt === undefined) {
        return;
      }
      const startedAt = Date.now();
      while (Date.now() - startedAt <= drainTimeoutSec * 1000) {
        const status = await fetchTxStatus(txIdHex);
        if (terminalStatuses.has(status)) {
          if (acceptedStatuses.has(status)) {
            stage.statusLatencyMs.push(Date.now() - submittedAt);
          }
          return;
        }
        await sleep(txStatusRetryDelayMs);
      }
    }),
  );
};

export const startCounterMonitor = async (phaseNameRef) => {
  const samples = [];
  let stopped = false;
  const firstCounters = await readCounters();
  let prev = firstCounters;
  let prevTs = Date.now();
  samples.push({
    timestampMs: prevTs,
    phase: phaseNameRef.current,
    counters: firstCounters,
  });

  const loop = (async () => {
    while (!stopped) {
      await sleep(metricsPollMs);
      const now = await readCounters();
      const nowTs = Date.now();
      const dt = (nowTs - prevTs) / 1000;
      samples.push({
        timestampMs: nowTs,
        phase: phaseNameRef.current,
        counters: now,
      });
      writeEngineEvent("counter_sample", {
        timestampMs: nowTs,
        phase: phaseNameRef.current,
        counters: now,
      });
      if (dt > 0) {
        const submitRate = (now.submit - prev.submit) / dt;
        const acceptRate = (now.accept - prev.accept) / dt;
        const rejectRate = (now.reject - prev.reject) / dt;
        const commitTxRate = (now.commitBlockTx - prev.commitBlockTx) / dt;
        const mergeRate = (now.mergeBlock - prev.mergeBlock) / dt;
        console.log(
          `phase=${phaseNameRef.current} rate_submit=${submitRate.toFixed(2)} rate_accept=${acceptRate.toFixed(2)} rate_reject=${rejectRate.toFixed(2)} rate_commit_tx=${commitTxRate.toFixed(2)} rate_merge=${mergeRate.toFixed(2)} queue=${now.validationQueueDepth} mempool=${now.mempoolTx}`,
        );
      }
      prev = now;
      prevTs = nowTs;
    }
  })();

  return {
    samples,
    async stop() {
      stopped = true;
      await loop;
    },
  };
};
