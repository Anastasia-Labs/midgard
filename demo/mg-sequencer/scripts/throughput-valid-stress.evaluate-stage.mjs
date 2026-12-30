import {
  classifyLikelyBottleneckWithEvidence,
  counterDelta,
  gaugeSlopePerSec,
  rateBetweenCounters,
  summarizeCounterWindow,
  summarizeL1Observation,
  summarizeLatency,
  summarizeSubmitSuccessStatuses,
} from "./throughput-benchmark-utils.mjs";
import {
  remainingTxCount,
  sleep,
} from "./throughput-valid-stress.create-runtime-sampler.mjs";
import {
  metricMissingKeys,
  readCounters,
} from "./throughput-valid-stress.node-client.mjs";
import {
  activeCursorCount,
  hasCounterActivity,
} from "./throughput-valid-stress.run-activity.mjs";
import {
  acceptedRateMinRatio,
  backlogSlopeMaxPerSec,
  benchmarkMode,
  candidateCleanTimeoutSec,
  findMaxBinaryIterations,
  findMaxConfirmationSec,
  findMaxMaxCandidates,
  findMaxRepeats,
  idleProbeSec,
  measuredSec,
  metricsPollMs,
  missedStartMaxRatio,
  nodeSaturationMinRatio,
  offeredRateMinRatio,
  openLoopRate,
  rampMaxTps,
  rampStageSec,
  rampStartTps,
  rampStepTps,
  requireIdleNode,
  requireMetricPresence,
  scenarioClass,
  scheduleLagP95MaxMs,
  scheduleLagP99MaxMs,
  submitConcurrency,
  submitLatencyP99MaxMs,
  targetAcceptedTps,
  waitForCommit,
  waitForMerge,
  warmupTxs,
} from "./throughput-valid-stress.settings.mjs";

export const buildStageReport = (stage) => {
  const measuredElapsedMs = Math.max(1, stage.endedAtMs - stage.startedAtMs);
  const endCounters = stage.counterEnd ?? stage.counterStart;
  const drainCounters = stage.drainCounters ?? endCounters;
  const acceptedDelta = counterDelta(stage.counterStart, endCounters, "accept");
  const rejectedDelta = counterDelta(stage.counterStart, endCounters, "reject");
  const commitTxDelta = counterDelta(
    stage.counterStart,
    endCounters,
    "commitBlockTx",
  );
  const commitBlockDelta = counterDelta(
    stage.counterStart,
    endCounters,
    "commitBlock",
  );
  const mergeBlockDelta = counterDelta(
    stage.counterStart,
    endCounters,
    "mergeBlock",
  );
  const drainAcceptedDelta = counterDelta(
    stage.counterStart,
    drainCounters,
    "accept",
  );
  const drainRejectedDelta = counterDelta(
    stage.counterStart,
    drainCounters,
    "reject",
  );
  return {
    name: stage.name,
    mode: stage.mode,
    targetRateTps: stage.targetRateTps,
    startedAtIso: new Date(stage.startedAtMs).toISOString(),
    endedAtIso: new Date(stage.endedAtMs).toISOString(),
    measuredElapsedSec: measuredElapsedMs / 1000,
    logicalSubmitAttempts: stage.logicalSubmitAttempts,
    physicalSubmitAttempts: stage.physicalSubmitAttempts,
    submitted: stage.submitted,
    submitErrors: stage.submitErrors,
    submitStatusCounts: stage.submitStatusCounts,
    physicalSubmitStatusCounts: stage.physicalSubmitStatusCounts,
    queueFullResponses: stage.queueFullResponses,
    firstErrors: stage.firstErrors,
    scheduledStarts: stage.scheduledStarts,
    sentStarts: stage.sentStarts,
    missedStarts: stage.missedStarts,
    missedStartRatio:
      stage.scheduledStarts + stage.missedStarts > 0
        ? stage.missedStarts / (stage.scheduledStarts + stage.missedStarts)
        : 0,
    inFlightHighWater: stage.inFlightHighWater,
    bytesSent: stage.bytesSent,
    measuredWindow: summarizeCounterWindow({
      startCounters: stage.counterStart,
      endCounters,
      elapsedMs: measuredElapsedMs,
      counterKeys: [
        "submit",
        "accept",
        "reject",
        "commitBlock",
        "commitBlockTx",
        "mergeBlock",
      ],
    }),
    measuredAcceptedTps: rateBetweenCounters(
      stage.counterStart,
      endCounters,
      "accept",
      measuredElapsedMs,
    ),
    measuredSubmittedTps: rateBetweenCounters(
      stage.counterStart,
      endCounters,
      "submit",
      measuredElapsedMs,
    ),
    physicalSubmitAttemptsPerSec:
      stage.physicalSubmitAttempts / (measuredElapsedMs / 1000),
    queuedSubmitSuccessPerSec: stage.submitted / (measuredElapsedMs / 1000),
    acceptedDelta,
    rejectedDelta,
    commitBlockDelta,
    commitTxDelta,
    mergeBlockDelta,
    drainAcceptedDelta,
    drainRejectedDelta,
    missingRequiredMetrics: requireMetricPresence
      ? metricMissingKeys(endCounters)
      : [],
    drain: stage.drain,
    submitLatencyMs: summarizeLatency(stage.submitLatencyMs),
    submitAttemptLatencyMs: summarizeLatency(stage.submitAttemptLatencyMs),
    scheduleLagMs: summarizeLatency(stage.scheduleLagMs),
    scheduleLagSamplesMs: stage.scheduleLagMs,
    statusLatencyMs: summarizeLatency(stage.statusLatencyMs),
    abortedCorpusExhausted: stage.abortedCorpusExhausted === true,
  };
};

export const assertCandidateCapacity = ({
  cursors,
  targetRateTps,
  durationSec,
  priorSubmitLatencyP99Ms,
}) => {
  const availableTxs = remainingTxCount(cursors);
  const requiredTxs = Math.ceil(targetRateTps * durationSec * 1.02);
  if (availableTxs < requiredTxs) {
    throw new Error(
      `candidate requires about ${requiredTxs} txs but only ${availableTxs} prebuilt txs remain`,
    );
  }
  const chainCount = activeCursorCount(cursors);
  if (chainCount <= 0) {
    throw new Error("candidate has no active chains");
  }
  if (priorSubmitLatencyP99Ms !== null && priorSubmitLatencyP99Ms > 0) {
    const chainCapacityTps = chainCount / (priorSubmitLatencyP99Ms / 1000);
    if (chainCapacityTps < targetRateTps * offeredRateMinRatio) {
      throw new Error(
        `candidate target ${targetRateTps} TPS exceeds one-in-flight chain capacity estimate ${chainCapacityTps.toFixed(2)} TPS (chains=${chainCount}, prior_submit_p99_ms=${priorSubmitLatencyP99Ms.toFixed(2)})`,
      );
    }
  }
};

export const estimateRequiredCorpusRows = () => {
  const warmupRows = Math.max(0, warmupTxs);
  if (benchmarkMode === "open") {
    return warmupRows + Math.ceil(openLoopRate * measuredSec * 1.02);
  }
  if (benchmarkMode === "ramp") {
    let rows = warmupRows;
    for (
      let targetRate = rampStartTps;
      targetRate <= rampMaxTps;
      targetRate += rampStepTps
    ) {
      rows += Math.ceil(targetRate * rampStageSec * 1.02);
    }
    return rows;
  }
  if (benchmarkMode === "find-max") {
    const exploratoryCandidates =
      Math.floor((rampMaxTps - rampStartTps) / rampStepTps) + 1;
    const candidateCount = Math.min(
      findMaxMaxCandidates,
      Math.max(1, exploratoryCandidates) +
        findMaxBinaryIterations +
        3 * findMaxRepeats,
    );
    const longestDuration = Math.max(rampStageSec, findMaxConfirmationSec);
    return (
      warmupRows +
      Math.ceil(rampMaxTps * longestDuration * candidateCount * 1.02)
    );
  }
  return warmupRows + Math.ceil(targetAcceptedTps * measuredSec * 1.02);
};

export const waitForCandidateCleanliness = async (label) => {
  const startedAt = Date.now();
  let lastCounters = await readCounters();
  while (Date.now() - startedAt <= candidateCleanTimeoutSec * 1000) {
    const missing = requireMetricPresence
      ? metricMissingKeys(lastCounters, ["validationQueueDepth"])
      : [];
    if (missing.length > 0) {
      throw new Error(
        `required metrics missing before ${label}: ${missing.join(",")}`,
      );
    }
    const queueClean = Number(lastCounters.validationQueueDepth ?? 0) === 0;
    const localFinalizationClean =
      !waitForCommit ||
      Number(lastCounters.unconfirmedSubmittedBlockPending ?? 0) === 0;
    const mergeClean =
      !waitForMerge || Number(lastCounters.blocksInQueue ?? 0) === 0;
    if (queueClean && localFinalizationClean && mergeClean) {
      if (requireIdleNode && idleProbeSec > 0) {
        await sleep(idleProbeSec * 1000);
        const afterIdleProbe = await readCounters();
        if (hasCounterActivity(lastCounters, afterIdleProbe)) {
          throw new Error(
            `node was not idle before ${label}; global Prometheus counters changed during idle probe`,
          );
        }
        return afterIdleProbe;
      }
      return lastCounters;
    }
    await sleep(metricsPollMs);
    lastCounters = await readCounters();
  }
  throw new Error(
    `node did not reach a clean candidate window before ${label} within ${candidateCleanTimeoutSec}s`,
  );
};

export const evaluateStagePass = ({ stage, stageReport, monitorSamples }) => {
  const reasons = [];
  const submitSuccessGate = summarizeSubmitSuccessStatuses(
    stageReport.submitStatusCounts,
  );
  const measuredSamples = monitorSamples.filter(
    (sample) =>
      sample.timestampMs >= stage.startedAtMs &&
      sample.timestampMs <= stage.endedAtMs,
  );
  const backlogSlope = gaugeSlopePerSec(
    measuredSamples.length >= 2 ? measuredSamples : monitorSamples,
    "validationQueueDepth",
  );
  const targetRate = Number(stageReport.targetRateTps ?? 0);
  const offeredRate = stageReport.queuedSubmitSuccessPerSec;
  const acceptedRate = stageReport.measuredAcceptedTps;
  const nodeSaturationRatio =
    acceptedRate > 0 ? offeredRate / acceptedRate : null;
  if (stageReport.missingRequiredMetrics.length > 0) {
    reasons.push(
      `missing_required_metrics=${stageReport.missingRequiredMetrics.join(",")}`,
    );
  }
  if (targetRate > 0 && offeredRate < targetRate * offeredRateMinRatio) {
    reasons.push(
      `offered_rate ${offeredRate.toFixed(2)} < ${(targetRate * offeredRateMinRatio).toFixed(2)}`,
    );
  }
  if (targetRate > 0 && acceptedRate < targetRate * acceptedRateMinRatio) {
    reasons.push(
      `accepted_rate ${acceptedRate.toFixed(2)} < ${(targetRate * acceptedRateMinRatio).toFixed(2)}`,
    );
  }
  if (stageReport.submitErrors > 0) {
    reasons.push(`submit_errors=${stageReport.submitErrors}`);
  }
  if (stageReport.queueFullResponses > 0) {
    reasons.push(`queue_full_responses=${stageReport.queueFullResponses}`);
  }
  reasons.push(...submitSuccessGate.reasons);
  if (
    targetRate > 0 &&
    nodeSaturationRatio !== null &&
    nodeSaturationRatio < nodeSaturationMinRatio
  ) {
    reasons.push(
      `node_saturation_ratio ${nodeSaturationRatio.toFixed(4)} < ${nodeSaturationMinRatio}`,
    );
  }
  if (stageReport.rejectedDelta > 0 || stageReport.drainRejectedDelta > 0) {
    reasons.push(
      `unexpected_rejections measured=${stageReport.rejectedDelta} drain=${stageReport.drainRejectedDelta}`,
    );
  }
  if (stageReport.drain === null || stageReport.drain.completed !== true) {
    reasons.push("drain_not_completed");
  }
  if (
    stageReport.scheduleLagMs.p95 !== null &&
    stageReport.scheduleLagMs.p95 > scheduleLagP95MaxMs
  ) {
    reasons.push(
      `schedule_lag_p95_ms ${stageReport.scheduleLagMs.p95.toFixed(2)} > ${scheduleLagP95MaxMs}`,
    );
  }
  if (
    stageReport.scheduleLagMs.p99 !== null &&
    stageReport.scheduleLagMs.p99 > scheduleLagP99MaxMs
  ) {
    reasons.push(
      `schedule_lag_p99_ms ${stageReport.scheduleLagMs.p99.toFixed(2)} > ${scheduleLagP99MaxMs}`,
    );
  }
  if (stageReport.submitLatencyMs.p99 === null) {
    reasons.push("submit_latency_p99_ms missing");
  } else if (stageReport.submitLatencyMs.p99 > submitLatencyP99MaxMs) {
    reasons.push(
      `submit_latency_p99_ms ${stageReport.submitLatencyMs.p99.toFixed(2)} > ${submitLatencyP99MaxMs}`,
    );
  }
  if (stageReport.missedStartRatio > missedStartMaxRatio) {
    reasons.push(
      `missed_start_ratio ${stageReport.missedStartRatio.toFixed(6)} > ${missedStartMaxRatio}`,
    );
  }
  if (backlogSlope > backlogSlopeMaxPerSec) {
    reasons.push(
      `validation_queue_slope_per_sec ${backlogSlope.toFixed(4)} > ${backlogSlopeMaxPerSec}`,
    );
  }
  const l1Observation = summarizeL1Observation(measuredSamples);
  if (scenarioClass === "B") {
    if (
      l1Observation.startTipSlot === null ||
      l1Observation.endTipSlot === null
    ) {
      reasons.push("class_b_l1_observation: tip slots missing");
    }
    if (l1Observation.observedPreprodBlockCount < 2) {
      reasons.push(
        `class_b_l1_observation: observed block count ${l1Observation.observedPreprodBlockCount} < 2`,
      );
    }
    if (l1Observation.interBlockTimeMs.p95 === null) {
      reasons.push("class_b_l1_observation: inter-block p95 missing");
    }
  }
  const bottleneck = classifyLikelyBottleneckWithEvidence({
    submitted: stageReport.submitted,
    submitErrors: stageReport.submitErrors,
    queueFullResponses: stageReport.queueFullResponses,
    acceptedDelta: stageReport.acceptedDelta,
    rejectedDelta: stageReport.rejectedDelta,
    commitTxDelta: stageReport.commitTxDelta,
    mergeBlockDelta: stageReport.mergeBlockDelta,
    targetAcceptedTps: targetRate,
    avgAcceptedTps: stageReport.measuredAcceptedTps,
    clientSelfCheck: null,
    endCounters: stage.counterEnd ?? {},
    waitForCommit,
    waitForMerge,
    scheduleLagMs: stageReport.scheduleLagMs,
    missedStarts: stageReport.missedStarts,
    inFlightHighWater: stageReport.inFlightHighWater,
    submitConcurrency,
    backlogSlopePerSec: backlogSlope,
    requiredMetricsMissing: stageReport.missingRequiredMetrics,
  });
  return {
    passed: reasons.length === 0,
    reasons,
    backlogSlopePerSec: backlogSlope,
    nodeSaturation: {
      offeredRatePerSec: offeredRate,
      acceptedRatePerSec: acceptedRate,
      ratio: nodeSaturationRatio,
      minRatio: nodeSaturationMinRatio,
      passed:
        targetRate <= 0 ||
        nodeSaturationRatio === null ||
        nodeSaturationRatio >= nodeSaturationMinRatio,
    },
    submitSuccessGate,
    l1Observation,
    bottleneck,
  };
};
