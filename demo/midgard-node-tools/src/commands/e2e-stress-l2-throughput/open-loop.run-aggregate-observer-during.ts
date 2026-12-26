import {
  type NoOpCalibrationSummary,
  type OpenLoopPlacementProof,
  type OpenLoopSubmitSummary,
} from "../stress-open-loop.js";
import { type StressMetrics } from "../stress-stage-metrics.compute-metric-window.js";
import { appendEvent } from "./artifact-files.js";
import { type E2EL2StressReconciliation } from "./reconciliation.js";
import { errorMessage } from "./runtime.js";
import {
  type E2EL2StressClassification,
  type E2EL2StressConfig,
  type E2EL2StressRuntime,
} from "./types.js";

type AggregateObserverRunSummary = {
  readonly sampleCount: number;
  readonly errorCount: number;
  readonly overloaded: boolean;
};

export const runAggregateObserverDuring = async <A>({
  config,
  runtime,
  action,
  eventsNdjsonPath,
  sleepImpl,
  now,
}: {
  readonly config: E2EL2StressConfig;
  readonly runtime: E2EL2StressRuntime;
  readonly action: () => Promise<A>;
  readonly eventsNdjsonPath: string;
  readonly sleepImpl: (ms: number) => Promise<void>;
  readonly now: () => Date;
}): Promise<{
  readonly result: A;
  readonly observer: AggregateObserverRunSummary;
}> => {
  if (runtime.collectAggregateObserverSample === undefined) {
    return {
      result: await action(),
      observer: { sampleCount: 0, errorCount: 0, overloaded: false },
    };
  }
  let done = false;
  let sampleCount = 0;
  let errorCount = 0;
  let overloaded = false;
  const observer = (async () => {
    while (!done) {
      const sampleStartedAt = now();
      const sampleStartedMs = sampleStartedAt.getTime();
      try {
        const sample = await runtime.collectAggregateObserverSample!({
          at: sampleStartedAt.toISOString(),
          runId: config.runId,
          loadModel: config.loadModel,
        });
        sampleCount += 1;
        const durationMs = Math.max(0, now().getTime() - sampleStartedMs);
        if (durationMs > config.aggregateObserverIntervalMs) {
          overloaded = true;
        }
        await appendEvent(eventsNdjsonPath, {
          event: "stress.aggregate_observer.sample",
          at: sampleStartedAt.toISOString(),
          durationMs,
          overloaded: durationMs > config.aggregateObserverIntervalMs,
          sample,
        });
      } catch (error) {
        errorCount += 1;
        await appendEvent(eventsNdjsonPath, {
          event: "stress.aggregate_observer.error",
          at: now().toISOString(),
          error: errorMessage(error),
        });
      }
      await sleepImpl(config.aggregateObserverIntervalMs);
    }
  })();
  try {
    const result = await action();
    done = true;
    await observer;
    return {
      result,
      observer: { sampleCount, errorCount, overloaded },
    };
  } catch (error) {
    done = true;
    await observer;
    throw error;
  }
};

const MAX_OPEN_LOOP_MISSED_START_RATIO = 0.001;

export type MeasuredEngineStageStats = {
  readonly inFlightHighWater?: number;
  readonly scheduledStarts?: number;
  readonly missedStarts?: number;
  readonly missedStartRatio?: number;
  readonly drainCompleted?: boolean;
  readonly evaluationPassed?: boolean;
  readonly evaluationReasons?: readonly string[];
};

export type EngineStageReportShape = {
  readonly name?: string;
  readonly inFlightHighWater?: number;
  readonly scheduledStarts?: number;
  readonly missedStarts?: number;
  readonly missedStartRatio?: number;
  readonly drain?: { readonly completed?: boolean } | null;
  readonly evaluation?: {
    readonly passed?: boolean;
    readonly reasons?: readonly unknown[];
  } | null;
};

export const extractMeasuredEngineStage = (
  stages: readonly EngineStageReportShape[] | undefined,
): MeasuredEngineStageStats | undefined => {
  if (stages === undefined || stages.length === 0) return undefined;
  const stage =
    stages.find((entry) => entry.name === "measured-open") ??
    stages[stages.length - 1];
  if (stage === undefined) return undefined;
  const evaluationReasons = Array.isArray(stage.evaluation?.reasons)
    ? stage.evaluation.reasons.map(String)
    : undefined;
  return {
    ...(typeof stage.inFlightHighWater === "number" &&
    Number.isSafeInteger(stage.inFlightHighWater) &&
    stage.inFlightHighWater >= 0
      ? { inFlightHighWater: stage.inFlightHighWater }
      : {}),
    ...(typeof stage.scheduledStarts === "number" &&
    Number.isSafeInteger(stage.scheduledStarts) &&
    stage.scheduledStarts >= 0
      ? { scheduledStarts: stage.scheduledStarts }
      : {}),
    ...(typeof stage.missedStarts === "number" &&
    Number.isSafeInteger(stage.missedStarts) &&
    stage.missedStarts >= 0
      ? { missedStarts: stage.missedStarts }
      : {}),
    ...(typeof stage.missedStartRatio === "number" &&
    Number.isFinite(stage.missedStartRatio) &&
    stage.missedStartRatio >= 0
      ? { missedStartRatio: stage.missedStartRatio }
      : {}),
    ...(typeof stage.drain?.completed === "boolean"
      ? { drainCompleted: stage.drain.completed }
      : {}),
    ...(typeof stage.evaluation?.passed === "boolean"
      ? { evaluationPassed: stage.evaluation.passed }
      : {}),
    ...(evaluationReasons === undefined ? {} : { evaluationReasons }),
  };
};

export const classifyOpenLoopRun = ({
  metrics,
  submission,
  calibration,
  placement,
  observer,
  reconciliation,
  measuredStage,
}: {
  readonly metrics: StressMetrics;
  readonly submission: OpenLoopSubmitSummary;
  readonly calibration?: NoOpCalibrationSummary;
  readonly placement: OpenLoopPlacementProof;
  readonly observer: AggregateObserverRunSummary;
  readonly reconciliation?: E2EL2StressReconciliation;
  readonly measuredStage?: MeasuredEngineStageStats;
}): E2EL2StressClassification => {
  const missedStarts = measuredStage?.missedStarts ?? 0;
  const scheduledTotal =
    (measuredStage?.scheduledStarts ?? submission.offeredCount) + missedStarts;
  const missedStartRatio =
    measuredStage?.missedStartRatio ??
    (scheduledTotal > 0 ? missedStarts / scheduledTotal : 0);
  const clientLagEvaluationFailure =
    measuredStage?.evaluationPassed === false &&
    (measuredStage.evaluationReasons ?? []).some(
      (reason) =>
        reason.startsWith("schedule_lag_p") ||
        reason.startsWith("missed_start_ratio"),
    );
  if (
    !placement.validForUpperBoundClaim ||
    calibration?.passed === false ||
    submission.submittedOfferedRatio < 0.98 ||
    missedStartRatio > MAX_OPEN_LOOP_MISSED_START_RATIO ||
    clientLagEvaluationFailure
  ) {
    return "client_overloaded";
  }
  if (observer.overloaded || observer.errorCount > 0) {
    return "observer_overloaded";
  }
  if (
    reconciliation !== undefined &&
    reconciliation.drainCompleted !== false &&
    reconciliation.silentlyDroppedCount > 0
  ) {
    return "silent_drop_detected";
  }
  if (
    reconciliation?.challenger !== undefined &&
    !reconciliation.challenger.healthy
  ) {
    return "challenger_unhealthy";
  }
  if (
    reconciliation?.mgNode !== undefined &&
    reconciliation.mgNode.notFoundCount > 0
  ) {
    return "mg_node_reconciliation_failed";
  }
  if (
    metrics.l2Admission.status !== "complete" ||
    metrics.l2Admission.count < submission.submittedCount ||
    measuredStage?.evaluationPassed === false
  ) {
    return "validation_bottleneck";
  }
  if (metrics.fullFinality.status === "complete") {
    return "full_pipeline_sustained";
  }
  return "ingress_ok_commit_failed";
};
