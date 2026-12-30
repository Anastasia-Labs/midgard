import {
  BENCHMARK_WINDOWS_MS,
  classifyLikelyBottleneckWithEvidence,
  gaugeSlopePerSec,
  summarizeL1Observation,
  summarizeLatency,
  summarizeRollingRates,
} from "./throughput-benchmark-utils.mjs";
import { remainingTxCount } from "./throughput-valid-stress.create-runtime-sampler.mjs";
import {
  benchmarkMode,
  chainLength,
  corpusIndexPath,
  corpusManifestPath,
  corpusPath,
  corpusShape,
  corpusSliceId,
  nodeSaturationMinRatio,
  profileMode,
  reportPath,
  scenarioClass,
  scenarioName,
  submitConcurrency,
  targetAcceptedTps,
  waitForCommit,
  waitForMerge,
} from "./throughput-valid-stress.settings.mjs";

/** Builds the run's report from its stages and monitor samples. */
export const summarizeRun = ({
  usingCorpus,
  workload,
  configForReport,
  clientSelfCheck,
  measuredStages,
  stageReports,
  candidateEvaluations,
  findMaxResult,
  monitorSamples,
  finalCounterSnapshot,
  phaseRecorder,
  runtime,
  runtimeMetadata,
  git,
  pyroscope,
  pgBefore,
  pgAfter,
}) => {
  const {
    candidates,
    fanout,
    effectiveCandidates,
    selectedChains,
    uniquePrebuiltTxIdCount,
    replaySkipped,
    duplicateSkipped,
    chainBuildSkipped,
    cursors,
    corpusManifest,
    corpusArtifactIdentity,
    corpusValidation,
    noOpCalibration,
  } = workload;
  const primaryMeasuredStages =
    benchmarkMode === "find-max" && findMaxResult !== null
      ? measuredStages.filter((stage) =>
          findMaxResult.confirmationStageNames.includes(stage.name),
        )
      : measuredStages;

  const measuredElapsedSec = primaryMeasuredStages.reduce(
    (acc, stage) => acc + stage.measuredElapsedSec,
    0,
  );
  const measuredSubmitted = primaryMeasuredStages.reduce(
    (acc, stage) => acc + stage.submitted,
    0,
  );
  const measuredPhysicalSubmitAttempts = primaryMeasuredStages.reduce(
    (acc, stage) => acc + stage.physicalSubmitAttempts,
    0,
  );
  const measuredQueueFullResponses = primaryMeasuredStages.reduce(
    (acc, stage) => acc + stage.queueFullResponses,
    0,
  );
  const measuredSubmitErrors = primaryMeasuredStages.reduce(
    (acc, stage) => acc + stage.submitErrors,
    0,
  );
  const measuredAcceptedDelta = primaryMeasuredStages.reduce(
    (acc, stage) => acc + stage.acceptedDelta,
    0,
  );
  const measuredRejectedDelta = primaryMeasuredStages.reduce(
    (acc, stage) => acc + stage.rejectedDelta,
    0,
  );
  const measuredCommitTxDelta = primaryMeasuredStages.reduce(
    (acc, stage) => acc + stage.commitTxDelta,
    0,
  );
  const measuredMergeBlockDelta = primaryMeasuredStages.reduce(
    (acc, stage) => acc + stage.mergeBlockDelta,
    0,
  );
  const measuredMonitorSamples = monitorSamples.filter((sample) =>
    String(sample.phase).startsWith("measured"),
  );
  const rollingRateSamples =
    measuredMonitorSamples.length >= 2
      ? measuredMonitorSamples
      : monitorSamples;
  const rollingRates = summarizeRollingRates(
    rollingRateSamples,
    ["submit", "accept", "reject", "commitBlockTx", "mergeBlock"],
    BENCHMARK_WINDOWS_MS,
  );
  const combinedScheduleLag = summarizeLatency(
    primaryMeasuredStages.flatMap((stage) => stage.scheduleLagSamplesMs ?? []),
  );
  const missingRequiredMetrics = [
    ...new Set(
      primaryMeasuredStages.flatMap(
        (stage) => stage.missingRequiredMetrics ?? [],
      ),
    ),
  ];
  const measuredBacklogSlope = gaugeSlopePerSec(
    measuredMonitorSamples.length >= 2
      ? measuredMonitorSamples
      : monitorSamples,
    "validationQueueDepth",
  );
  const l1Observation = summarizeL1Observation(measuredMonitorSamples);
  const bottleneck = classifyLikelyBottleneckWithEvidence({
    submitted: measuredSubmitted,
    submitErrors: measuredSubmitErrors,
    queueFullResponses: measuredQueueFullResponses,
    acceptedDelta: measuredAcceptedDelta,
    rejectedDelta: measuredRejectedDelta,
    commitTxDelta: measuredCommitTxDelta,
    mergeBlockDelta: measuredMergeBlockDelta,
    targetAcceptedTps:
      benchmarkMode === "find-max" && findMaxResult !== null
        ? findMaxResult.maxSustainableAcceptedTxPerSec
        : targetAcceptedTps,
    avgAcceptedTps:
      measuredElapsedSec > 0 ? measuredAcceptedDelta / measuredElapsedSec : 0,
    clientSelfCheck,
    endCounters: finalCounterSnapshot,
    waitForCommit,
    waitForMerge,
    scheduleLagMs: combinedScheduleLag,
    submitConcurrency,
    backlogSlopePerSec: measuredBacklogSlope,
    requiredMetricsMissing: missingRequiredMetrics,
  });

  const corpusConsumption =
    usingCorpus && typeof cursors.consumptionSnapshot === "function"
      ? cursors.consumptionSnapshot()
      : null;
  const summary = {
    scenario: scenarioName,
    scenarioClass,
    chainCount: selectedChains.length,
    chainLength,
    attempted: selectedChains.reduce((acc, chain) => acc + chain.txs.length, 0),
    remaining: remainingTxCount(cursors),
    replaySkipped,
    duplicateSkipped,
    chainBuildSkipped,
    fanoutTxCount: fanout.fanoutTxCount,
    fanoutOutputCount: fanout.fanoutOutputCount,
    uniquePrebuiltTxIds: uniquePrebuiltTxIdCount,
    corpus: usingCorpus
      ? {
          path: corpusPath,
          indexPath: corpusIndexPath,
          manifestPath: corpusManifestPath,
          sliceId: corpusSliceId,
          shape: corpusShape,
          validation: corpusValidation,
          artifactIdentity: corpusArtifactIdentity,
          consumption: corpusConsumption,
        }
      : null,
    calibration:
      "enabled" in noOpCalibration && noOpCalibration.enabled === false
        ? null
        : noOpCalibration,
    nodeSaturationProof: primaryMeasuredStages.map((stage) => ({
      stageName: stage.name,
      offeredRatePerSec:
        stage.evaluation?.nodeSaturation?.offeredRatePerSec ?? null,
      acceptedRatePerSec:
        stage.evaluation?.nodeSaturation?.acceptedRatePerSec ?? null,
      ratio: stage.evaluation?.nodeSaturation?.ratio ?? null,
      minRatio: nodeSaturationMinRatio,
      passed: stage.evaluation?.nodeSaturation?.passed ?? false,
    })),
    primaryStageNames: primaryMeasuredStages.map((stage) => stage.name),
    submitted: measuredSubmitted,
    physicalSubmitAttempts: measuredPhysicalSubmitAttempts,
    submitErrors: measuredSubmitErrors,
    queueFullResponses: measuredQueueFullResponses,
    acceptDelta: measuredAcceptedDelta,
    rejectDelta: measuredRejectedDelta,
    commitTxDelta: measuredCommitTxDelta,
    mergeBlockDelta: measuredMergeBlockDelta,
    physicalSubmitAttemptsPerSec:
      measuredElapsedSec > 0
        ? measuredPhysicalSubmitAttempts / measuredElapsedSec
        : 0,
    queuedSubmitSuccessPerSec:
      measuredElapsedSec > 0 ? measuredSubmitted / measuredElapsedSec : 0,
    durablyAdmittedPerSecond:
      measuredElapsedSec > 0 ? measuredSubmitted / measuredElapsedSec : 0,
    avgAcceptedTps:
      measuredElapsedSec > 0 ? measuredAcceptedDelta / measuredElapsedSec : 0,
    acceptedPerSecond:
      measuredElapsedSec > 0 ? measuredAcceptedDelta / measuredElapsedSec : 0,
    committedTxPerSec:
      measuredElapsedSec > 0 ? measuredCommitTxDelta / measuredElapsedSec : 0,
    mergeBlocksPerSec:
      measuredElapsedSec > 0 ? measuredMergeBlockDelta / measuredElapsedSec : 0,
    maxAcceptRate1s: rollingRates.accept?.["1s"] ?? 0,
    maxSubmitRate1s: rollingRates.submit?.["1s"] ?? 0,
    maxRejectRate1s: rollingRates.reject?.["1s"] ?? 0,
    maxCommitTxRate1s: rollingRates.commitBlockTx?.["1s"] ?? 0,
    maxMergeBlockRate1s: rollingRates.mergeBlock?.["1s"] ?? 0,
    targetAcceptedTps,
    maxSustainableAcceptedTxPerSec:
      findMaxResult?.maxSustainableAcceptedTxPerSec ?? null,
    measuredElapsedSec,
    bottleneck: bottleneck.label,
    bottleneckEvidence: bottleneck,
    missingRequiredMetrics,
    measuredBacklogSlopePerSec: measuredBacklogSlope,
    l1Observation,
    reportPath,
    firstErrors: primaryMeasuredStages
      .flatMap((stage) => stage.firstErrors)
      .slice(0, 10),
  };

  const report = {
    benchmark: "midgard-l2-throughput",
    version: 1,
    scenario: scenarioName,
    scenarioClass,
    generatedAtIso: new Date().toISOString(),
    metadata: {
      git,
      runtime: runtimeMetadata,
    },
    config: configForReport,
    clientSelfCheck,
    calibration: {
      noOp:
        "enabled" in noOpCalibration && noOpCalibration.enabled === false
          ? null
          : noOpCalibration,
      nodeSaturationByStage: primaryMeasuredStages.map((stage) => ({
        stageName: stage.name,
        offeredRatePerSec:
          stage.evaluation?.nodeSaturation?.offeredRatePerSec ?? null,
        acceptedRatePerSec:
          stage.evaluation?.nodeSaturation?.acceptedRatePerSec ?? null,
        ratio: stage.evaluation?.nodeSaturation?.ratio ?? null,
        passed: stage.evaluation?.nodeSaturation?.passed ?? false,
      })),
    },
    sourceUtxos: {
      selectedBeforeFanout: candidates.length,
      selectedAfterFanout: effectiveCandidates.length,
      fanoutTxCount: fanout.fanoutTxCount,
      fanoutOutputCount: fanout.fanoutOutputCount,
    },
    workload: {
      name: usingCorpus ? "prebuilt-corpus" : "valid-native-chain",
      chainCount: selectedChains.length,
      chainLength,
      corpusManifest,
      corpusArtifactIdentity,
      uniquePrebuiltTxIds: uniquePrebuiltTxIdCount,
    },
    phases: phaseRecorder.list(),
    stages: stageReports,
    candidateEvaluations,
    findMax: findMaxResult,
    rollingRateSampleScope:
      measuredMonitorSamples.length >= 2 ? "measured" : "all",
    rollingRates,
    runtime,
    profiling: {
      nodeProfileMode: profileMode,
      pyroscope,
    },
    postgres: {
      before: pgBefore,
      after: pgAfter,
    },
    summary,
    l1Observation,
  };

  return {
    report,
    primaryMeasuredStages,
    measuredSubmitted,
    measuredAcceptedDelta,
    measuredSubmitErrors,
  };
};
