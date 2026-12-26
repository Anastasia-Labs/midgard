import { mkdir, writeFile } from "node:fs/promises";
import { join } from "node:path";

import { formatJson } from "mg-sequencer/commands/command-utils";
import { percentileOfSorted } from "mg-sequencer/percentile";
import { sleep } from "mg-sequencer/sleep";

import {
  buildOpenLoopPlacementProof,
  type NoOpCalibrationSummary,
  type OpenLoopCorpusPlan,
  summarizeOpenLoopSubmissions,
} from "../stress-open-loop.js";
import { buildStressMetrics } from "../stress-stage-metrics.build-full-finality-metric.js";
import { type StressStageMetricDbSources } from "../stress-stage-metrics.compute-metric-window.js";
import {
  appendEvent,
  readCorpusRowsForRecords,
  readJsonFile,
  readSubmitRecords,
  translateEngineEvents,
  writeStressSummaryJson,
} from "./artifact-files.js";
import { artifactConfig } from "./config.raw-artifact-config.js";
import { E2E_L2_STRESS_SUMMARY_SCHEMA_VERSION } from "./constants.js";
import { canonicalEnginePaths, runCanonicalEngineProcess } from "./engine.js";
import {
  classifyOpenLoopRun,
  type EngineStageReportShape,
  extractMeasuredEngineStage,
  runAggregateObserverDuring,
} from "./open-loop.run-aggregate-observer-during.js";
import { measurementEvidenceForConfig } from "./policy.js";
import {
  buildStressReconciliation,
  type E2EL2StressReconciliation,
  filterDbSourcesByTxHashes,
  landedCommitTxHashes,
} from "./reconciliation.js";
import { renderStressSummaryMarkdown } from "./report.js";
import { abortReason, signalWasAborted } from "./runtime.js";
import { parseE2EL2StressSummary } from "./summary-artifact.parse-e2-el2-stress-summary.js";
import {
  type E2EL2StressClassification,
  type E2EL2StressConfig,
  type E2EL2StressRunResult,
  type E2EL2StressRuntime,
  type E2EL2StressTransaction,
} from "./types.js";

export const runOpenLoopUpperBoundStress = async (
  config: E2EL2StressConfig,
  runtime: E2EL2StressRuntime,
): Promise<E2EL2StressRunResult> => {
  if (config.corpusPath === undefined) {
    throw new Error("open-loop upper-bound stress requires a corpusPath");
  }
  const sleepImpl = runtime.sleep ?? sleep;
  const now = runtime.now ?? (() => new Date());
  const signal = runtime.abortSignal;

  await mkdir(config.outDir, { recursive: true });
  const configJsonPath = join(config.outDir, "config.json");
  const eventsNdjsonPath = join(config.outDir, "events.ndjson");
  const summaryJsonPath = join(config.outDir, "summary.json");
  const summaryMarkdownPath = join(config.outDir, "summary.md");
  await writeFile(configJsonPath, `${formatJson(artifactConfig(config))}\n`, {
    encoding: "utf8",
    flag: "w",
  });

  const placement = buildOpenLoopPlacementProof();
  const startedAtDate = now();
  const startedAt = startedAtDate.toISOString();
  const enginePaths = canonicalEnginePaths(config.outDir);
  await appendEvent(eventsNdjsonPath, {
    event: "stress_started",
    at: startedAt,
    runId: config.runId,
    loadModel: config.loadModel,
    workloadProfile: config.workloadProfile,
    corpusShape: config.corpusShape,
    corpusSliceId: config.corpusSliceId,
    placement,
  });

  const challengerBaseline =
    runtime.collectChallengerReconciliation === undefined
      ? undefined
      : await runtime.collectChallengerReconciliation();

  const { result: engineResult, observer } = await runAggregateObserverDuring({
    config,
    runtime,
    eventsNdjsonPath,
    sleepImpl,
    now,
    action: () =>
      (runtime.runCanonicalEngine ?? runCanonicalEngineProcess)({
        config,
        paths: enginePaths,
        signal,
      }),
  });

  const submissionFinishedAtDate = now();
  const submissionFinishedAt = submissionFinishedAtDate.toISOString();

  const engineReport = (await readJsonFile(enginePaths.engineReportJson)) as {
    readonly calibration?: { readonly noOp?: NoOpCalibrationSummary | null };
    readonly stages?: readonly EngineStageReportShape[];
    readonly summary?: { readonly firstErrors?: readonly string[] };
  };
  const measuredStage = extractMeasuredEngineStage(engineReport.stages);
  const submitRecords = await readSubmitRecords(
    enginePaths.submitRecordsNdjson,
  );
  const corpusRowsByTxHash = await readCorpusRowsForRecords({
    corpusPath: config.corpusPath,
    records: submitRecords,
  });
  const corpusRows = submitRecords.flatMap((record) => {
    const row = corpusRowsByTxHash.get(record.txHash);
    return row === undefined ? [] : [row];
  });
  const scheduledTotal =
    (measuredStage?.scheduledStarts ?? submitRecords.length) +
    (measuredStage?.missedStarts ?? 0);
  const corpus: OpenLoopCorpusPlan = {
    rows: corpusRows,
    requiredTransactionCount: Math.max(submitRecords.length, scheduledTotal),
    selectedTransactionCount: submitRecords.length,
    corpusShape: config.corpusShape,
    corpusSliceId: config.corpusSliceId,
  };
  let rawStartedAtMs = startedAtDate.getTime();
  let rawFinishedAtMs = submissionFinishedAtDate.getTime();
  if (submitRecords.length > 0) {
    rawStartedAtMs = Number.POSITIVE_INFINITY;
    rawFinishedAtMs = Number.NEGATIVE_INFINITY;
    for (const record of submitRecords) {
      if (record.scheduledAtMs < rawStartedAtMs) {
        rawStartedAtMs = record.scheduledAtMs;
      }
      const completedAtMs = record.submittedAtMs + record.latencyMs;
      if (completedAtMs > rawFinishedAtMs) {
        rawFinishedAtMs = completedAtMs;
      }
    }
  }
  const summaryStartedAtMs = Math.floor(rawStartedAtMs);
  const summaryFinishedAtMs = Math.max(
    summaryStartedAtMs + 1,
    Math.ceil(rawFinishedAtMs),
  );
  const maxObservedInFlight =
    measuredStage?.inFlightHighWater === undefined
      ? 0
      : Math.min(config.openLoopMaxInFlight, measuredStage.inFlightHighWater);
  const submitResult = {
    records: submitRecords,
    summary: summarizeOpenLoopSubmissions({
      records: submitRecords,
      offeredCount: submitRecords.length,
      targetRateTps: config.targetRateTps,
      maxInFlight: config.openLoopMaxInFlight,
      maxObservedInFlight,
      startedAtMs: summaryStartedAtMs,
      finishedAtMs: summaryFinishedAtMs,
      startedAtIso: new Date(summaryStartedAtMs).toISOString(),
      finishedAtIso: new Date(summaryFinishedAtMs).toISOString(),
    }),
  };
  const calibration = engineReport.calibration?.noOp ?? undefined;
  if (calibration !== undefined) {
    await appendEvent(eventsNdjsonPath, {
      event: "stress.no_op_calibration.finished",
      at: now().toISOString(),
      calibration,
    });
  }
  if (engineResult.exitCode !== 0 && submitRecords.length === 0) {
    throw new Error(
      `canonical stress engine exited with ${engineResult.exitCode.toString()} before submitting records`,
    );
  }
  await translateEngineEvents({
    engineEventsNdjson: enginePaths.engineEventsNdjson,
    eventsNdjsonPath,
    now,
  });
  const submittedTxHashes: string[] = [];
  const reconciliationTxHashes: string[] = [];
  for (const record of submitResult.records) {
    const isHttp2xx =
      record.statusCode !== null &&
      record.statusCode >= 200 &&
      record.statusCode < 300;
    if (!isHttp2xx) continue;
    reconciliationTxHashes.push(record.txHash);
    if (record.error === null) submittedTxHashes.push(record.txHash);
  }
  let dbMetricSources: StressStageMetricDbSources | undefined;
  if (runtime.collectStageMetricSources !== undefined) {
    dbMetricSources = await runtime.collectStageMetricSources({
      txHashes: reconciliationTxHashes,
    });
    await appendEvent(eventsNdjsonPath, {
      event: "stress.stage_metrics.db_sources_collected",
      at: now().toISOString(),
      txHashCount: reconciliationTxHashes.length,
      l2AcceptanceRows: dbMetricSources.l2Acceptances.length,
      l2RejectionRows: dbMetricSources.l2Rejections.length,
      l1CommitRows: dbMetricSources.l1Commits.length,
      immutableRows: dbMetricSources.immutableObservations.length,
      residueRows: dbMetricSources.residue.length,
    });
  }
  let reconciliation: E2EL2StressReconciliation | undefined;
  if (dbMetricSources !== undefined) {
    const landedHashes = landedCommitTxHashes(
      reconciliationTxHashes,
      dbMetricSources,
    );
    const [mgNodeReconciliation, challengerReconciliation] = await Promise.all([
      runtime.collectMgNodeReconciliation === undefined
        ? Promise.resolve(undefined)
        : runtime.collectMgNodeReconciliation({ txHashes: landedHashes }),
      runtime.collectChallengerReconciliation === undefined
        ? Promise.resolve(undefined)
        : runtime.collectChallengerReconciliation({
            baseline: challengerBaseline,
          }),
    ]);
    reconciliation = buildStressReconciliation({
      submittedTxHashes: reconciliationTxHashes,
      dbSources: dbMetricSources,
      drainCompleted: measuredStage?.drainCompleted,
      mgNode: mgNodeReconciliation,
      challenger: challengerReconciliation,
    });
    await appendEvent(eventsNdjsonPath, {
      event: "stress.reconciliation.completed",
      at: now().toISOString(),
      ...reconciliation,
    });
  }
  const metricsDbSources =
    dbMetricSources === undefined ||
    reconciliationTxHashes.length === submittedTxHashes.length
      ? dbMetricSources
      : filterDbSourcesByTxHashes(dbMetricSources, submittedTxHashes);
  const acceptedAtByTxHash = new Map(
    (metricsDbSources?.l2Acceptances ?? []).map((row) => [
      row.txHash,
      row.acceptedAt,
    ]),
  );
  const rejectedTxHashes = new Set(
    (metricsDbSources?.l2Rejections ?? []).map((row) => row.txHash),
  );
  const corpusByTxHash = new Map(corpus.rows.map((row) => [row.txHash, row]));
  const transactions: E2EL2StressTransaction[] = submitResult.records
    .map((record, index): E2EL2StressTransaction => {
      const corpusRow = corpusByTxHash.get(record.txHash)!;
      const successfulSubmit =
        record.statusCode !== null &&
        record.statusCode >= 200 &&
        record.statusCode < 300 &&
        record.error === null;
      const submissionError =
        record.error ??
        `POST /submit returned ${record.statusCode?.toString() ?? "no_status"}`;
      const acceptedAt = acceptedAtByTxHash.get(record.txHash);
      return {
        index,
        phase: "stress",
        txHash: successfulSubmit ? record.txHash : null,
        senderAddress: corpusRow.senderWalletId,
        destinationAddress: corpusRow.outputOutrefs.join(","),
        selectedInputs: successfulSubmit ? [corpusRow.selectedInputOutref] : [],
        submission: successfulSubmit
          ? {
              status: "submitted",
              submittedAt: new Date(record.submittedAtMs).toISOString(),
              durationMs: record.latencyMs,
            }
          : {
              status: "failed",
              submittedAt: null,
              error: submissionError,
            },
        acceptance: !successfulSubmit
          ? { status: "not_submitted", error: submissionError }
          : acceptedAt !== undefined
            ? { status: "accepted", acceptedAt }
            : rejectedTxHashes.has(record.txHash)
              ? { status: "rejected" }
              : { status: "not_observed" },
        finality: { status: "not_observed" },
        workerIndex: 0,
        walletSeedSource: corpusRow.senderWalletId,
      };
    })
    .sort((left, right) => left.index - right.index);
  const finishedAtDate = now();
  const finishedAt = finishedAtDate.toISOString();
  const submittedCount = transactions.filter(
    (tx) => tx.submission.status === "submitted",
  ).length;
  const acceptedCount = transactions.filter(
    (tx) => tx.acceptance.status === "accepted",
  ).length;
  const submissionFailedCount = transactions.filter(
    (tx) => tx.submission.status === "failed",
  ).length;
  const rejectedCount = transactions.filter(
    (tx) => tx.acceptance.status === "rejected",
  ).length;
  const metrics = buildStressMetrics({
    requestedCount: corpus.selectedTransactionCount,
    submittedCount,
    acceptedCount,
    observedCommittedCount: 0,
    startedAt,
    submissionFinishedAt,
    finishedAt,
    transactions,
    ...(metricsDbSources === undefined ? {} : { dbSources: metricsDbSources }),
    ...(runtime.fullFinalityDrainProof === undefined
      ? {}
      : { fullFinalityDrainProof: runtime.fullFinalityDrainProof }),
  });
  const baseClassification = classifyOpenLoopRun({
    metrics,
    submission: submitResult.summary,
    calibration,
    placement,
    observer,
    reconciliation,
    measuredStage,
  });
  const groundTruth =
    runtime.collectGroundTruthMetrics === undefined
      ? undefined
      : await runtime.collectGroundTruthMetrics({
          windowStart: startedAt,
          windowEnd: finishedAt,
          txHashSample: submittedTxHashes.slice(0, 1_000),
          offeredCount: corpus.selectedTransactionCount,
          calibrationProofRef: enginePaths.noopCalibrationJson,
        });
  const fingerprint =
    groundTruth?.fingerprint ??
    (runtime.collectEnvironmentFingerprint === undefined
      ? undefined
      : await runtime.collectEnvironmentFingerprint({
          calibrationProofRef: enginePaths.noopCalibrationJson,
        }));
  const classification: E2EL2StressClassification = submitRecords.some(
    (record) => record.error?.includes("duplicate_or_mismatched_response"),
  )
    ? "duplicate_submission"
    : engineResult.exitCode !== 0 &&
        JSON.stringify(engineReport).includes("corpus_exhausted")
      ? "corpus_exhausted"
      : baseClassification;
  const sortedSubmitLatenciesMs = submitResult.records
    .map((record) => Math.max(0, record.latencyMs))
    .sort((left, right) => left - right);
  const summary = parseE2EL2StressSummary({
    schemaVersion: E2E_L2_STRESS_SUMMARY_SCHEMA_VERSION,
    runId: config.runId,
    status: signalWasAborted(signal) ? "interrupted" : "completed",
    ...(signalWasAborted(signal)
      ? { interruptedReason: abortReason(signal) }
      : {}),
    loadModel: config.loadModel,
    workloadProfile: config.workloadProfile,
    corpusShape: config.corpusShape,
    classification,
    rateSemantics: "offered_tps_uncalibrated",
    burstCycleRatePerSecond: null,
    mode: config.mode,
    ...measurementEvidenceForConfig(config),
    openLoop: {
      targetRateTps: config.targetRateTps,
      durationMs: config.openLoopDurationMs,
      maxInFlight: config.openLoopMaxInFlight,
      corpus,
      submission: submitResult.summary,
      ...(calibration === undefined ? {} : { calibration }),
      placement,
    },
    requestedCount: corpus.selectedTransactionCount,
    notStartedCount: Math.max(
      0,
      corpus.selectedTransactionCount - transactions.length,
    ),
    submittedCount,
    submissionFailedCount,
    acceptedCount,
    acceptanceNotObservedCount: transactions.filter(
      (tx) => tx.acceptance.status === "not_observed",
    ).length,
    acceptanceTimedOutCount: 0,
    finalityTimedOutCount: 0,
    observedCommittedCount: 0,
    unknownFinalityCount: acceptedCount,
    rejectedCount,
    concurrency: config.openLoopMaxInFlight,
    finalityObserver: {
      mode: "aggregate-window",
      maxConcurrentRequests: 0,
      maxObservedConcurrentRequests: 0,
      observedTransactionCount: transactions.length,
      pollRequestCount: 0,
      batchCount: observer.sampleCount,
      errorCount: observer.errorCount,
    },
    startedAt,
    submissionFinishedAt,
    finishedAt,
    submissionDurationMs: Math.max(
      0,
      submissionFinishedAtDate.getTime() - startedAtDate.getTime(),
    ),
    durationMs: Math.max(0, finishedAtDate.getTime() - startedAtDate.getTime()),
    metrics,
    ...(reconciliation === undefined ? {} : { reconciliation }),
    ...(groundTruth === undefined ? {} : { groundTruth }),
    ...(fingerprint === undefined ? {} : { fingerprint }),
    latencyMs: {
      submitP50: percentileOfSorted(sortedSubmitLatenciesMs, 0.5) ?? 0,
      submitP95: percentileOfSorted(sortedSubmitLatenciesMs, 0.95) ?? 0,
      acceptanceP50: 0,
      acceptanceP95: 0,
      commitP50: 0,
      commitP95: 0,
    },
    artifactPaths: {
      configJson: configJsonPath,
      eventsNdjson: eventsNdjsonPath,
      summaryJson: summaryJsonPath,
      summaryMarkdown: summaryMarkdownPath,
      engineReportJson: enginePaths.engineReportJson,
      engineEventsNdjson: enginePaths.engineEventsNdjson,
      submitRecordsNdjson: enginePaths.submitRecordsNdjson,
      noOpCalibrationJson: enginePaths.noopCalibrationJson,
    },
    transactions,
  });
  await writeStressSummaryJson(summaryJsonPath, summary);
  await writeFile(summaryMarkdownPath, renderStressSummaryMarkdown(summary), {
    encoding: "utf8",
  });
  await appendEvent(eventsNdjsonPath, {
    event: "stress_finished",
    at: finishedAt,
    summaryJsonPath,
    summaryMarkdownPath,
    submittedCount,
    acceptedCount,
    rejectedCount,
    submissionFailedCount,
    classification,
  });
  return {
    summary,
    configJsonPath,
    eventsNdjsonPath,
    summaryJsonPath,
    summaryMarkdownPath,
  };
};
