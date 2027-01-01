#!/usr/bin/env node

import fs from "node:fs";
import path from "node:path";

import { makeWalletsFromEnv } from "./native-tx-workload-utils.mjs";
import { createPhaseRecorder } from "./throughput-benchmark-utils.mjs";
import { runClientSelfCheck } from "./throughput-valid-stress.calibration.mjs";
import {
  createRuntimeSampler,
  remainingTxCount,
  sleep,
} from "./throughput-valid-stress.create-runtime-sampler.mjs";
import { buildStageReport } from "./throughput-valid-stress.evaluate-stage.mjs";
import {
  collectStatusLatencies,
  runClosedLoopStage,
  startCounterMonitor,
  waitForStageDrain,
} from "./throughput-valid-stress.load-stages.mjs";
import { runMeasuredStages } from "./throughput-valid-stress.measured-stages.mjs";
import {
  closeHttpClient,
  readCounters,
} from "./throughput-valid-stress.node-client.mjs";
import { prepareWorkload } from "./throughput-valid-stress.prepare-workload.mjs";
import { readRuntimeMetadata } from "./throughput-valid-stress.run-activity.mjs";
import {
  maybeStartPyroscope,
  readGitMetadata,
  readPgStatStatements,
} from "./throughput-valid-stress.run-provenance.mjs";
import {
  closeRunRecords,
  openRunRecords,
  writeEngineEvent,
} from "./throughput-valid-stress.run-records.mjs";
import {
  benchmarkMode,
  cooldownSec,
  corpusPath,
  corpusShape,
  corpusSliceId,
  envPath,
  loadedStressEnv,
  metricsEndpoint,
  reportPath,
  settingsForReport,
  submitEndpoint,
  warmupSec,
  warmupTxs,
} from "./throughput-valid-stress.settings.mjs";
import { summarizeRun } from "./throughput-valid-stress.summarize-run.mjs";
import { openStreamingCorpusReader } from "./throughput-valid-stress-corpus.mjs";

const writeReport = (report) => {
  fs.mkdirSync(path.dirname(reportPath), { recursive: true });
  fs.writeFileSync(reportPath, `${JSON.stringify(report, null, 2)}\n`);
};

/**
 * Runs the valid-stress throughput benchmark workload.
 */
const main = async () => {
  const runtimeSampler = createRuntimeSampler();
  const phaseNameRef = { current: "setup" };
  const phaseRecorder = createPhaseRecorder();
  const setPhase = (name) => {
    phaseNameRef.current = name;
    phaseRecorder.start(name);
  };

  setPhase("setup");
  let monitor = null;
  const corpusReaders = [];
  const openCorpusReader = (options) => {
    const reader = openStreamingCorpusReader(options);
    corpusReaders.push(reader);
    return reader;
  };

  try {
    const env = loadedStressEnv;
    const usingCorpus = corpusPath !== null;
    const wallets = usingCorpus ? [] : makeWalletsFromEnv(env);
    const minFeeA = BigInt(env.MIN_FEE_A ?? "0");
    const minFeeB = BigInt(env.MIN_FEE_B ?? "0");
    const pyroscope = await maybeStartPyroscope();
    const git = await readGitMetadata();
    const runtimeMetadata = await readRuntimeMetadata();

    openRunRecords();
    writeEngineEvent("engine_started", {
      benchmarkMode,
      submitEndpoint,
      metricsEndpoint,
      corpusPath,
      corpusSliceId,
      corpusShape,
    });

    if (!usingCorpus && wallets.length === 0) {
      throw new Error(`No genesis wallet seeds found in ${envPath}`);
    }

    const configForReport = settingsForReport({
      usingCorpus,
      minFeeA,
      minFeeB,
    });

    console.log("Starting Midgard L2 throughput benchmark with config:");
    console.log(JSON.stringify(configForReport, null, 2));

    setPhase("client-self-check");
    const clientSelfCheck = await runClientSelfCheck();
    if (clientSelfCheck.enabled) {
      console.log("Client self-check:");
      console.log(JSON.stringify(clientSelfCheck, null, 2));
    }

    setPhase("setup");
    const pgBefore = await readPgStatStatements(env, "before");
    const workload = await prepareWorkload({
      usingCorpus,
      wallets,
      minFeeA,
      minFeeB,
      configForReport,
      openCorpusReader,
      setPhase,
    });
    const { cursors } = workload;
    const stageReports = [];
    monitor = await startCounterMonitor(phaseNameRef);

    if (warmupTxs > 0 || warmupSec > 0) {
      setPhase("warmup");
      const warmupStage = await runClosedLoopStage({
        name: "warmup",
        cursors,
        durationSec: warmupSec > 0 ? warmupSec : Number.MAX_SAFE_INTEGER / 1000,
        maxTxs: warmupTxs > 0 ? warmupTxs : Number.POSITIVE_INFINITY,
      });
      await waitForStageDrain(warmupStage);
      await collectStatusLatencies(warmupStage);
      stageReports.push(buildStageReport(warmupStage));
    }

    if (remainingTxCount(cursors) <= 0) {
      throw new Error("No benchmark transactions remain after warmup");
    }

    const { measuredStages, candidateEvaluations, findMaxResult } =
      await runMeasuredStages({ cursors, monitor, setPhase, stageReports });

    setPhase("cooldown");
    if (cooldownSec > 0) {
      await sleep(cooldownSec * 1000);
    }
    const monitorSamples = monitor.samples;
    await monitor.stop();
    monitor = null;
    const finalCounterSnapshot = await readCounters();

    const pgAfter = await readPgStatStatements(env, "after");
    phaseRecorder.end();
    const runtime = runtimeSampler.stop();

    const {
      report,
      primaryMeasuredStages,
      measuredSubmitted,
      measuredAcceptedDelta,
      measuredSubmitErrors,
    } = summarizeRun({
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
    });

    writeReport(report);
    writeEngineEvent("engine_finished", {
      reportPath,
      submitted: measuredSubmitted,
      accepted: measuredAcceptedDelta,
      submitErrors: measuredSubmitErrors,
      findMax: findMaxResult,
    });
    console.log("Benchmark summary:");
    console.log(JSON.stringify(report.summary, null, 2));

    const failedDrain = measuredStages.some(
      (stage) =>
        primaryMeasuredStages.includes(stage) &&
        (stage.drain === null || stage.drain.completed !== true),
    );
    const failedEvaluation = primaryMeasuredStages.some(
      (stage) => stage.evaluation?.passed !== true,
    );
    const corpusExhausted = measuredStages.some(
      (stage) => stage.abortedCorpusExhausted === true,
    );
    if (
      measuredAcceptedDelta <= 0 ||
      measuredSubmitErrors > 0 ||
      corpusExhausted ||
      failedDrain ||
      failedEvaluation ||
      (benchmarkMode === "find-max" && findMaxResult === null)
    ) {
      process.exitCode = 1;
    }
  } finally {
    if (monitor !== null) {
      await monitor.stop();
    }
    await closeRunRecords();
    await Promise.allSettled(corpusReaders.map((reader) => reader.close()));
    await closeHttpClient();
  }
};

main().catch((error) => {
  console.error("throughput-valid-stress failed:", error);
  process.exitCode = 1;
});
