import { remainingTxCount } from "./throughput-valid-stress.create-runtime-sampler.mjs";
import {
  assertCandidateCapacity,
  buildStageReport,
  evaluateStagePass,
  waitForCandidateCleanliness,
} from "./throughput-valid-stress.evaluate-stage.mjs";
import {
  collectStatusLatencies,
  runClosedLoopStage,
  runOpenLoopStage,
  waitForStageDrain,
} from "./throughput-valid-stress.load-stages.mjs";
import {
  benchmarkMode,
  findMaxBinaryIterations,
  findMaxConfirmationSec,
  findMaxMaxCandidates,
  findMaxRepeats,
  measuredRetry503,
  measuredSec,
  openLoopRate,
  rampMaxTps,
  rampStageSec,
  rampStartTps,
  rampStepTps,
} from "./throughput-valid-stress.settings.mjs";

/**
 * Runs the measured stages of the configured mode: one closed or open stage,
 * a ramp, or the find-max search with its confirmations.
 */
export const runMeasuredStages = async ({
  cursors,
  monitor,
  setPhase,
  stageReports,
}) => {
  setPhase("measured");
  const measuredStages = [];
  const candidateEvaluations = [];
  let priorSubmitLatencyP99Ms = null;
  let findMaxResult = null;
  const runOpenCandidate = async ({ name, targetRate, durationSec }) => {
    await waitForCandidateCleanliness(name);
    assertCandidateCapacity({
      cursors,
      targetRateTps: targetRate,
      durationSec,
      priorSubmitLatencyP99Ms,
    });
    const stage = await runOpenLoopStage({
      name,
      cursors,
      rateTps: targetRate,
      durationSec,
      retryLimit: measuredRetry503,
    });
    await waitForStageDrain(stage);
    await collectStatusLatencies(stage);
    const stageReport = buildStageReport(stage);
    const evaluation = evaluateStagePass({
      stage,
      stageReport,
      monitorSamples: monitor.samples,
    });
    stageReport.evaluation = evaluation;
    priorSubmitLatencyP99Ms =
      stageReport.submitLatencyMs.p99 ?? priorSubmitLatencyP99Ms;
    measuredStages.push(stageReport);
    stageReports.push(stageReport);
    candidateEvaluations.push({
      name,
      targetRateTps: targetRate,
      durationSec,
      passed: evaluation.passed,
      reasons: evaluation.reasons,
      measuredAcceptedTps: stageReport.measuredAcceptedTps,
      queuedSubmitSuccessPerSec: stageReport.queuedSubmitSuccessPerSec,
      backlogSlopePerSec: evaluation.backlogSlopePerSec,
      bottleneck: evaluation.bottleneck,
    });
    return { stage, stageReport, evaluation };
  };
  const runSearchCandidate = async ({ name, targetRate, durationSec }) => {
    try {
      return await runOpenCandidate({ name, targetRate, durationSec });
    } catch (error) {
      const reason = `preflight_failed: ${error instanceof Error ? error.message : String(error)}`;
      const evaluation = {
        passed: false,
        reasons: [reason],
        backlogSlopePerSec: null,
        bottleneck: {
          label: "benchmark-client limited",
          rule: "candidate preflight failed before measured submission",
          evidence: {
            targetRateTps: targetRate,
            durationSec,
            reason,
          },
        },
      };
      const stageReport = {
        name,
        targetRateTps: targetRate,
        measuredAcceptedTps: 0,
        queuedSubmitSuccessPerSec: 0,
        evaluation,
      };
      candidateEvaluations.push({
        name,
        targetRateTps: targetRate,
        durationSec,
        passed: false,
        reasons: evaluation.reasons,
        measuredAcceptedTps: 0,
        queuedSubmitSuccessPerSec: 0,
        backlogSlopePerSec: null,
        bottleneck: evaluation.bottleneck,
      });
      return { stage: null, stageReport, evaluation };
    }
  };

  if (benchmarkMode === "ramp" || benchmarkMode === "find-max") {
    if (benchmarkMode === "ramp") {
      for (
        let targetRate = rampStartTps;
        targetRate <= rampMaxTps && remainingTxCount(cursors) > 0;
        targetRate += rampStepTps
      ) {
        setPhase(`measured-ramp-${targetRate}`);
        const { stageReport, evaluation } = await runSearchCandidate({
          name: `ramp-${targetRate}`,
          targetRate,
          durationSec: rampStageSec,
        });
        if (!evaluation.passed) {
          console.log(
            `Stopping ramp at target=${targetRate}: reasons=${evaluation.reasons.join("; ")} measured_accepted_tps=${stageReport.measuredAcceptedTps.toFixed(2)}`,
          );
          break;
        }
      }
    } else {
      const exploratoryPassed = [];
      let low = 0;
      let high = null;
      let candidateCount = 0;
      for (
        let targetRate = rampStartTps;
        targetRate <= rampMaxTps &&
        remainingTxCount(cursors) > 0 &&
        candidateCount < findMaxMaxCandidates;
        targetRate += rampStepTps
      ) {
        setPhase(`measured-find-max-ramp-${targetRate}`);
        const result = await runSearchCandidate({
          name: `find-max-ramp-${targetRate}`,
          targetRate,
          durationSec: rampStageSec,
        });
        candidateCount += 1;
        if (result.evaluation.passed) {
          low = targetRate;
          exploratoryPassed.push(targetRate);
        } else {
          high = targetRate;
          break;
        }
      }

      if (high !== null && low > 0) {
        for (
          let iteration = 0;
          iteration < findMaxBinaryIterations &&
          remainingTxCount(cursors) > 0 &&
          candidateCount < findMaxMaxCandidates;
          iteration += 1
        ) {
          const targetRate = Math.round(((low + high) / 2) * 100) / 100;
          if (targetRate <= low || targetRate >= high) {
            break;
          }
          setPhase(`measured-find-max-binary-${iteration}-${targetRate}`);
          const result = await runSearchCandidate({
            name: `find-max-binary-${iteration}-${targetRate}`,
            targetRate,
            durationSec: rampStageSec,
          });
          candidateCount += 1;
          if (result.evaluation.passed) {
            low = targetRate;
            exploratoryPassed.push(targetRate);
          } else {
            high = targetRate;
          }
        }
      }

      const confirmationTargets = [...new Set(exploratoryPassed)]
        .sort((a, b) => b - a)
        .slice(0, 3);
      for (const targetRate of confirmationTargets) {
        const confirmationReports = [];
        let confirmed = true;
        for (
          let repeat = 1;
          repeat <= findMaxRepeats &&
          remainingTxCount(cursors) > 0 &&
          candidateCount < findMaxMaxCandidates;
          repeat += 1
        ) {
          setPhase(`measured-find-max-confirm-${targetRate}-${repeat}`);
          const result = await runSearchCandidate({
            name: `find-max-confirm-${targetRate}-${repeat}`,
            targetRate,
            durationSec: findMaxConfirmationSec,
          });
          candidateCount += 1;
          confirmationReports.push(result.stageReport);
          if (!result.evaluation.passed) {
            confirmed = false;
            break;
          }
        }
        if (confirmed && confirmationReports.length === findMaxRepeats) {
          findMaxResult = {
            maxSustainableAcceptedTxPerSec: targetRate,
            confirmationRepeats: findMaxRepeats,
            confirmationDurationSec: findMaxConfirmationSec,
            confirmationStageNames: confirmationReports.map(
              (report) => report.name,
            ),
            confirmationAcceptedTps: confirmationReports.map(
              (report) => report.measuredAcceptedTps,
            ),
          };
          break;
        }
      }

      if (findMaxResult === null) {
        console.log(
          "find-max did not confirm a sustainable candidate; see candidate evaluations for failure reasons",
        );
      }
    }
  } else if (benchmarkMode === "open") {
    await runOpenCandidate({
      name: "measured-open",
      targetRate: openLoopRate,
      durationSec: measuredSec,
    });
  } else {
    await waitForCandidateCleanliness("measured-closed");
    const stage = await runClosedLoopStage({
      name: "measured-closed",
      cursors,
      durationSec: measuredSec,
      retryLimit: measuredRetry503,
    });
    await waitForStageDrain(stage);
    await collectStatusLatencies(stage);
    const stageReport = buildStageReport(stage);
    stageReport.evaluation = evaluateStagePass({
      stage,
      stageReport,
      monitorSamples: monitor.samples,
    });
    measuredStages.push(stageReport);
    stageReports.push(stageReport);
  }
  return { measuredStages, candidateEvaluations, findMaxResult };
};
