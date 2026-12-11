import { spawn } from "node:child_process";
import { createWriteStream } from "node:fs";
import { join } from "node:path";

import {
  type CanonicalEngineArtifactPaths,
  type CanonicalEngineRunResult,
  type E2EL2StressConfig,
} from "./types.js";

export const canonicalEnginePaths = (
  outDir: string,
): CanonicalEngineArtifactPaths => ({
  engineReportJson: join(outDir, "engine-report.json"),
  engineEventsNdjson: join(outDir, "engine-events.ndjson"),
  submitRecordsNdjson: join(outDir, "submit-records.ndjson"),
  noopCalibrationJson: join(outDir, "noop-calibration.json"),
  stdoutLog: join(outDir, "engine.stdout.log"),
  stderrLog: join(outDir, "engine.stderr.log"),
});

/**
 * Open-loop route settings for the stress engine:
 * - `node`: submissions go over the sequencer's Unix socket with synthetic
 *   `x-midgard-client-ip` spread.
 * - `mg-node`: submissions go over loopback TCP to `mg-node`, bound to
 *   distinct `127.1.x.1` / `127.2.x.1` source IPs.
 */
export const openLoopRouteEngineEnv = (
  config: E2EL2StressConfig,
): Record<string, string> => {
  if (config.route?.kind === "node") {
    return {
      STRESS_SUBMIT_SOCKET_PATH: config.route.socketPath,
      STRESS_CLIENT_IP_SPREAD: config.route.clientSpread.toString(),
      STRESS_CLIENT_ACTIVE_MAX: config.route.clientActiveMax.toString(),
      STRESS_LOADGEN_COHOSTED: "true",
    };
  }
  if (config.route?.kind === "mg-node") {
    return {
      // Clear any inherited sequencer Unix socket so mg-node runs always use TCP loopback spread.
      STRESS_SUBMIT_SOCKET_PATH: "",
      STRESS_CLIENT_IP_SPREAD: config.route.clientSpread.toString(),
      STRESS_CLIENT_ACTIVE_MAX: config.route.clientActiveMax.toString(),
      STRESS_LOADGEN_COHOSTED: "true",
    };
  }
  return { STRESS_SUBMIT_SOCKET_PATH: "" };
};

export const runCanonicalEngineProcess = async ({
  config,
  paths,
  signal,
}: {
  readonly config: E2EL2StressConfig;
  readonly paths: CanonicalEngineArtifactPaths;
  readonly signal?: AbortSignal;
}): Promise<CanonicalEngineRunResult> =>
  await new Promise((resolve, reject) => {
    const child = spawn(
      process.execPath,
      ["scripts/throughput-valid-stress.mjs"],
      {
        cwd: process.cwd(),
        env: {
          ...process.env,
          STRESS_SUBMIT_ENDPOINT: config.nodeEndpoint,
          MIDGARD_READ_URL: config.readEndpoint,
          STRESS_MODE: "open",
          STRESS_OPEN_LOOP_RATE_TPS: config.targetRateTps.toString(),
          STRESS_MEASURED_SEC: (config.openLoopDurationMs / 1000).toString(),
          STRESS_SUBMIT_CONCURRENCY: config.openLoopMaxInFlight.toString(),
          STRESS_HTTP_CONNECTIONS: config.openLoopMaxInFlight.toString(),
          STRESS_CORPUS_PATH: config.corpusPath ?? "",
          STRESS_CORPUS_SHAPE: config.corpusShape,
          STRESS_CORPUS_SLICE_ID: config.corpusSliceId,
          STRESS_MAX_CHAINS: "auto",
          STRESS_REPORT_PATH: paths.engineReportJson,
          STRESS_ENGINE_EVENTS_PATH: paths.engineEventsNdjson,
          STRESS_SUBMIT_RECORDS_PATH: paths.submitRecordsNdjson,
          STRESS_NOOP_CALIBRATION_PATH: paths.noopCalibrationJson,
          ...(config.noOpCalibrationEndpoint === undefined
            ? {}
            : { STRESS_NOOP_ENDPOINT: config.noOpCalibrationEndpoint }),
          STRESS_REQUIRE_NOOP_CALIBRATION: config.requireNoOpCalibration
            ? "true"
            : "false",
          STRESS_CALIBRATION_DURATION_SEC: (
            config.noOpCalibrationDurationMs / 1000
          ).toString(),
          ...(config.metricsEndpoint === undefined
            ? {}
            : { STRESS_METRICS_ENDPOINT: config.metricsEndpoint }),
          STRESS_CLIENT_SELF_CHECK: "false",
          STRESS_REQUIRE_METRIC_PRESENCE: "false",
          ...openLoopRouteEngineEnv(config),
        },
      },
    );
    const stdout = createWriteStream(paths.stdoutLog, { flags: "w" });
    const stderr = createWriteStream(paths.stderrLog, { flags: "w" });
    child.stdout.pipe(stdout);
    child.stderr.pipe(stderr);
    const abort = (): void => {
      child.kill("SIGTERM");
      setTimeout(() => child.kill("SIGKILL"), 5_000).unref();
    };
    signal?.addEventListener("abort", abort, { once: true });
    child.once("error", reject);
    child.once("close", (exitCode, exitSignal) => {
      signal?.removeEventListener("abort", abort);
      stdout.end();
      stderr.end();
      resolve({
        exitCode: exitCode ?? 1,
        signal: exitSignal,
      });
    });
  });
