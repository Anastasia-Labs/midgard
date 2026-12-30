import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

import { parseEnv } from "./native-tx-workload-utils.mjs";
import {
  defaultCorpusIndexPath,
  defaultCorpusManifestPath,
} from "./throughput-valid-stress-corpus.mjs";

const __filename = fileURLToPath(import.meta.url);

const __dirname = path.dirname(__filename);

export const pkgRoot = path.resolve(__dirname, "..");

/** The script a run is started with; its hash is part of the report. */
export const benchmarkScriptPath = path.join(
  __dirname,
  "throughput-valid-stress.mjs",
);

export const envPath =
  process.env.STRESS_ENV_FILE ?? path.join(pkgRoot, ".env");

export const loadedStressEnv = fs.existsSync(envPath) ? parseEnv(envPath) : {};

const stressEnv = { ...loadedStressEnv, ...process.env };

export const envValue = (name, fallback = undefined) =>
  stressEnv[name] ?? fallback;

const parsePositiveIntegerSetting = (name, fallback, sentinel = null) => {
  const raw = String(envValue(name, fallback)).trim();
  if (sentinel !== null && raw === sentinel) {
    return { raw, value: Number(fallback), sentinel: true };
  }
  const value = Number.parseInt(raw, 10);
  if (!Number.isFinite(value) || value <= 0) {
    throw new Error(`${name} must be a positive integer`);
  }
  return { raw, value, sentinel: false };
};

const parsePositiveFloatSetting = (name, fallback) => {
  const value = Number.parseFloat(String(envValue(name, fallback)).trim());
  if (!Number.isFinite(value) || value <= 0) {
    throw new Error(`${name} must be a positive number`);
  }
  return value;
};

export const submitEndpoint = envValue(
  "STRESS_SUBMIT_ENDPOINT",
  "http://127.0.0.1:3000",
);

/**
 * The node's Unix socket, for a node with no TCP listener (a public node).
 * Requests to STRESS_SUBMIT_ENDPOINT's origin then go over it, each naming
 * one of STRESS_CLIENT_IP_SPREAD synthetic clients, each its own /24, with at
 * most STRESS_CLIENT_ACTIVE_MAX (the node's per-client cap) in flight. The
 * node's rate limiter stays on: the spread only keeps one client's buckets
 * from binding before the node's capacity does.
 */
export const submitSocketPath =
  String(envValue("STRESS_SUBMIT_SOCKET_PATH", "")).trim() || null;

const rawClientIpSpread = String(
  envValue("STRESS_CLIENT_IP_SPREAD", ""),
).trim();

export const clientIpSpread =
  submitSocketPath !== null || rawClientIpSpread.length > 0
    ? Number(rawClientIpSpread)
    : null;

export const clientActiveMax =
  clientIpSpread === null
    ? null
    : Number(envValue("STRESS_CLIENT_ACTIVE_MAX", ""));

export const metricsEndpoint = envValue(
  "STRESS_METRICS_ENDPOINT",
  "http://127.0.0.1:9464/metrics",
);

export const corpusPath = envValue("STRESS_CORPUS_PATH", null);

export const corpusIndexPath =
  corpusPath === null ? null : defaultCorpusIndexPath(corpusPath);

export const corpusManifestPath =
  corpusPath === null ? null : defaultCorpusManifestPath(corpusPath);

export const corpusShape = envValue("STRESS_CORPUS_SHAPE", "mixed");

export const corpusSliceId = envValue("STRESS_CORPUS_SLICE_ID", null);

export const corpusReadAheadRows = Number.parseInt(
  envValue("STRESS_CORPUS_READAHEAD_ROWS", "50"),
  10,
);

export const requireNoOpCalibration =
  String(envValue("STRESS_REQUIRE_NOOP_CALIBRATION", "false"))
    .trim()
    .toLowerCase() === "true";

const noOpEndpointValue = String(envValue("STRESS_NOOP_ENDPOINT", "")).trim();

export const noOpEndpoint =
  noOpEndpointValue.length === 0 ? null : noOpEndpointValue;

export const calibrationHeadroomMultiplier = parsePositiveFloatSetting(
  "STRESS_CALIBRATION_HEADROOM_MULTIPLIER",
  "2",
);

export const calibrationDurationSec = parsePositiveFloatSetting(
  "STRESS_CALIBRATION_DURATION_SEC",
  "5",
);

export const nodeSaturationMinRatio = parsePositiveFloatSetting(
  "STRESS_NODE_SATURATION_MIN_RATIO",
  "1.2",
);

export const chainLength = Number.parseInt(
  envValue("STRESS_CHAIN_LENGTH", "500"),
  10,
);

const maxChainsSetting = parsePositiveIntegerSetting(
  "STRESS_MAX_CHAINS",
  "8",
  "auto",
);

export let maxChains = maxChainsSetting.sentinel
  ? null
  : maxChainsSetting.value;

export const utxosPerWallet = Number.parseInt(
  envValue("STRESS_UTXOS_PER_WALLET", "3"),
  10,
);

export const minLovelace = BigInt(envValue("STRESS_MIN_LOVELACE", "0"));

export const fanoutEnabled =
  String(envValue("STRESS_FANOUT_ENABLED", "true")).trim().toLowerCase() !==
  "false";

export const fanoutMaxOutputsPerTx = Number.parseInt(
  envValue("STRESS_FANOUT_MAX_OUTPUTS_PER_TX", "256"),
  10,
);

export const fanoutOutputLovelace =
  envValue("STRESS_FANOUT_OUTPUT_LOVELACE") === undefined
    ? null
    : BigInt(envValue("STRESS_FANOUT_OUTPUT_LOVELACE"));

export const fanoutStatusTimeoutMs = 30_000;

export const retry503 = Number.parseInt(envValue("STRESS_RETRY_503", "3"), 10);

export const measuredRetry503 = Number.parseInt(
  envValue("STRESS_MEASURED_RETRY_503", "0"),
  10,
);

export const retryDelayMs = 25;

export const metricsPollMs = 1_000;

const observeAfterSubmitSec = 15;

export const targetAcceptedTps = Number.parseFloat(
  envValue("STRESS_TARGET_ACCEPTED_TPS", "600"),
);

export const requireFreshChains =
  String(envValue("STRESS_REQUIRE_FRESH_CHAINS", "true"))
    .trim()
    .toLowerCase() !== "false";

export const txStatusRetries = 5;

export const txStatusRetryDelayMs = 50;

export const benchmarkMode = String(envValue("STRESS_MODE", "closed"))
  .trim()
  .toLowerCase();

export const scenarioClass = String(envValue("STRESS_SCENARIO_CLASS", "A"))
  .trim()
  .toUpperCase();

export const scenarioName = String(
  envValue("STRESS_SCENARIO_NAME", "custom"),
).trim();

const formalBenchmark =
  String(envValue("STRESS_FORMAL_BENCHMARK", "false")).trim().toLowerCase() ===
  "true";

const loadGeneratorPlacement = String(
  envValue("STRESS_LOAD_GENERATOR_PLACEMENT", "unspecified"),
).trim();

const loadGeneratorCohostedRaw = String(
  envValue("STRESS_LOADGEN_COHOSTED", "unspecified"),
)
  .trim()
  .toLowerCase();

const loadGeneratorCohosted =
  loadGeneratorCohostedRaw === "true"
    ? true
    : loadGeneratorCohostedRaw === "false"
      ? false
      : null;

const clockOffsetMsRaw = String(envValue("STRESS_CLOCK_OFFSET_MS", "")).trim();

const clockOffsetMs =
  clockOffsetMsRaw.length === 0 ? null : Number(clockOffsetMsRaw);

const observabilityProfile = String(
  envValue("STRESS_OBSERVABILITY_PROFILE", "unspecified"),
)
  .trim()
  .toLowerCase();

export const measuredSec = Number.parseFloat(
  envValue("STRESS_MEASURED_SEC", "30"),
);

export const warmupTxs = Number.parseInt(
  envValue("STRESS_WARMUP_TXS", "0"),
  10,
);

export const warmupSec = Number.parseFloat(envValue("STRESS_WARMUP_SEC", "0"));

export const cooldownSec = Number.parseFloat(
  envValue("STRESS_COOLDOWN_SEC", "3"),
);

export const drainTimeoutSec = parsePositiveFloatSetting(
  "STRESS_DRAIN_TIMEOUT_SEC",
  "60",
);

export const waitForCommit =
  String(envValue("STRESS_WAIT_FOR_COMMIT", "false")).trim().toLowerCase() ===
  "true";

export const waitForMerge =
  String(envValue("STRESS_WAIT_FOR_MERGE", "false")).trim().toLowerCase() ===
  "true";

export const statusSampleSize = Number.parseInt(
  envValue("STRESS_STATUS_SAMPLE_SIZE", "100"),
  10,
);

export const submitConcurrencySetting = parsePositiveIntegerSetting(
  "STRESS_SUBMIT_CONCURRENCY",
  "512",
  "from-calibration",
);

export let submitConcurrency = submitConcurrencySetting.value;

export const httpConnectionsSetting = parsePositiveIntegerSetting(
  "STRESS_HTTP_CONNECTIONS",
  "256",
  "from-calibration",
);

export let httpConnections = httpConnectionsSetting.value;

export const httpPipelining = Number.parseInt(
  envValue("STRESS_HTTP_PIPELINING", "1"),
  10,
);

export const httpTimeoutMs = 30_000;

export const openLoopRate = Number.parseFloat(
  envValue("STRESS_OPEN_LOOP_RATE_TPS", String(targetAcceptedTps)),
);

export const rampStartTps = Number.parseFloat(
  envValue("STRESS_RAMP_START_TPS", "100"),
);

export const rampStepTps = Number.parseFloat(
  envValue("STRESS_RAMP_STEP_TPS", "100"),
);

export const rampMaxTps = Number.parseFloat(
  envValue(
    "STRESS_RAMP_MAX_TPS",
    String(targetAcceptedTps > 0 ? targetAcceptedTps : 1000),
  ),
);

export const rampStageSec = Number.parseFloat(
  envValue("STRESS_RAMP_STAGE_SEC", "15"),
);

const rampMinAcceptedRatio = Number.parseFloat(
  envValue("STRESS_RAMP_MIN_ACCEPTED_RATIO", "0.99"),
);

export const offeredRateMinRatio = Number.parseFloat(
  envValue("STRESS_OFFERED_RATE_MIN_RATIO", "0.98"),
);

export const acceptedRateMinRatio = Number.parseFloat(
  envValue("STRESS_ACCEPTED_RATE_MIN_RATIO", "0.99"),
);

export const scheduleLagP95MaxMs = Number.parseFloat(
  envValue("STRESS_SCHEDULE_LAG_P95_MAX_MS", "100"),
);

export const scheduleLagP99MaxMs = Number.parseFloat(
  envValue("STRESS_SCHEDULE_LAG_P99_MAX_MS", "250"),
);

export const submitLatencyP99MaxMs = Number.parseFloat(
  envValue("STRESS_SUBMIT_LATENCY_P99_MAX_MS", "1000"),
);

export const missedStartMaxRatio = Number.parseFloat(
  envValue("STRESS_MISSED_START_MAX_RATIO", "0.001"),
);

export const backlogSlopeMaxPerSec = Number.parseFloat(
  envValue("STRESS_BACKLOG_SLOPE_MAX_PER_SEC", "0.1"),
);

export const candidateCleanTimeoutSec = 30;

export const requireIdleNode =
  String(envValue("STRESS_REQUIRE_IDLE_NODE", "true")).trim().toLowerCase() !==
  "false";

export const idleProbeSec = 2;

export const requireMetricPresence =
  String(envValue("STRESS_REQUIRE_METRIC_PRESENCE", "true"))
    .trim()
    .toLowerCase() !== "false";

export const findMaxBinaryIterations = Number.parseInt(
  envValue("STRESS_FIND_MAX_BINARY_ITERATIONS", "6"),
  10,
);

export const findMaxConfirmationSec = Number.parseFloat(
  envValue("STRESS_FIND_MAX_CONFIRMATION_SEC", String(measuredSec)),
);

export const findMaxRepeats = Number.parseInt(
  envValue("STRESS_FIND_MAX_REPEATS", "2"),
  10,
);

export const findMaxMaxCandidates = Number.parseInt(
  envValue("STRESS_FIND_MAX_MAX_CANDIDATES", "32"),
  10,
);

export const clientSelfCheckEnabled =
  String(envValue("STRESS_CLIENT_SELF_CHECK", "true")).trim().toLowerCase() !==
  "false";

export const clientSelfCheckRequired =
  String(envValue("STRESS_CLIENT_SELF_CHECK_REQUIRED", "false"))
    .trim()
    .toLowerCase() !== "false";

export const clientSelfCheckMultiplier = Number.parseFloat(
  envValue("STRESS_CLIENT_SELF_CHECK_MULTIPLIER", "2"),
);

export const clientSelfCheckMinRatio = Number.parseFloat(
  envValue("STRESS_CLIENT_SELF_CHECK_MIN_RATIO", "0.95"),
);

export const clientSelfCheckDurationSec = Number.parseFloat(
  envValue("STRESS_CLIENT_SELF_CHECK_DURATION_SEC", "2"),
);

export const reportPath =
  envValue("STRESS_REPORT_PATH") ??
  path.join(
    pkgRoot,
    "benchmark-results",
    `l2-throughput-${new Date().toISOString().replace(/[:.]/g, "-")}.json`,
  );

export const engineEventsPath =
  envValue("STRESS_ENGINE_EVENTS_PATH", null) ??
  path.join(path.dirname(reportPath), "engine-events.ndjson");

export const submitRecordsPath =
  envValue("STRESS_SUBMIT_RECORDS_PATH", null) ??
  path.join(path.dirname(reportPath), "submit-records.ndjson");

export const noOpCalibrationPath =
  envValue("STRESS_NOOP_CALIBRATION_PATH", null) ??
  path.join(path.dirname(reportPath), "noop-calibration.json");

export const pgStatStatementsEnabled =
  String(envValue("STRESS_PG_STAT_STATEMENTS", "false"))
    .trim()
    .toLowerCase() === "true";

export const profileMode =
  String(envValue("STRESS_PROFILE_MODE", "false")).trim().toLowerCase() ===
  "true";

export const pyroscopeEnabled =
  String(envValue("STRESS_PYROSCOPE", "false")).trim().toLowerCase() === "true";

if (!Number.isFinite(chainLength) || chainLength <= 0) {
  throw new Error("STRESS_CHAIN_LENGTH must be a positive integer");
}

if (maxChains !== null && (!Number.isFinite(maxChains) || maxChains <= 0)) {
  throw new Error("STRESS_MAX_CHAINS must be a positive integer");
}

if (!["fanout", "chain", "mixed"].includes(corpusShape)) {
  throw new Error("STRESS_CORPUS_SHAPE must be fanout, chain, or mixed");
}

if (!Number.isFinite(corpusReadAheadRows) || corpusReadAheadRows <= 0) {
  throw new Error("STRESS_CORPUS_READAHEAD_ROWS must be a positive integer");
}

if (!Number.isFinite(utxosPerWallet) || utxosPerWallet <= 0) {
  throw new Error("STRESS_UTXOS_PER_WALLET must be a positive integer");
}

if (!Number.isFinite(fanoutMaxOutputsPerTx) || fanoutMaxOutputsPerTx <= 1) {
  throw new Error(
    "STRESS_FANOUT_MAX_OUTPUTS_PER_TX must be an integer greater than 1",
  );
}

if (!["closed", "open", "ramp", "find-max"].includes(benchmarkMode)) {
  throw new Error("STRESS_MODE must be one of: closed, open, ramp, find-max");
}

if (!["A", "B"].includes(scenarioClass)) {
  throw new Error("STRESS_SCENARIO_CLASS must be A or B");
}

if (formalBenchmark) {
  if (
    !["separate-host", "separate-container", "measured-cgroup"].includes(
      loadGeneratorPlacement,
    )
  ) {
    throw new Error(
      "formal benchmark requires STRESS_LOAD_GENERATOR_PLACEMENT=separate-host, separate-container, or measured-cgroup",
    );
  }
  if (loadGeneratorCohosted === null) {
    throw new Error(
      "formal benchmark requires STRESS_LOADGEN_COHOSTED=true or false",
    );
  }
  if (
    (loadGeneratorPlacement === "separate-host" && loadGeneratorCohosted) ||
    (["separate-container", "measured-cgroup"].includes(
      loadGeneratorPlacement,
    ) &&
      !loadGeneratorCohosted)
  ) {
    throw new Error(
      "STRESS_LOADGEN_COHOSTED is inconsistent with STRESS_LOAD_GENERATOR_PLACEMENT",
    );
  }
  if (clockOffsetMs === null || !Number.isFinite(clockOffsetMs)) {
    throw new Error("formal benchmark requires finite STRESS_CLOCK_OFFSET_MS");
  }
  if (!["on", "off"].includes(observabilityProfile)) {
    throw new Error(
      "formal benchmark requires STRESS_OBSERVABILITY_PROFILE=on or off",
    );
  }
}

if (!Number.isFinite(measuredSec) || measuredSec <= 0) {
  throw new Error("STRESS_MEASURED_SEC must be a positive number");
}

if (!Number.isFinite(warmupTxs) || warmupTxs < 0) {
  throw new Error("STRESS_WARMUP_TXS must be a non-negative integer");
}

if (!Number.isFinite(warmupSec) || warmupSec < 0) {
  throw new Error("STRESS_WARMUP_SEC must be a non-negative number");
}

if (!Number.isFinite(cooldownSec) || cooldownSec < 0) {
  throw new Error("STRESS_COOLDOWN_SEC must be a non-negative number");
}

if (!Number.isFinite(statusSampleSize) || statusSampleSize < 0) {
  throw new Error("STRESS_STATUS_SAMPLE_SIZE must be a non-negative integer");
}

if (!Number.isFinite(submitConcurrency) || submitConcurrency <= 0) {
  throw new Error("STRESS_SUBMIT_CONCURRENCY must be a positive integer");
}

if (!Number.isFinite(httpConnections) || httpConnections <= 0) {
  throw new Error("STRESS_HTTP_CONNECTIONS must be a positive integer");
}

if (!Number.isFinite(httpPipelining) || httpPipelining <= 0) {
  throw new Error("STRESS_HTTP_PIPELINING must be a positive integer");
}

if (!Number.isFinite(measuredRetry503) || measuredRetry503 < 0) {
  throw new Error("STRESS_MEASURED_RETRY_503 must be a non-negative integer");
}

for (const [name, value] of [
  ["STRESS_OFFERED_RATE_MIN_RATIO", offeredRateMinRatio],
  ["STRESS_ACCEPTED_RATE_MIN_RATIO", acceptedRateMinRatio],
  ["STRESS_RAMP_MIN_ACCEPTED_RATIO", rampMinAcceptedRatio],
]) {
  if (!Number.isFinite(value) || value <= 0 || value > 1) {
    throw new Error(`${name} must be in the range (0, 1]`);
  }
}

for (const [name, value] of [
  ["STRESS_SCHEDULE_LAG_P95_MAX_MS", scheduleLagP95MaxMs],
  ["STRESS_SCHEDULE_LAG_P99_MAX_MS", scheduleLagP99MaxMs],
  ["STRESS_SUBMIT_LATENCY_P99_MAX_MS", submitLatencyP99MaxMs],
  ["STRESS_BACKLOG_SLOPE_MAX_PER_SEC", backlogSlopeMaxPerSec],
  ["STRESS_FIND_MAX_CONFIRMATION_SEC", findMaxConfirmationSec],
]) {
  if (!Number.isFinite(value) || value < 0) {
    throw new Error(`${name} must be a non-negative number`);
  }
}

if (!Number.isFinite(missedStartMaxRatio) || missedStartMaxRatio < 0) {
  throw new Error("STRESS_MISSED_START_MAX_RATIO must be non-negative");
}

for (const [name, value] of [
  ["STRESS_FIND_MAX_BINARY_ITERATIONS", findMaxBinaryIterations],
  ["STRESS_FIND_MAX_REPEATS", findMaxRepeats],
  ["STRESS_FIND_MAX_MAX_CANDIDATES", findMaxMaxCandidates],
]) {
  if (!Number.isFinite(value) || value < 1) {
    throw new Error(`${name} must be a positive integer`);
  }
}

/** Takes the chain count a corpus manifest declares when none was set. */
export const setMaxChains = (value) => {
  maxChains = value;
};

/** Takes the concurrency the calibration selected when none was set. */
export const setSubmitConcurrency = (value) => {
  submitConcurrency = value;
};

export const setHttpConnections = (value) => {
  httpConnections = value;
};

/** The settings as the report records them. */
export const settingsForReport = ({ usingCorpus, minFeeA, minFeeB }) => ({
  envPath,
  submitEndpoint,
  metricsEndpoint,
  benchmarkMode,
  workload: usingCorpus ? "prebuilt-corpus" : "valid-native-chain",
  chainLength,
  scenarioName,
  scenarioClass,
  formalBenchmark,
  loadGenerator: {
    placement: loadGeneratorPlacement,
    cohosted: loadGeneratorCohosted,
    clockOffsetMs,
  },
  observabilityProfile,
  maxChains: maxChains ?? "auto",
  maxChainsSetting: maxChainsSetting.raw,
  utxosPerWallet,
  minLovelace: minLovelace.toString(),
  corpus: {
    enabled: usingCorpus,
    path: corpusPath,
    indexPath: corpusIndexPath,
    manifestPath: corpusManifestPath,
    shape: corpusShape,
    sliceId: corpusSliceId,
    readAheadRows: corpusReadAheadRows,
  },
  calibration: {
    requireNoOpCalibration,
    noOpEndpoint,
    headroomMultiplier: calibrationHeadroomMultiplier,
    durationSec: calibrationDurationSec,
    noopCalibrationPath: noOpCalibrationPath,
  },
  nodeSaturationMinRatio,
  fanoutEnabled,
  fanoutMaxOutputsPerTx,
  fanoutOutputLovelace:
    fanoutOutputLovelace === null ? null : fanoutOutputLovelace.toString(),
  fanoutStatusTimeoutMs,
  retry503,
  measuredRetry503,
  retryDelayMs,
  metricsPollMs,
  observeAfterSubmitSec,
  targetAcceptedTps,
  requireFreshChains,
  measuredSec,
  warmupTxs,
  warmupSec,
  cooldownSec,
  drainTimeoutSec,
  waitForCommit,
  waitForMerge,
  statusSampleSize,
  submitConcurrency,
  httpConnections,
  httpPipelining,
  httpTimeoutMs,
  openLoopRate,
  rampStartTps,
  rampStepTps,
  rampMaxTps,
  rampStageSec,
  rampMinAcceptedRatio,
  offeredRateMinRatio,
  acceptedRateMinRatio,
  scheduleLagP95MaxMs,
  scheduleLagP99MaxMs,
  submitLatencyP99MaxMs,
  missedStartMaxRatio,
  backlogSlopeMaxPerSec,
  candidateCleanTimeoutSec,
  requireIdleNode,
  idleProbeSec,
  requireMetricPresence,
  findMaxBinaryIterations,
  findMaxConfirmationSec,
  findMaxRepeats,
  findMaxMaxCandidates,
  clientSelfCheckEnabled,
  clientSelfCheckRequired,
  clientSelfCheckMultiplier,
  clientSelfCheckMinRatio,
  clientSelfCheckDurationSec,
  profileMode,
  pyroscopeEnabled,
  pgStatStatementsEnabled,
  minFeeA: minFeeA.toString(),
  minFeeB: minFeeB.toString(),
  reportPath,
  engineEventsPath,
  submitRecordsPath,
});
