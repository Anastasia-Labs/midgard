export const BENCH_RECORD_PREFIX = "VERIFY_PR_BENCH ";

const VALID_STATUSES = new Set(["passed", "failed", "info"]);
// eslint-disable-next-line no-control-regex
const ANSI_ESCAPE = /\x1b\[[0-9;]*[A-Za-z]/gu;

const pnpmStep = (args) => ["node", "scripts/pnpm.mjs", ...args];

const makeBenchStep = (id, argv, extra = {}) => ({
  id,
  phase: "phase2",
  track: "bench",
  argv,
  cwd: ".",
  env: {},
  captureBench: true,
  minBenchRecords: 1,
  ...extra,
});

/**
 * Uncontended fast performance benchmarks run after Phase 1 drains.
 * Each passing benchmark step must emit at least one structured
 * `VERIFY_PR_BENCH <json>` record so silent zero-test exits fail closed.
 */
export const buildBenchSteps = () => [
  makeBenchStep(
    "bench:native-validation",
    pnpmStep([
      "--dir",
      "demo/midgard-validation",
      "exec",
      "vitest",
      "run",
      "--config",
      "vitest.bench.config.ts",
      "bench/native-validation.bench.test.ts",
    ]),
  ),
  makeBenchStep(
    "bench:mg-node-projection",
    pnpmStep([
      "--dir",
      "demo/mg-node",
      "exec",
      "vitest",
      "run",
      "--config",
      "vitest.bench.config.ts",
      "bench/projection-100k-benchmark.bench.ts",
    ]),
  ),
  makeBenchStep("bench:mpf-1m", [
    "cargo",
    "test",
    "--release",
    "--locked",
    "--manifest-path",
    "demo/midgard-mpf-native/native/Cargo.toml",
    "--test",
    "perf_1m",
    "--",
    "--ignored",
    "--nocapture",
  ]),
  makeBenchStep(
    "bench:sequencer-fast",
    pnpmStep([
      "--dir",
      "demo/mg-sequencer",
      "exec",
      "vitest",
      "run",
      "--config",
      "vitest.bench.config.ts",
      "tests/benchmarks/submit-check-cost.bench.ts",
      "tests/benchmarks/midgard-tx-codec.bench.ts",
      "tests/benchmarks/native-phase-a.bench.ts",
      "--disableConsoleIntercept",
    ]),
    {
      env: {
        NODE_ENV: "emulator",
        BENCH_QUICK: "1",
        BENCH_NO_WRITE: "1",
        SUBMIT_CHECK_BENCH_TXS: "128",
        SUBMIT_CHECK_BENCH_ROUNDS: "10",
        SUBMIT_CHECK_BENCH_VARIANT: "check",
      },
      unsetEnv: ["SUBMIT_CHECK_BENCH_SHAPE"],
    },
  ),
];

const finiteOrNull = (value, label) => {
  if (value === undefined || value === null) return null;
  if (typeof value !== "number" || !Number.isFinite(value)) {
    throw new Error(`${label} must be a finite number or null`);
  }
  return value;
};

const normalizeBenchRecord = (raw, { stepId, treePeakRssMiB = null } = {}) => {
  if (!raw || typeof raw !== "object" || Array.isArray(raw)) {
    throw new Error("benchmark record must be a JSON object");
  }
  if (typeof raw.suite !== "string" || raw.suite.trim() === "") {
    throw new Error("benchmark record missing non-empty string 'suite'");
  }
  if (typeof raw.workload !== "string" || raw.workload.trim() === "") {
    throw new Error("benchmark record missing non-empty string 'workload'");
  }
  if (!VALID_STATUSES.has(raw.status)) {
    throw new Error(
      `benchmark record status must be passed|failed|info, got ${JSON.stringify(raw.status)}`,
    );
  }

  let throughput = null;
  if (raw.throughput !== undefined && raw.throughput !== null) {
    if (
      typeof raw.throughput !== "object" ||
      typeof raw.throughput.value !== "number" ||
      !Number.isFinite(raw.throughput.value) ||
      typeof raw.throughput.unit !== "string" ||
      raw.throughput.unit.trim() === ""
    ) {
      throw new Error(
        "throughput must be null or { value: number, unit: string }",
      );
    }
    throughput = {
      value: raw.throughput.value,
      unit: raw.throughput.unit.trim(),
    };
  }

  const rawLat = raw.latencyMs ?? {};
  if (typeof rawLat !== "object" || rawLat === null || Array.isArray(rawLat)) {
    throw new Error("latencyMs must be an object");
  }
  const latencyMs = {
    p50: finiteOrNull(rawLat.p50, "latencyMs.p50"),
    p95: finiteOrNull(rawLat.p95, "latencyMs.p95"),
    p99: finiteOrNull(rawLat.p99, "latencyMs.p99"),
  };

  const rawMem = raw.memory ?? {};
  if (typeof rawMem !== "object" || rawMem === null || Array.isArray(rawMem)) {
    throw new Error("memory must be an object");
  }
  const memScope =
    rawMem.scope === undefined || rawMem.scope === null
      ? null
      : typeof rawMem.scope === "string" && rawMem.scope.trim() !== ""
        ? rawMem.scope.trim()
        : (() => {
            throw new Error("memory.scope must be a non-empty string or null");
          })();
  const recordTreeRss = finiteOrNull(
    rawMem.treePeakRssMiB,
    "memory.treePeakRssMiB",
  );
  const memory = {
    scope: memScope,
    rssMiB: finiteOrNull(rawMem.rssMiB, "memory.rssMiB"),
    hwmMiB: finiteOrNull(rawMem.hwmMiB, "memory.hwmMiB"),
    treePeakRssMiB:
      recordTreeRss ??
      (typeof treePeakRssMiB === "number" && Number.isFinite(treePeakRssMiB)
        ? treePeakRssMiB
        : null),
  };

  let breakdownMs;
  if (raw.breakdownMs !== undefined && raw.breakdownMs !== null) {
    if (typeof raw.breakdownMs !== "object" || Array.isArray(raw.breakdownMs)) {
      throw new Error("breakdownMs must be an object of numeric timings");
    }
    breakdownMs = {};
    for (const [k, v] of Object.entries(raw.breakdownMs)) {
      if (typeof v !== "number" || !Number.isFinite(v)) {
        throw new Error(`breakdownMs.${k} must be a finite number`);
      }
      breakdownMs[k] = v;
    }
  }

  let target = null;
  if (raw.target !== undefined && raw.target !== null) {
    if (
      typeof raw.target !== "object" ||
      typeof raw.target.metric !== "string" ||
      raw.target.metric.trim() === "" ||
      typeof raw.target.operator !== "string" ||
      raw.target.operator.trim() === "" ||
      typeof raw.target.value !== "number" ||
      !Number.isFinite(raw.target.value)
    ) {
      throw new Error(
        "target must be null or { metric: string, operator: string, value: number }",
      );
    }
    target = {
      metric: raw.target.metric.trim(),
      operator: raw.target.operator.trim(),
      value: raw.target.value,
      ...(typeof raw.target.unit === "string" && raw.target.unit.trim() !== ""
        ? { unit: raw.target.unit.trim() }
        : {}),
    };
  }

  return {
    ...(stepId ? { stepId } : {}),
    suite: raw.suite.trim(),
    workload: raw.workload.trim(),
    operations: finiteOrNull(raw.operations, "operations"),
    samples: finiteOrNull(raw.samples, "samples"),
    durationMs: finiteOrNull(raw.durationMs, "durationMs"),
    throughput,
    latencyMs,
    memory,
    ...(breakdownMs ? { breakdownMs } : {}),
    target,
    status: raw.status,
  };
};

/**
 * Parses `VERIFY_PR_BENCH <json>` lines from benchmark output text or an array
 * of captured lines.
 */
export const parseBenchRecords = (
  input,
  { stepId, treePeakRssMiB = null } = {},
) => {
  const lines = Array.isArray(input)
    ? input
    : typeof input === "string"
      ? input.split(/\r?\n/u)
      : [];
  const records = [];
  const errors = [];
  for (const rawLine of lines) {
    const clean = rawLine.replace(ANSI_ESCAPE, "").trimStart();
    if (!clean.startsWith(BENCH_RECORD_PREFIX)) continue;
    const payload = clean.slice(BENCH_RECORD_PREFIX.length).trim();
    try {
      const parsed = JSON.parse(payload);
      records.push(normalizeBenchRecord(parsed, { stepId, treePeakRssMiB }));
    } catch (error) {
      errors.push(error instanceof Error ? error.message : String(error));
    }
  }
  return { records, errors };
};

/**
 * Verifies that a benchmark step emitted well-formed scorecard records and
 * prevents silent 0-test passes (e.g. `cargo test -- --ignored` matching 0 tests).
 */
export const verifyBenchStepRecords = (step, { records, errors, exitCode }) => {
  if (errors.length > 0) {
    return {
      ok: false,
      reason: `invalid VERIFY_PR_BENCH record(s): ${errors.join("; ")}`,
    };
  }
  const minRecords = step.minBenchRecords ?? 1;
  if (exitCode === 0 && records.length < minRecords) {
    return {
      ok: false,
      reason: `${step.id} exited 0 but emitted ${String(records.length)} VERIFY_PR_BENCH record(s) (expected at least ${String(minRecords)})`,
    };
  }
  if (
    exitCode === 0 &&
    Array.isArray(step.expectedSuites) &&
    step.expectedSuites.length > 0
  ) {
    const seen = new Set(records.map((r) => r.suite));
    const missing = step.expectedSuites.filter((suite) => !seen.has(suite));
    if (missing.length > 0) {
      return {
        ok: false,
        reason: `${step.id} missing expected benchmark suite(s): ${missing.join(", ")}`,
      };
    }
  }
  if (exitCode === 0 && records.some((r) => r.status === "failed")) {
    const failedWorkloads = records
      .filter((r) => r.status === "failed")
      .map((r) => `${r.suite}/${r.workload}`);
    return {
      ok: false,
      reason: `benchmark threshold failed: ${failedWorkloads.join(", ")}`,
    };
  }
  return { ok: true };
};
