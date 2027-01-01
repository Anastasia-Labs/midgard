export const formatDuration = (ms) => {
  if (ms < 1000) return `${String(ms)}ms`;
  const totalSec = ms / 1000;
  if (totalSec < 60) return `${totalSec.toFixed(1)}s`;
  const mins = Math.floor(totalSec / 60);
  const secs = (totalSec % 60).toFixed(0).padStart(2, "0");
  return `${String(mins)}m${secs}s`;
};

const formatArgv = (argv) =>
  argv
    .map((part) => (/^[\w@%+=:,./-]+$/u.test(part) ? part : `'${part}'`))
    .join(" ");

export const formatPlanText = (plan) => {
  const r = plan.resources;
  const lines = [
    `verify-pr plan (mode=${plan.mode}, ram=${String(r.availableRamGb)} GiB, cpus=${String(r.cpus)})`,
    `  Verification budget: ${r.phase1BudgetGb} GiB (devnet ${r.devnetReserveGb} GiB/${r.devnetBuildWorkers}->${r.devnetRuntimeWorkers} CPUs, typecheck=${r.typecheckConcurrency}, lint=${r.lintConcurrency}), release-shards=${r.shards}`,
    ...(plan.devnetWorktreeDir
      ? [`  devnet worktree: ${plan.devnetWorktreeDir}`]
      : []),
    ...(plan.devnetRunDir ? [`  devnet run-dir: ${plan.devnetRunDir}`] : []),
  ];
  const addSection = (title, steps) => {
    if (!steps.length) return;
    lines.push(`\n${title}:`);
    for (const step of steps) {
      const cmd = step.argv ? formatArgv(step.argv) : step.kind;
      const suffix = step.optionalSkipReason
        ? ` [skip: ${step.optionalSkipReason}]`
        : "";
      const cost = step.workers
        ? ` [${step.workers === 1 ? "1 worker" : `up to ${step.workers} workers`}, ${step.ramGb} GiB]`
        : "";
      lines.push(`  - ${step.id}${cost}${suffix}: ${cmd}`);
    }
  };
  addSection("Preparation (sequential)", plan.phases.phase0);
  addSection(
    "Devnet (isolated worktree, overlapping)",
    plan.phases.phase1.track1,
  );
  if (plan.phases.phase1.track1Teardown) {
    lines.push(
      `  - teardown (guaranteed): ${formatArgv(plan.phases.phase1.track1Teardown.argv)}`,
    );
  }
  addSection("Static, Native & Plutarch Checks", plan.phases.phase1.track2);
  addSection(
    "Package Tests (CPU- & RAM-bounded queue)",
    plan.phases.phase1.track3,
  );
  addSection("Benchmarks (uncontended)", plan.phases.phase2);
  addSection(
    "Release (sharded 52-family live fault campaign)",
    plan.phases.phase3,
  );
  return `${lines.join("\n")}\n`;
};

const formatTable = (headers, rows) => {
  const widths = headers.map((header, col) =>
    Math.max(header.length, ...rows.map((row) => row[col].length)),
  );
  const fmt = (cols) =>
    cols
      .map((cell, i) => cell.padEnd(widths[i]))
      .join("  ")
      .trimEnd();
  return [
    fmt(headers),
    fmt(widths.map((w) => "-".repeat(w))),
    ...rows.map(fmt),
  ].join("\n");
};

const fmtInt = (value) => Math.round(value).toLocaleString("en-US");

const fmtLatencyValue = (value) => {
  if (value === null || value === undefined) return "-";
  if (value < 1) return value.toFixed(3);
  return value.toFixed(2);
};

const fmtThroughput = (throughput) => {
  if (!throughput) return "-";
  return `${fmtInt(throughput.value)} ${throughput.unit}`;
};

const fmtBenchDuration = (durationMs) => {
  if (durationMs === null || durationMs === undefined) return "-";
  if (durationMs < 10) return `${durationMs.toFixed(2)} ms`;
  return `${fmtInt(durationMs)} ms`;
};

const fmtLatencyTriple = (latencyMs) => {
  if (!latencyMs) return "-";
  const { p50, p95, p99 } = latencyMs;
  if (p50 === null && p95 === null && p99 === null) return "-";
  return `${fmtLatencyValue(p50)} / ${fmtLatencyValue(p95)} / ${fmtLatencyValue(p99)}`;
};

const fmtBenchMemory = (memory) => {
  if (!memory) return "-";
  const { rssMiB, hwmMiB } = memory;
  if (rssMiB === null && hwmMiB === null) return "-";
  const rss = rssMiB === null ? "-" : fmtInt(rssMiB);
  const hwm = hwmMiB === null ? "-" : fmtInt(hwmMiB);
  return `${rss} / ${hwm}`;
};

const fmtBenchTarget = (record) => {
  const { target } = record;
  if (!target) return "-";
  const unit =
    target.unit ??
    (target.metric === "durationMs" ||
    target.metric.includes("p99") ||
    target.metric.includes("p95") ||
    target.metric.includes("p50")
      ? "ms"
      : target.metric === "throughput"
        ? (record.throughput?.unit ?? "ops/s")
        : "");
  const formattedValue =
    target.value >= 1000 ? fmtInt(target.value) : String(target.value);
  const metricPrefix =
    target.metric === "durationMs" || target.metric === "throughput"
      ? ""
      : `${target.metric.replace(/^latencyMs\./u, "")} `;
  return `${metricPrefix}${target.operator}${formattedValue}${unit ? ` ${unit}` : ""}`;
};

const fmtBenchStatus = (status) => {
  if (status === "passed") return "PASS";
  if (status === "failed") return "FAIL";
  return "INFO";
};

export const formatBenchScorecard = (benchmarks) => {
  if (!Array.isArray(benchmarks) || benchmarks.length === 0) return "";
  const headers = [
    "Workload",
    "Throughput",
    "Duration",
    "p50/p95/p99 ms",
    "RSS/HWM MiB",
    "Target",
    "Result",
  ];
  const rows = benchmarks.map((b) => [
    `${b.suite}/${b.workload}`,
    fmtThroughput(b.throughput),
    fmtBenchDuration(b.durationMs),
    fmtLatencyTriple(b.latencyMs),
    fmtBenchMemory(b.memory),
    fmtBenchTarget(b),
    fmtBenchStatus(b.status),
  ]);
  return ["", "Benchmark Scorecard", formatTable(headers, rows), ""].join("\n");
};

export const formatSummaryTable = (results, { totalDurationMs, memory }) => {
  const rows = results.map((r) => [
    r.track,
    r.id,
    r.status.toUpperCase(),
    formatDuration(r.durationMs),
    typeof r.peakRssMiB === "number" && r.peakRssMiB > 0
      ? `${r.peakRssMiB.toFixed(0)} MiB`
      : "-",
    r.status === "failed" ? (r.logPath ?? r.note ?? "") : (r.note ?? ""),
  ]);
  const headers = [
    "Track",
    "Step",
    "Status",
    "Duration",
    "Peak RSS",
    "Detail / Log",
  ];
  const passed = results.filter((r) => r.status === "passed").length;
  const failed = results.filter((r) => r.status === "failed").length;
  const skipped = results.filter((r) => r.status === "skipped").length;
  const hostLine =
    memory.hostMinAvailGiB === undefined
      ? ""
      : `, host peak used=${String(memory.hostPeakUsedGiB)} GiB, min avail=${String(memory.hostMinAvailGiB)} GiB`;
  return [
    "",
    formatTable(headers, rows),
    "",
    `verify-pr ${failed === 0 ? "PASSED" : "FAILED"}: ${String(passed)} passed, ${String(failed)} failed, ${String(skipped)} skipped in ${formatDuration(totalDurationMs)} (peak tree RSS=${String(memory.overallPeakRssMiB)} MiB${hostLine})`,
    "",
  ].join("\n");
};
