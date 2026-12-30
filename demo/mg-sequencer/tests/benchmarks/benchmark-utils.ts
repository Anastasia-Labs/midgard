import { execSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { performance } from "node:perf_hooks";

export type BenchmarkMeta = {
  readonly generatedAtIso: string;
  readonly benchmarkVersion: string;
  readonly hostname: string;
  readonly cpuModel: string;
  readonly cpuCount: number;
  readonly platform: string;
  readonly nodeVersion: string;
  readonly gitCommit: string;
};

export type OperationStats = {
  readonly name: string;
  readonly runs: number;
  readonly minMs: number;
  readonly p50Ms: number;
  readonly p95Ms: number;
  readonly p99Ms: number;
  readonly rssMiB: number;
  readonly maxRssMiB: number;
  readonly maxMs: number;
  readonly meanMs: number;
  readonly throughputPerSec: number;
};

export type StatSummary = {
  readonly min: number;
  readonly p50: number;
  readonly p95: number;
  readonly p99: number;
  readonly max: number;
  readonly mean: number;
};

export type BenchmarkRunOptions = {
  readonly warmupRuns: number;
  readonly measuredRuns: number;
};

export const getGitCommit = (): string => {
  try {
    return execSync("git rev-parse --short HEAD", {
      stdio: ["ignore", "pipe", "ignore"],
    })
      .toString("utf8")
      .trim();
  } catch {
    return "unknown";
  }
};

export const buildBenchmarkMeta = (
  benchmarkVersion: string,
): BenchmarkMeta => ({
  generatedAtIso: new Date().toISOString(),
  benchmarkVersion,
  hostname: os.hostname(),
  cpuModel: os.cpus()[0]?.model ?? "unknown",
  cpuCount: os.cpus().length,
  platform: `${os.platform()} ${os.release()}`,
  nodeVersion: process.version,
  gitCommit: getGitCommit(),
});

const sortedQuantile = (sorted: readonly number[], q: number): number => {
  if (sorted.length === 0) {
    throw new Error("quantile requires at least one value");
  }
  const position = (sorted.length - 1) * q;
  const left = Math.floor(position);
  const right = Math.ceil(position);
  if (left === right) {
    return sorted[left];
  }
  const weight = position - left;
  return sorted[left] + weight * (sorted[right] - sorted[left]);
};

export const quantile = (values: readonly number[], q: number): number =>
  sortedQuantile(
    [...values].sort((a, b) => a - b),
    q,
  );

export const summarizeStats = (values: readonly number[]): StatSummary => {
  const sorted = [...values].sort((a, b) => a - b);
  return {
    min: sorted[0]!,
    p50: sortedQuantile(sorted, 0.5),
    p95: sortedQuantile(sorted, 0.95),
    p99: sortedQuantile(sorted, 0.99),
    max: sorted[sorted.length - 1]!,
    mean: values.reduce((sum, value) => sum + value, 0) / values.length,
  };
};

export const summarizeOperation = (
  name: string,
  runTimesMs: readonly number[],
  txCount: number,
): OperationStats => {
  const summary = summarizeStats(runTimesMs);
  return {
    name,
    runs: runTimesMs.length,
    minMs: summary.min,
    p50Ms: summary.p50,
    p95Ms: summary.p95,
    p99Ms: summary.p99,
    rssMiB: process.memoryUsage.rss() / 1024 ** 2,
    maxRssMiB: process.resourceUsage().maxRSS / 1024,
    maxMs: summary.max,
    meanMs: summary.mean,
    throughputPerSec: txCount / (summary.mean / 1000),
  };
};

export const benchmarkOperation = async <T>(
  name: string,
  run: () => T | Promise<T>,
  txCount: number,
  { warmupRuns, measuredRuns }: BenchmarkRunOptions,
  verify?: (result: T) => void,
): Promise<OperationStats> => {
  for (let i = 0; i < warmupRuns; i++) {
    const result = await run();
    verify?.(result);
  }

  const runTimesMs: number[] = [];
  for (let i = 0; i < measuredRuns; i++) {
    const start = performance.now();
    const result = await run();
    runTimesMs.push(performance.now() - start);
    verify?.(result);
  }

  return summarizeOperation(name, runTimesMs, txCount);
};

export const writeBenchmarkJson = (
  outputPath: string,
  report: unknown,
  options: { readonly trailingNewline?: boolean } = {},
): void => {
  if (process.env.BENCH_NO_WRITE === "1") return;
  fs.mkdirSync(path.dirname(outputPath), { recursive: true });
  const json = JSON.stringify(report, null, 2);
  fs.writeFileSync(
    outputPath,
    options.trailingNewline === true ? `${json}\n` : json,
  );
};

export const formatMs = (value: number): string => `${value.toFixed(2)} ms`;

export const formatTps = (value: number): string => `${value.toFixed(2)} tx/s`;

export const printOperationTable = (
  operations: readonly OperationStats[],
): void => {
  console.table(
    operations.map((op) => ({
      operation: op.name,
      runs: op.runs,
      p50: formatMs(op.p50Ms),
      p95: formatMs(op.p95Ms),
      p99: formatMs(op.p99Ms),
      rssMiB: op.rssMiB.toFixed(1),
      maxRssMiB: op.maxRssMiB.toFixed(1),
      mean: formatMs(op.meanMs),
      throughput: formatTps(op.throughputPerSec),
    })),
  );
};

export const emitSequencerBenchmark = (
  stats: OperationStats,
  operations: number,
  target:
    | { metric: "throughput"; operator: ">="; value: number }
    | { metric: "latencyMs.p50"; operator: "<"; value: number }
    | null,
): void => {
  const passed =
    target === null ||
    (target.metric === "throughput"
      ? stats.throughputPerSec >= target.value
      : stats.p50Ms < target.value);
  const record = {
    suite: "sequencer-fast",
    workload: stats.name,
    operations,
    samples: stats.runs,
    durationMs: (operations * 1000) / stats.throughputPerSec,
    throughput: { value: stats.throughputPerSec, unit: "tx/s" },
    latencyMs: { p50: stats.p50Ms, p95: stats.p95Ms, p99: stats.p99Ms },
    memory: { scope: "process", rssMiB: stats.rssMiB, hwmMiB: stats.maxRssMiB },
    target,
    status: target === null ? "info" : passed ? "passed" : "failed",
  };
  console.log(`VERIFY_PR_BENCH ${JSON.stringify(record)}`);
};
