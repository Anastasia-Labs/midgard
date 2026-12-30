#!/usr/bin/env node

// RAM- and CPU-bounded local pre-PR verification orchestrator and fast
// benchmark runner (`make verify-pr`, `make verify-quick`, `make verify-release`,
// `make bench-fast`).
//
// Exit codes: 0 passed, 1 step failed, 2 CLI usage error, 130/143 signal abort.

import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import {
  formatBenchScorecard,
  formatPlanText,
  formatSummaryTable,
} from "./verify-pr/format.mjs";
import { buildPlan, JSON_SCHEMA, parseArgs, USAGE } from "./verify-pr/plan.mjs";
import { runVerifyPr } from "./verify-pr/runner.mjs";

export {
  BENCH_RECORD_PREFIX,
  buildBenchSteps,
  parseBenchRecords,
  verifyBenchStepRecords,
} from "./verify-pr/benchmarks.mjs";
export {
  formatBenchScorecard,
  formatDuration,
  formatPlanText,
  formatSummaryTable,
} from "./verify-pr/format.mjs";
export { sampleProcMemory } from "./verify-pr/memory.mjs";
export {
  buildDevnetDownStep,
  buildPlan,
  computeResourcePlan,
  DEFAULT_FAMILIES,
  FORBIDDEN_POSTGRES_PORTS,
  JSON_SCHEMA,
  MODES,
  NATIVE_PACKAGES,
  parseArgs,
  TEST_POSTGRES_PORT,
  USAGE,
  UsageError,
  validateOfflinePostgresEnv,
} from "./verify-pr/plan.mjs";
export { runVerifyPr } from "./verify-pr/runner.mjs";
export {
  canonicalPath,
  cleanGitEnv,
  isExcludedWorktreeSyncPath,
  parseGitStatusPorcelainZ,
  removeRunDirWithDockerFallback,
  resolveDevnetRunDir,
  resolveDevnetWorktreeDir,
  syncDevnetWorktree,
} from "./verify-pr/worktree.mjs";

export const main = async (
  argv,
  {
    root = resolve(dirname(fileURLToPath(import.meta.url)), ".."),
    env = process.env,
    stdout = (text) => process.stdout.write(text),
    stderr = (text) => process.stderr.write(text),
    availableRamGb,
    cpus,
    hasCabal,
    runCommand,
    checkPostgres,
    ensureBlueprintFn,
    checkNativeFn,
    syncDevnetWorktreeFn,
    withWorktreeLeaseFn,
  } = {},
) => {
  let options;
  let plan;
  try {
    options = parseArgs(argv);
    if (options.help) {
      stdout(`${USAGE}\n`);
      return 0;
    }
    plan = buildPlan(options, {
      root,
      ...(availableRamGb === undefined ? {} : { availableRamGb }),
      ...(cpus === undefined ? {} : { cpus }),
      ...(hasCabal === undefined ? {} : { hasCabal }),
    });
  } catch (error) {
    stderr(`${error.message}\n${USAGE}\n`);
    return 2;
  }
  const say = options.json ? stderr : stdout;
  if (options.dryRun) {
    stdout(
      options.json
        ? `${JSON.stringify({ schema: JSON_SCHEMA, dryRun: true, plan }, null, 2)}\n`
        : formatPlanText(plan),
    );
    return 0;
  }

  const controller = new AbortController();
  let receivedSignal = null;
  const onSignal = (sig) => {
    receivedSignal = sig;
    say(
      `\nverify-pr: received ${sig}, aborting running steps and tearing down devnet...\n`,
    );
    controller.abort();
  };
  process.on("SIGINT", onSignal);
  process.on("SIGTERM", onSignal);
  try {
    say(formatPlanText(plan));
    const outcome = await runVerifyPr(plan, {
      root,
      env,
      say,
      signal: controller.signal,
      echoBench: options.benchOnly && !options.json,
      ...(runCommand ? { runCommand } : {}),
      ...(checkPostgres ? { checkPostgres } : {}),
      ...(ensureBlueprintFn ? { ensureBlueprintFn } : {}),
      ...(checkNativeFn ? { checkNativeFn } : {}),
      ...(syncDevnetWorktreeFn ? { syncDevnetWorktreeFn } : {}),
      ...(withWorktreeLeaseFn ? { withWorktreeLeaseFn } : {}),
    });
    const exitCode =
      receivedSignal === "SIGINT"
        ? 130
        : receivedSignal === "SIGTERM"
          ? 143
          : outcome.exitCode;
    const scorecard = formatBenchScorecard(outcome.benchmarks);
    if (scorecard) say(scorecard);
    say(formatSummaryTable(outcome.results, outcome));
    if (options.json) {
      stdout(
        `${JSON.stringify(
          {
            schema: JSON_SCHEMA,
            dryRun: false,
            plan,
            results: outcome.results,
            benchmarks: outcome.benchmarks,
            totalDurationMs: outcome.totalDurationMs,
            memory: outcome.memory,
            exitCode,
          },
          null,
          2,
        )}\n`,
      );
    }
    return exitCode;
  } finally {
    process.off("SIGINT", onSignal);
    process.off("SIGTERM", onSignal);
  }
};

const isMain =
  process.argv[1] !== undefined &&
  resolve(process.argv[1]) === fileURLToPath(import.meta.url);

if (isMain) {
  process.exitCode = await main(process.argv.slice(2));
}
