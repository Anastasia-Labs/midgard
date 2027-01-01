// Lints the demo workspace one top-level entry at a time, running packages in
// parallel with bounded concurrency so each TypeScript program stays inside its
// own process heap without exhausting host RAM.
//
// Coverage is the same as `eslint .`: every non-ignored entry of demo/ is
// linted under the same config, and paths the config ignores are skipped
// without warnings, including entries whose files are all ignored.
//
// Usage: node scripts/lint-by-package.mjs [extra eslint args...]

import { spawn } from "node:child_process";
import { readdirSync } from "node:fs";
import { availableParallelism } from "node:os";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

import { readAvailableRamGb } from "../midgard-test-support/forks-pool.js";

const demo = join(dirname(fileURLToPath(import.meta.url)), "..");
const eslint = join(demo, "node_modules", "eslint", "bin", "eslint.js");
const skip = new Set([
  "node_modules",
  ".git",
  "nix",
  "patches",
  "schemes",
  "vendor",
]);

const lintConcurrency = () => {
  const raw = process.env.MIDGARD_LINT_CONCURRENCY?.trim();
  if (raw !== undefined && raw !== "") {
    const parsed = Number(raw);
    if (Number.isInteger(parsed) && parsed >= 1) return parsed;
  }
  const cpuBound = Math.min(
    6,
    Math.max(2, Math.floor(availableParallelism() / 4)),
  );
  const ramBound = Math.max(
    1,
    Math.floor(Math.max(0, readAvailableRamGb() - 4) / 4),
  );
  const isCi = process.env.CI === "true" || process.env.CI === "1";
  return isCi ? Math.min(2, ramBound) : Math.min(cpuBound, ramBound);
};

// Count each source tree once before sorting. Only the weight skips build
// products here; ESLint still owns the set of files checked in every group.
const ignoredDirectories = new Set([
  ...skip,
  "coverage",
  "dist",
  "logs",
  "target",
  ".probe-dist",
  ".tmp",
]);
const isSource = (name) => /\.[cm]?[jt]sx?$/u.test(name);
const sourceCount = (directory) => {
  let count = 0;
  for (const entry of readdirSync(directory, { withFileTypes: true })) {
    if (entry.isDirectory() && !ignoredDirectories.has(entry.name)) {
      count += sourceCount(join(directory, entry.name));
    } else if (entry.isFile() && isSource(entry.name)) {
      count += 1;
    }
  }
  return count;
};

const entries = readdirSync(demo, { withFileTypes: true })
  .filter((entry) => !skip.has(entry.name))
  .sort((a, b) => a.name.localeCompare(b.name, "en"));
const directories = entries
  .filter((entry) => entry.isDirectory())
  .map((entry) => entry.name);
const files = entries
  .filter((entry) => !entry.isDirectory())
  .map((entry) => entry.name);

const groups = [
  ...directories.map((name) => ({
    paths: [name],
    weight: sourceCount(join(demo, name)),
  })),
  ...(files.length > 0
    ? [{ paths: files, weight: files.filter(isSource).length }]
    : []),
].sort((a, b) => b.weight - a.weight);

const extraArgs = process.argv.slice(2);

const runGroup = (group) =>
  new Promise((resolve, reject) => {
    const label = group.length === 1 ? group[0] : "workspace root files";
    const started = performance.now();
    const child = spawn(
      process.execPath,
      [
        "--max-old-space-size=6144",
        eslint,
        "--no-warn-ignored",
        // A directory with nothing to lint (patches, schemes) is not an error.
        "--no-error-on-unmatched-pattern",
        "--max-warnings=0",
        ...extraArgs,
        ...group,
      ],
      { cwd: demo, stdio: ["ignore", "pipe", "pipe"] },
    );
    const stdout = [];
    const stderr = [];
    child.stdout.on("data", (chunk) => stdout.push(chunk));
    child.stderr.on("data", (chunk) => stderr.push(chunk));
    child.once("error", reject);
    child.once("close", (code, signal) => {
      const seconds = ((performance.now() - started) / 1000).toFixed(2);
      process.stdout.write(`==> eslint ${label} (${seconds}s)\n`);
      if (stdout.length > 0) process.stdout.write(Buffer.concat(stdout));
      if (stderr.length > 0) process.stderr.write(Buffer.concat(stderr));
      resolve(code === 0 && signal === null);
    });
  });

const concurrency = Math.min(lintConcurrency(), Math.max(1, groups.length));
let nextIndex = 0;
let failed = false;

const worker = async () => {
  while (nextIndex < groups.length) {
    const group = groups[nextIndex];
    nextIndex += 1;
    const ok = await runGroup(group.paths);
    if (!ok) failed = true;
  }
};

await Promise.all(Array.from({ length: concurrency }, () => worker()));
process.exitCode = failed ? 1 : 0;
