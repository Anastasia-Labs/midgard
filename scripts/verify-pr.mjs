#!/usr/bin/env node

// RAM-bounded local pre-PR verification orchestrator and fast perf regression
// gate (`make verify-pr`, `make verify-quick`, `make verify-release`,
// `make bench-fast`).
//
// Phases:
//   Phase 0 — Sequential warm prep (Postgres, blueprint, native binaries, TS build)
//   Phase 1 — Overlapping Track 1 (live devnet in an isolated cached detached
//             worktree so `local-devnet-testing` never collides with the
//             caller's `preprod-testing` checkout), Track 2 (native/static/Plutarch),
//             and Track 3 (TS suites admitted by RAM and worker count)
//   Phase 2 — Uncontended fast perf suite (3 hard TPS/latency regression gates +
//             sequencer codec/admission timing; runs ONLY after Phase 1)
//   Phase 3 — Release-only sharded 52-family live fault-proof campaign (isolated
//             devnet worktree)
//
// Exit codes: 0 passed, 1 step failed, 2 CLI usage error, 130/143 signal abort.

import { spawn, spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import {
  chmodSync,
  createWriteStream,
  existsSync,
  mkdirSync,
  readdirSync,
  readFileSync,
  realpathSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { connect } from "node:net";
import { availableParallelism, homedir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { readAvailableRamGb } from "../demo/midgard-test-support/forks-pool.js";
import { blueprintSourceFiles } from "../demo/scripts/lib/blueprint-stamp.mjs";

export const JSON_SCHEMA = "midgard-verify-pr/v1";
export const MODES = ["pre-pr", "quick", "release"];
export const DEFAULT_FAMILIES = "invalidSignature";
export const TEST_POSTGRES_PORT = "5433";
export const FORBIDDEN_POSTGRES_PORTS = new Set(["55433"]);

export const NATIVE_PACKAGES = [
  "@al-ft/midgard-mpf-native",
  "@al-ft/midgard-validation",
  "@al-ft/l1-node-transport",
];

const CHALLENGER_FORK_GB = 2.5;

// Longest suites first. Each row budgets the largest pool in that suite:
// package, worker ceiling, peak GiB per worker. The shared and isolated
// challenger projects run in separate groups, so charge the isolated peak.
const TRACK3_PACKAGES = [
  ["@al-ft/midgard-fault-proofs", 8, 1.5],
  ["@al-ft/midgard-validation", 8, 2.25],
  ["@al-ft/midgard-l1-follower", 4, 1.25],
  ["midgard-node-tools", 4, 1.5],
  ["mg-sequencer", 8, 1.5],
  ["mg-challenger", 8, CHALLENGER_FORK_GB],
  ["da-committee-node"],
  ["@al-ft/midgard-sdk"],
  ["@al-ft/midgard-core"],
  ["@al-ft/mg-node"],
  ["@al-ft/midgard-replica"],
  ["@al-ft/lucid-midgard"],
  ["@al-ft/midgard-da"],
  ["@al-ft/midgard-mpf-native"],
  ["@al-ft/l1-node-transport"],
  ["@al-ft/midgard-user-cli"],
  ["@al-ft/midgard-app"],
  ["@al-ft/midgard-test-support", 1],
];

const FAST_PREFLIGHT_IDS = [
  "registry-paths",
  "toolchain-pins",
  "nix-hashes",
  "workflow-lint",
  "agent-skills",
  "agent-doc-links",
  "contributor-build-guards",
];

const MAX_CARDANO_SOCKET_BYTES = 100;
const CARDANO_SOCKET_SUFFIX = "cardano/ipc/node.socket";
const DEVNET_STACK_SCRIPT = "demo/midgard-node-tools/dist/devnet-stack.js";
const WORKTREE_SYNC_MANIFEST = ".verify-pr-sync.json";

const EXCLUDED_SYNC_SEGMENTS = new Set([
  "node_modules",
  "dist",
  "target",
  "dist-newstyle",
  "vendor",
  "coverage",
  "logs",
  "artifacts",
  "deploymentInfo",
  ".tmp",
  ".probe-dist",
]);

const LOCAL_DEVNET_GENERATED = new Set([
  "demo/midgard-core/src/generated-deployment-profiles.ts",
  "onchain/plutarch/src/Midgard/Env/Profiles.hs",
]);

export const USAGE = `usage: node scripts/verify-pr.mjs [options]
  --mode pre-pr|quick|release   Verification profile (default: pre-pr)
  --bench-only                  Run only the uncontended fast perf suite
  --skip-devnet                 Skip live devnet track (and release sharded campaign)
  --skip-bench                  Skip Phase 2 fast perf suite
  --skip-plutarch               Skip Plutarch cabal test midgard-tests
  --families <csv>              Spot-check fault families (default: ${DEFAULT_FAMILIES})
  --shards <N>                  Shard count for release 52-family campaign
  --memory-budget-gb <N>        Override detected available RAM budget (GiB)
  --devnet-worktree <path>      Override cached detached git worktree for live devnet
  --dry-run, --list             Print the execution plan without running commands
  --json                        Emit machine-readable JSON on stdout (logs to stderr)
  -h, --help                    Show this help message`;

export class UsageError extends Error {}

const clamp = (min, max, value) => Math.max(min, Math.min(max, value));

const parsePositiveInt = (flag, raw) => {
  const value = Number(raw);
  if (!Number.isInteger(value) || value < 1) {
    throw new UsageError(`${flag} must be a positive integer, got '${raw}'`);
  }
  return value;
};

const parsePositiveNumber = (flag, raw) => {
  const value = Number(raw);
  if (!Number.isFinite(value) || value <= 0) {
    throw new UsageError(`${flag} must be a positive number, got '${raw}'`);
  }
  return value;
};

const parseBoolSwitch = (flag, eq, token) => {
  if (eq === -1) return true;
  const raw = token.slice(eq + 1);
  if (raw === "true" || raw === "1") return true;
  if (raw === "false" || raw === "0") return false;
  throw new UsageError(`${flag} expects true|false, got '${raw}'`);
};

const makeStep = (id, phase, track, argv, extra = {}) => ({
  id,
  phase,
  track,
  argv,
  cwd: ".",
  env: {},
  ...extra,
});

const pnpmStep = (args) => ["node", "scripts/pnpm.mjs", ...args];

export const parseArgs = (argv) => {
  const options = {
    mode: "pre-pr",
    benchOnly: false,
    skipDevnet: false,
    skipBench: false,
    skipPlutarch: false,
    families: DEFAULT_FAMILIES,
    shards: undefined,
    memoryBudgetGb: undefined,
    devnetWorktree: undefined,
    dryRun: false,
    json: false,
    help: false,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const token = argv[i];
    const eq = token.indexOf("=");
    const flag = eq === -1 ? token : token.slice(0, eq);
    const takeValue = () => {
      const value = eq === -1 ? argv[++i] : token.slice(eq + 1);
      if (
        value === undefined ||
        value === "" ||
        (eq === -1 && value.startsWith("--"))
      ) {
        throw new UsageError(`${flag} requires a value`);
      }
      return value;
    };
    switch (flag) {
      case "--mode": {
        const mode = takeValue();
        if (!MODES.includes(mode)) {
          throw new UsageError(
            `--mode must be one of ${MODES.join("|")}, got '${mode}'`,
          );
        }
        options.mode = mode;
        break;
      }
      case "--bench-only":
        options.benchOnly = parseBoolSwitch(flag, eq, token);
        break;
      case "--skip-devnet":
        options.skipDevnet = parseBoolSwitch(flag, eq, token);
        break;
      case "--skip-bench":
        options.skipBench = parseBoolSwitch(flag, eq, token);
        break;
      case "--skip-plutarch":
        options.skipPlutarch = parseBoolSwitch(flag, eq, token);
        break;
      case "--families": {
        const families = takeValue()
          .split(",")
          .map((item) => item.trim())
          .filter(Boolean);
        if (families.length === 0) {
          throw new UsageError(
            "--families must contain at least one family name",
          );
        }
        options.families = families.join(",");
        break;
      }
      case "--shards":
        options.shards = parsePositiveInt("--shards", takeValue());
        break;
      case "--memory-budget-gb":
        options.memoryBudgetGb = parsePositiveNumber(
          "--memory-budget-gb",
          takeValue(),
        );
        break;
      case "--devnet-worktree":
        options.devnetWorktree = takeValue();
        break;
      case "--dry-run":
      case "--list":
        options.dryRun = parseBoolSwitch(flag, eq, token);
        break;
      case "--json":
        options.json = parseBoolSwitch(flag, eq, token);
        break;
      case "-h":
      case "--help":
        options.help = parseBoolSwitch(flag, eq, token);
        break;
      default:
        throw new UsageError(`unknown option '${token}'`);
    }
  }
  if (options.benchOnly && options.skipBench) {
    throw new UsageError("--bench-only and --skip-bench cannot be combined");
  }
  return options;
};

export const computeResourcePlan = ({
  availableRamGb = readAvailableRamGb(),
  cpus = availableParallelism(),
  devnetEnabled = true,
  requestedShards,
} = {}) => {
  const ramGb = Math.max(1, availableRamGb);
  const hostCpus = Math.max(1, cpus);
  const devnetReserveGb = devnetEnabled ? 6 : 0;
  const osReserveGb = 6;
  // Keep room for at least a single isolated worker. Charge devnet and
  // static checks only while they run, returning their RAM to the TS queue.
  const phase1BudgetGb = Math.max(
    CHALLENGER_FORK_GB,
    Math.floor((ramGb - osReserveGb) * 4) / 4,
  );
  const lintConcurrency = clamp(
    1,
    devnetEnabled ? 2 : 3,
    Math.floor(Math.max(2, ramGb - osReserveGb - devnetReserveGb) / 5),
  );
  // Typed lint budgets 4 GiB per process. Even with a single linter,
  // typecheck can have several programs resident alongside Prettier.
  const track2ReserveGb = Math.max(8, lintConcurrency * 4);
  const shards =
    requestedShards ??
    clamp(
      2,
      8,
      Math.min(
        Math.floor(hostCpus / 4),
        Math.floor(Math.max(4, ramGb - osReserveGb) / 4),
      ),
    );
  return {
    availableRamGb: Number(ramGb.toFixed(1)),
    cpus: hostCpus,
    phase1BudgetGb,
    devnetReserveGb,
    track2ReserveGb,
    lintConcurrency,
    shards,
  };
};

const suiteStep = (pkg, workers, perForkGb) => {
  const count = String(workers);
  const env = { MIDGARD_TEST_MAX_FORKS: count };
  let args = [];
  if (pkg === "@al-ft/midgard-fault-proofs") {
    env.MIDGARD_FAULT_PROOF_FORKS = count;
  } else if (pkg === "mg-sequencer" || pkg === "midgard-node-tools") {
    // Shard provisioning reads the same cap as the worker pool.
    env.MIDGARD_NODE_TEST_FORKS = count;
  } else if (pkg !== "mg-challenger" && pkg !== "@al-ft/midgard-test-support") {
    // Challenger applies its own live RAM/CI limits under the global cap.
    // Test support uses node --test and cannot accept Vitest flags.
    env.VITEST_MAX_WORKERS = count;
    args = ["--", "--maxWorkers", count];
  }
  return makeStep(
    `ts:${pkg.replace(/^@al-ft\//u, "")}`,
    "phase1",
    "track3:ts",
    pnpmStep(["--dir", "demo", "--filter", pkg, "run", "test", ...args]),
    { env, pkg, workers, perForkGb, ramGb: workers * perForkGb },
  );
};

const isUnderTmp = (dir) => dir === "/tmp" || dir.startsWith("/tmp/");

const socketFitsSunPath = (runDir) =>
  Buffer.byteLength(join(runDir, CARDANO_SOCKET_SUFFIX), "utf8") <=
  MAX_CARDANO_SOCKET_BYTES;

/**
 * Picks a short, durable run directory outside `/tmp` (respecting the watcher's
 * non-`/tmp` guard and Linux's 100-byte Cardano Unix socket path cap).
 */
export const resolveDevnetRunDir = (
  root,
  { pid = process.pid, homeDir = homedir() } = {},
) => {
  const candidates = [
    resolve(root, "artifacts", `vpr-${String(pid)}`),
    resolve(homeDir, ".cache", `vpr-${String(pid)}`),
  ];
  for (const dir of candidates) {
    if (!isUnderTmp(dir) && socketFitsSunPath(dir)) return dir;
  }
  throw new Error(
    `cannot derive a non-/tmp devnet run dir within ${String(MAX_CARDANO_SOCKET_BYTES)}-byte socket cap`,
  );
};

/**
 * Picks a cached detached git worktree path outside `/tmp` and distinct from
 * the caller's checkout so `devnet-stack up` (`deployment:build
 * local-devnet-testing`) never mutates the caller's `preprod-testing` tree.
 */
export const resolveDevnetWorktreeDir = (
  root,
  { override, homeDir = homedir() } = {},
) => {
  const resolvedRoot = resolve(root);
  const candidate =
    override !== undefined
      ? resolve(override)
      : resolve(
          homeDir,
          ".cache",
          `vpr-wt-${createHash("sha256").update(resolvedRoot).digest("hex").slice(0, 8)}`,
        );
  if (isUnderTmp(candidate)) {
    throw new UsageError(
      `--devnet-worktree must not be under /tmp (got '${candidate}')`,
    );
  }
  if (candidate === resolvedRoot) {
    throw new UsageError(
      `--devnet-worktree must be distinct from the caller checkout ('${resolvedRoot}')`,
    );
  }
  return candidate;
};

export const isExcludedWorktreeSyncPath = (relPath) => {
  const normalized = relPath.replaceAll("\\", "/").replace(/^\.\//u, "");
  if (
    normalized === "" ||
    normalized === WORKTREE_SYNC_MANIFEST ||
    normalized === "onchain/plutarch/plutus.json" ||
    normalized === "onchain/plutarch/plutus.json.deployment.json" ||
    normalized.startsWith("onchain/plutarch/build/")
  ) {
    return true;
  }
  return normalized
    .split("/")
    .some((segment) => EXCLUDED_SYNC_SEGMENTS.has(segment));
};

const cleanGitEnv = (env = process.env) => {
  const next = { ...env };
  for (const key of Object.keys(next)) {
    if (key.startsWith("GIT_")) delete next[key];
  }
  return next;
};

const runGit = (cwd, args, env) => {
  const res = spawnSync("git", args, {
    cwd,
    env: cleanGitEnv(env),
    encoding: "utf8",
    maxBuffer: 64 * 1024 * 1024,
  });
  if (res.error) throw res.error;
  if (res.status !== 0) {
    throw new Error(
      `git ${args.join(" ")} failed in ${cwd}: ${(res.stderr || res.stdout).trim()}`,
    );
  }
  return res.stdout;
};

const parseGitStatusPorcelainZ = (output) => {
  const modified = [];
  const deleted = [];
  const entries = output.split("\0");
  for (let i = 0; i < entries.length; i += 1) {
    const entry = entries[i];
    if (!entry) continue;
    const x = entry[0];
    const y = entry[1];
    const path = entry.slice(3);
    if (x === "R" || x === "C" || y === "R" || y === "C") {
      // `-z` format for rename/copy: `XY <new>\0<old>\0`.
      const oldPath = entries[++i];
      if (oldPath) deleted.push(oldPath);
      if (path) modified.push(path);
      continue;
    }
    if (x === "D" || y === "D") {
      deleted.push(path);
    } else if (path) {
      modified.push(path);
    }
  }
  return { modified, deleted };
};

const copyFileIfChanged = (src, dst) => {
  const srcBuf = readFileSync(src);
  const srcMode = statSync(src).mode & 0o777;
  if (existsSync(dst)) {
    const dstBuf = readFileSync(dst);
    const dstMode = statSync(dst).mode & 0o777;
    if (srcBuf.equals(dstBuf) && srcMode === dstMode) return false;
  }
  mkdirSync(dirname(dst), { recursive: true });
  writeFileSync(dst, srcBuf);
  chmodSync(dst, srcMode);
  return true;
};

/**
 * Creates or updates a cached detached git worktree synced from `root` (`HEAD`
 * + uncommitted tracked/untracked source edits, excluding build outputs and
 * `plutus.json*`), leaving `root` untouched on `preprod-testing`.
 */
export const syncDevnetWorktree = ({
  root,
  worktreeDir,
  env = process.env,
}) => {
  const resolvedRoot = realpathSync(root);
  const headSha = runGit(resolvedRoot, ["rev-parse", "HEAD"], env).trim();
  const gitMarker = join(worktreeDir, ".git");
  let created = false;
  if (!existsSync(gitMarker)) {
    mkdirSync(dirname(worktreeDir), { recursive: true });
    runGit(resolvedRoot, ["worktree", "prune"], env);
    runGit(
      resolvedRoot,
      ["worktree", "add", "--detach", worktreeDir, headSha],
      env,
    );
    created = true;
  }

  const manifestPath = join(worktreeDir, WORKTREE_SYNC_MANIFEST);
  let previous = { headSha: null, syncedFiles: [], deletedFiles: [] };
  if (!created && existsSync(manifestPath)) {
    try {
      previous = JSON.parse(readFileSync(manifestPath, "utf8"));
    } catch {
      // Malformed manifest: treat as empty.
    }
  }

  const statusOut = runGit(
    resolvedRoot,
    ["status", "--porcelain=v1", "-z", "--untracked-files=all"],
    env,
  );
  const { modified, deleted } = parseGitStatusPorcelainZ(statusOut);
  const activeModified = modified.filter((p) => !isExcludedWorktreeSyncPath(p));
  const activeDeleted = deleted.filter((p) => !isExcludedWorktreeSyncPath(p));
  const activeSet = new Set([...activeModified, ...activeDeleted]);

  const wtHead = runGit(worktreeDir, ["rev-parse", "HEAD"], env).trim();
  if (!created) {
    if (wtHead !== headSha) {
      for (const oldPath of previous.syncedFiles ?? []) {
        if (!LOCAL_DEVNET_GENERATED.has(oldPath)) {
          rmSync(join(worktreeDir, oldPath), { force: true });
        }
      }
      runGit(worktreeDir, ["checkout", "--detach", "--force", headSha], env);
    } else {
      // Restore files that were dirty in the previous sync but are now clean
      // in the caller checkout, without clobbering `local-devnet-testing`
      // generated profile files unless the caller had edited them previously.
      for (const oldPath of new Set([
        ...(previous.syncedFiles ?? []),
        ...(previous.deletedFiles ?? []),
      ])) {
        if (activeSet.has(oldPath)) continue;
        const tracked = spawnSync(
          "git",
          ["cat-file", "-e", `${headSha}:${oldPath}`],
          { cwd: worktreeDir, env: cleanGitEnv(env), stdio: "ignore" },
        );
        if (tracked.status === 0) {
          runGit(worktreeDir, ["checkout", headSha, "--", oldPath], env);
        } else {
          rmSync(join(worktreeDir, oldPath), { force: true });
        }
      }
    }
  }

  let copiedCount = 0;
  for (const rel of activeModified) {
    const src = join(resolvedRoot, rel);
    if (!existsSync(src) || statSync(src).isDirectory()) continue;
    if (copyFileIfChanged(src, join(worktreeDir, rel))) copiedCount += 1;
  }
  for (const rel of activeDeleted) {
    rmSync(join(worktreeDir, rel), { force: true });
  }

  writeFileSync(
    manifestPath,
    `${JSON.stringify(
      {
        headSha,
        syncedFiles: activeModified,
        deletedFiles: activeDeleted,
      },
      null,
      2,
    )}\n`,
  );

  return {
    created,
    headSha,
    worktreeDir,
    copiedCount,
    syncedFiles: activeModified.length,
    deletedFiles: activeDeleted.length,
  };
};

// Phase 2 fast perf suite:
//   - bench:native-validation, bench:mg-node-projection, bench:mpf-1m enforce
//     hard TPS/latency regression thresholds.
//   - bench:sequencer-fast validates correctness and reports quick codec,
//     phase-A, and submit-check timing/throughput.
export const buildBenchSteps = () => [
  makeStep(
    "bench:native-validation",
    "phase2",
    "bench",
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
  makeStep(
    "bench:mg-node-projection",
    "phase2",
    "bench",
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
  makeStep("bench:mpf-1m", "phase2", "bench", [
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
  makeStep(
    "bench:sequencer-fast",
    "phase2",
    "bench",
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
        SUBMIT_CHECK_BENCH_TXS: "128",
        SUBMIT_CHECK_BENCH_ROUNDS: "10",
      },
    },
  ),
];

export const detectCabal = () => {
  const probe = spawnSync("cabal", ["--version"], {
    encoding: "utf8",
    stdio: ["ignore", "pipe", "pipe"],
  });
  return probe.error === undefined && probe.status === 0;
};

const nativePrepStep = (packageName) =>
  makeStep(
    `prep:native:${packageName}`,
    "phase0",
    "prep",
    ["node", "scripts/contrib.mjs", "native", "--package", packageName],
    { kind: "native", packageName },
  );

export const buildPlan = (
  options,
  {
    root,
    availableRamGb = options.memoryBudgetGb ?? readAvailableRamGb(),
    cpus = availableParallelism(),
    hasCabal = options.skipPlutarch ? false : detectCabal(),
    pid = process.pid,
    homeDir = homedir(),
  } = {},
) => {
  if (!options.benchOnly && availableRamGb < CHALLENGER_FORK_GB) {
    throw new UsageError(
      `RAM budget cannot fit one mg-challenger worker (${CHALLENGER_FORK_GB} GiB)`,
    );
  }
  const devnetEnabled =
    !options.benchOnly && options.mode !== "quick" && !options.skipDevnet;
  const benchEnabled = options.benchOnly || !options.skipBench;
  const plutarchEnabled =
    !options.benchOnly && !options.skipPlutarch && hasCabal;
  const releaseCampaignEnabled =
    !options.benchOnly && options.mode === "release" && !options.skipDevnet;
  const resources = computeResourcePlan({
    availableRamGb,
    cpus,
    devnetEnabled,
    requestedShards: options.shards,
  });
  const devnetRunDir = devnetEnabled
    ? resolveDevnetRunDir(root, { pid, homeDir })
    : undefined;
  const devnetWorktreeDir = devnetEnabled
    ? resolveDevnetWorktreeDir(root, {
        override: options.devnetWorktree,
        homeDir,
      })
    : undefined;

  if (options.benchOnly) {
    return {
      mode: "bench-only",
      benchOnly: true,
      devnetEnabled: false,
      plutarchEnabled: false,
      benchEnabled: true,
      releaseCampaignEnabled: false,
      resources,
      devnetRunDir: undefined,
      devnetWorktreeDir: undefined,
      phases: {
        phase0: [
          {
            id: "prep:blueprint",
            phase: "phase0",
            track: "prep",
            kind: "blueprint",
          },
          nativePrepStep("@al-ft/midgard-validation"),
        ],
        phase1: {
          track1: [],
          track1Teardown: null,
          track2: [],
          track3: [],
        },
        phase2: buildBenchSteps(),
        phase3: [],
      },
    };
  }

  const phase0 = [
    makeStep(
      "prep:postgres",
      "phase0",
      "prep",
      ["bash", "scripts/start-test-postgres.sh", "start"],
      { kind: "postgres" },
    ),
    { id: "prep:blueprint", phase: "phase0", track: "prep", kind: "blueprint" },
    ...NATIVE_PACKAGES.map(nativePrepStep),
    makeStep(
      "prep:build-ts",
      "phase0",
      "prep",
      pnpmStep(["--dir", "demo", "run", "build"]),
    ),
  ];

  const devnetCmd = (...args) => ["node", DEVNET_STACK_SCRIPT, ...args];
  const journeyMode = options.mode === "release" ? "full" : "pre-pr";
  const track1 = devnetEnabled
    ? [
        {
          id: "devnet:sync-worktree",
          phase: "phase1",
          track: "track1:devnet",
          kind: "devnet-worktree-sync",
          cwd: devnetWorktreeDir,
        },
        makeStep(
          "devnet:up",
          "phase1",
          "track1:devnet",
          devnetCmd(
            "up",
            "--run-dir",
            devnetRunDir,
            "--further-nodes",
            "1",
            "--stable-window",
            "5",
            "--warm-cache",
          ),
          { cwd: devnetWorktreeDir },
        ),
        makeStep(
          "devnet:join-node",
          "phase1",
          "track1:devnet",
          devnetCmd("join-node", "--run-dir", devnetRunDir, "--node", "2"),
          { cwd: devnetWorktreeDir },
        ),
        makeStep(
          "devnet:journey",
          "phase1",
          "track1:devnet",
          devnetCmd(
            "journey",
            "--run-dir",
            devnetRunDir,
            "--idle",
            "0",
            "--mode",
            journeyMode,
          ),
          { cwd: devnetWorktreeDir },
        ),
        makeStep(
          "devnet:fault-journey",
          "phase1",
          "track1:devnet",
          devnetCmd(
            "fault-journey",
            "--run-dir",
            devnetRunDir,
            "--families",
            options.families,
          ),
          { cwd: devnetWorktreeDir },
        ),
      ]
    : [];

  const track2 = [
    makeStep(
      "native:mpf-test",
      "phase1",
      "track2:native-static",
      pnpmStep([
        "--dir",
        "demo",
        "--filter",
        "@al-ft/midgard-mpf-native",
        "run",
        "native:test",
      ]),
    ),
    makeStep(
      "native:uplc-check",
      "phase1",
      "track2:native-static",
      pnpmStep([
        "--dir",
        "demo",
        "--filter",
        "@al-ft/midgard-validation",
        "run",
        "native:uplc:check",
      ]),
    ),
    makeStep(
      "native:l1-transport-test",
      "phase1",
      "track2:native-static",
      pnpmStep([
        "--dir",
        "demo",
        "--filter",
        "@al-ft/l1-node-transport",
        "run",
        "native:test",
      ]),
    ),
    makeStep(
      "static:fmt-check",
      "phase1",
      "track2:format",
      pnpmStep(["--dir", "demo", "run", "format-check"]),
    ),
    makeStep(
      "static:typecheck",
      "phase1",
      "track2:native-static",
      pnpmStep(["--dir", "demo", "run", "typecheck"]),
    ),
    makeStep(
      "static:lint",
      "phase1",
      "track2:native-static",
      pnpmStep(["--dir", "demo", "run", "lint"]),
      { env: { MIDGARD_LINT_CONCURRENCY: String(resources.lintConcurrency) } },
    ),
    makeStep("static:preflight-fast", "phase1", "track2:native-static", [
      "node",
      "scripts/preflight.mjs",
      ...FAST_PREFLIGHT_IDS.flatMap((id) => ["--run", id]),
    ]),
    ...(!options.skipPlutarch
      ? [
          makeStep(
            "plutarch:tests",
            "phase1",
            "track2:native-static",
            ["cabal", "test", "midgard-tests", "--test-show-details=direct"],
            {
              cwd: "onchain/plutarch",
              ...(plutarchEnabled
                ? {}
                : { optionalSkipReason: "cabal not found on PATH" }),
            },
          ),
        ]
      : []),
  ];

  const track3 = TRACK3_PACKAGES.map(([pkg, ceiling = 4, perForkGb = 1.25]) => {
    const workers = clamp(
      1,
      ceiling,
      Math.min(
        Math.floor(resources.cpus / 2),
        Math.floor(resources.phase1BudgetGb / perForkGb),
      ),
    );
    return suiteStep(pkg, workers, perForkGb);
  });

  const phase3 = releaseCampaignEnabled
    ? [
        makeStep(
          "release:watcher-journeys-sharded",
          "phase3",
          "release:sharded-fp",
          pnpmStep([
            "--dir",
            "demo",
            "--filter",
            "midgard-node-tools",
            "run",
            "watcher-journeys:sharded",
            "--",
            "--shards",
            String(resources.shards),
          ]),
          { cwd: devnetWorktreeDir },
        ),
      ]
    : [];

  return {
    mode: options.mode,
    benchOnly: false,
    devnetEnabled,
    plutarchEnabled,
    benchEnabled,
    releaseCampaignEnabled,
    resources,
    devnetRunDir,
    devnetWorktreeDir,
    phases: {
      phase0,
      phase1: {
        track1,
        track1Teardown: devnetEnabled
          ? makeStep(
              "devnet:down",
              "phase1",
              "track1:devnet",
              devnetCmd("down", "--run-dir", devnetRunDir, "--l1"),
              { cwd: devnetWorktreeDir },
            )
          : null,
        track2,
        track3,
      },
      phase2: benchEnabled ? buildBenchSteps() : [],
      phase3,
    },
  };
};

export const validateOfflinePostgresEnv = (env = process.env) => {
  const ambient = env.POSTGRES_PORT?.trim();
  if (
    ambient === undefined ||
    ambient === "" ||
    ambient === TEST_POSTGRES_PORT
  ) {
    return null;
  }
  if (FORBIDDEN_POSTGRES_PORTS.has(ambient)) {
    return `refusing to run offline DB suites against POSTGRES_PORT=${ambient} (live devnet stack port); unset POSTGRES_PORT to use the test server on ${TEST_POSTGRES_PORT}`;
  }
  return `POSTGRES_PORT=${ambient} in environment points offline DB suites away from the test server on ${TEST_POSTGRES_PORT}; unset POSTGRES_PORT`;
};

export const removeRunDirWithDockerFallback = (
  dir,
  {
    rmFn = (target, opts) => rmSync(target, opts),
    spawnSyncFn = spawnSync,
    hasDockerFn = () => {
      const res = spawnSync("docker", ["--version"], { stdio: "ignore" });
      return res.error === undefined && res.status === 0;
    },
  } = {},
) => {
  try {
    rmFn(dir, { recursive: true, force: true });
    return { removed: true, usedDockerFallback: false };
  } catch (error) {
    const code = error?.code;
    if (
      (code !== "EACCES" && code !== "EPERM" && code !== "ENOTEMPTY") ||
      !hasDockerFn()
    ) {
      throw error;
    }
    const resolvedDir = resolve(dir);
    const cleanup = spawnSyncFn(
      "docker",
      [
        "run",
        "--rm",
        "-v",
        `${resolvedDir}:/cleanup`,
        "alpine",
        "sh",
        "-c",
        "rm -rf /cleanup/* /cleanup/.[!.]* /cleanup/..?*",
      ],
      { encoding: "utf8", stdio: ["ignore", "pipe", "pipe"] },
    );
    if (cleanup.error || cleanup.status !== 0) {
      throw error;
    }
    rmFn(dir, { recursive: true, force: true });
    return { removed: true, usedDockerFallback: true };
  }
};

export const sampleProcMemory = ({
  rootPids = [process.pid],
  readDir = (dir) => readdirSync(dir),
  readFile = (path) => readFileSync(path, "utf8"),
} = {}) => {
  const childrenByParent = new Map();
  const rssKbByPid = new Map();
  try {
    for (const entry of readDir("/proc")) {
      if (!/^\d+$/u.test(entry)) continue;
      const pid = Number(entry);
      try {
        const stat = readFile(`/proc/${entry}/stat`);
        const ppid = Number(
          stat.slice(stat.lastIndexOf(")") + 2).split(" ")[1],
        );
        if (Number.isInteger(ppid)) {
          const list = childrenByParent.get(ppid) ?? [];
          list.push(pid);
          childrenByParent.set(ppid, list);
        }
        const match = /^VmRSS:\s+(\d+)\s+kB$/mu.exec(
          readFile(`/proc/${entry}/status`),
        );
        if (match !== null) rssKbByPid.set(pid, Number(match[1]));
      } catch {
        // Process exited mid-scan.
      }
    }
  } catch {
    const fallbackMiB = Number(
      (process.memoryUsage().rss / (1024 * 1024)).toFixed(1),
    );
    return {
      rssMiBByRoot: new Map(rootPids.map((pid) => [pid, fallbackMiB])),
      hostUsedGiB: undefined,
      hostAvailGiB: undefined,
    };
  }
  const rssMiBByRoot = new Map();
  for (const rootPid of rootPids) {
    const seen = new Set();
    const queue = [rootPid];
    let totalKb = 0;
    while (queue.length > 0) {
      const current = queue.pop();
      if (seen.has(current)) continue;
      seen.add(current);
      totalKb += rssKbByPid.get(current) ?? 0;
      for (const child of childrenByParent.get(current) ?? [])
        queue.push(child);
    }
    rssMiBByRoot.set(rootPid, Number((totalKb / 1024).toFixed(1)));
  }
  let hostUsedGiB;
  let hostAvailGiB;
  try {
    const meminfo = readFile("/proc/meminfo");
    const total = /^MemTotal:\s+(\d+)\s+kB$/mu.exec(meminfo);
    const avail = /^MemAvailable:\s+(\d+)\s+kB$/mu.exec(meminfo);
    if (total && avail) {
      const totalKb = Number(total[1]);
      const availKb = Number(avail[1]);
      hostAvailGiB = Number((availKb / (1024 * 1024)).toFixed(2));
      hostUsedGiB = Number(((totalKb - availKb) / (1024 * 1024)).toFixed(2));
    }
  } catch {
    // Non-Linux host.
  }
  return { rssMiBByRoot, hostUsedGiB, hostAvailGiB };
};

const createMemoryMonitor = (intervalMs = 500) => {
  const tracked = new Map();
  let overallPeakRssMiB = 0;
  let hostPeakUsedGiB;
  let hostMinAvailGiB;
  let stopped = false;
  const sample = () => {
    const pids = [
      process.pid,
      ...[...tracked.values()].map((entry) => entry.pid),
    ];
    const snap = sampleProcMemory({ rootPids: pids });
    const ownRss = snap.rssMiBByRoot.get(process.pid) ?? 0;
    if (ownRss > overallPeakRssMiB) overallPeakRssMiB = ownRss;
    for (const entry of tracked.values()) {
      const rss = snap.rssMiBByRoot.get(entry.pid) ?? 0;
      if (rss > entry.peakRssMiB) entry.peakRssMiB = rss;
    }
    if (snap.hostUsedGiB !== undefined) {
      hostPeakUsedGiB =
        hostPeakUsedGiB === undefined
          ? snap.hostUsedGiB
          : Math.max(hostPeakUsedGiB, snap.hostUsedGiB);
    }
    if (snap.hostAvailGiB !== undefined) {
      hostMinAvailGiB =
        hostMinAvailGiB === undefined
          ? snap.hostAvailGiB
          : Math.min(hostMinAvailGiB, snap.hostAvailGiB);
    }
  };
  const timer = setInterval(sample, intervalMs);
  timer.unref();
  return {
    track(key, pid) {
      tracked.set(key, { pid, peakRssMiB: 0 });
      sample();
    },
    finish(key) {
      sample();
      const peak = tracked.get(key)?.peakRssMiB ?? 0;
      tracked.delete(key);
      return peak;
    },
    stop() {
      if (!stopped) {
        stopped = true;
        clearInterval(timer);
        sample();
      }
      return {
        overallPeakRssMiB: Number(overallPeakRssMiB.toFixed(1)),
        hostPeakUsedGiB,
        hostMinAvailGiB,
      };
    },
  };
};

export const probeTcp = (host, port, timeoutMs = 500) =>
  new Promise((done) => {
    const socket = connect({ host, port });
    const finish = (open) => {
      socket.destroy();
      done(open);
    };
    socket.setTimeout(timeoutMs, () => finish(false));
    socket.once("connect", () => finish(true));
    socket.once("error", () => finish(false));
  });

const killProcessGroup = (pid, sig) => {
  try {
    process.kill(-pid, sig);
  } catch {
    try {
      process.kill(pid, sig);
    } catch {
      // Already exited.
    }
  }
};

const defaultRunCommand = (
  step,
  { root, env, logPath, signal, echo, memoryMonitor, streamOut },
) =>
  new Promise((done) => {
    const startedAt = performance.now();
    mkdirSync(dirname(logPath), { recursive: true });
    const logStream = createWriteStream(logPath, { flags: "w" });
    const child = spawn(step.argv[0], step.argv.slice(1), {
      cwd: resolve(root, step.cwd ?? "."),
      env: { ...env, ...(step.env ?? {}) },
      detached: process.platform !== "win32",
      stdio: ["ignore", "pipe", "pipe"],
    });
    const trackKey = `${step.id}:${String(child.pid ?? startedAt)}`;
    if (child.pid !== undefined) memoryMonitor?.track(trackKey, child.pid);
    const onData = (chunk) => {
      logStream.write(chunk);
      if (echo) streamOut(chunk.toString("utf8"));
    };
    child.stdout?.on("data", onData);
    child.stderr?.on("data", onData);
    let killTimer;
    const onAbort = () => {
      if (child.pid === undefined) return;
      killProcessGroup(child.pid, "SIGTERM");
      killTimer = setTimeout(
        () => killProcessGroup(child.pid, "SIGKILL"),
        5_000,
      );
      killTimer.unref();
    };
    if (signal?.aborted) onAbort();
    signal?.addEventListener("abort", onAbort, { once: true });
    const finalize = (code, termSignal, errorMessage) => {
      if (killTimer !== undefined) clearTimeout(killTimer);
      signal?.removeEventListener("abort", onAbort);
      const peakRssMiB = memoryMonitor ? memoryMonitor.finish(trackKey) : 0;
      if (errorMessage) logStream.write(`\n[spawn error] ${errorMessage}\n`);
      logStream.end(() => {
        done({
          exitCode: code ?? (termSignal ? 1 : 1),
          durationMs: Math.round(performance.now() - startedAt),
          peakRssMiB,
          note:
            errorMessage ??
            (termSignal ? `terminated by ${termSignal}` : undefined),
        });
      });
    };
    child.once("error", (error) => finalize(1, null, error.message));
    child.once("close", (code, termSignal) => finalize(code, termSignal));
  });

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
    `  Phase 1 budget: ${r.phase1BudgetGb} GiB (devnet ${r.devnetReserveGb}, static ${r.track2ReserveGb}), lint=${r.lintConcurrency}, release-shards=${r.shards}`,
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
        ? ` [up to ${step.workers} workers, ${step.ramGb} GiB]`
        : "";
      lines.push(`  - ${step.id}${cost}${suffix}: ${cmd}`);
    }
  };
  addSection("Phase 0 (Warm Prep, sequential)", plan.phases.phase0);
  addSection(
    "Phase 1 / Track 1 (Live Devnet in isolated worktree, overlapping)",
    plan.phases.phase1.track1,
  );
  if (plan.phases.phase1.track1Teardown) {
    lines.push(
      `  - teardown (guaranteed): ${formatArgv(plan.phases.phase1.track1Teardown.argv)}`,
    );
  }
  addSection(
    "Phase 1 / Track 2 (Native + Static + Plutarch, format overlaps typecheck/lint)",
    plan.phases.phase1.track2,
  );
  addSection(
    "Phase 1 / Track 3 (TS suites in priority order, subject to RAM)",
    plan.phases.phase1.track3,
  );
  addSection(
    "Phase 2 (Uncontended Fast Perf Suite: 3 hard gates + sequencer timing)",
    plan.phases.phase2,
  );
  addSection(
    "Phase 3 (Release Sharded 52-Family Live Campaign)",
    plan.phases.phase3,
  );
  return `${lines.join("\n")}\n`;
};

export const formatSummaryTable = (results, { totalDurationMs, memory }) => {
  const rows = results.map((r) => [
    r.track,
    r.id,
    r.status.toUpperCase(),
    formatDuration(r.durationMs),
    r.peakRssMiB > 0 ? `${r.peakRssMiB.toFixed(0)} MiB` : "-",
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
  const widths = headers.map((header, col) =>
    Math.max(header.length, ...rows.map((row) => row[col].length)),
  );
  const fmt = (cols) =>
    cols
      .map((cell, i) => cell.padEnd(widths[i]))
      .join("  ")
      .trimEnd();
  const passed = results.filter((r) => r.status === "passed").length;
  const failed = results.filter((r) => r.status === "failed").length;
  const skipped = results.filter((r) => r.status === "skipped").length;
  const hostLine =
    memory.hostMinAvailGiB === undefined
      ? ""
      : `, host peak used=${String(memory.hostPeakUsedGiB)} GiB, min avail=${String(memory.hostMinAvailGiB)} GiB`;
  return [
    "",
    fmt(headers),
    fmt(widths.map((w) => "-".repeat(w))),
    ...rows.map(fmt),
    "",
    `verify-pr ${failed === 0 ? "PASSED" : "FAILED"}: ${String(passed)} passed, ${String(failed)} failed, ${String(skipped)} skipped in ${formatDuration(totalDurationMs)} (peak tree RSS=${String(memory.overallPeakRssMiB)} MiB${hostLine})`,
    "",
  ].join("\n");
};

// Start the first fitting job, backfilling smaller suites while a larger
// one waits. A track owns its reservation through teardown. Completion of
// any job wakes the queue, including the last job on either other track.
const runPhase1 = async (pending, resources, execStep, signal) => {
  let freeGb = resources.phase1BudgetGb;
  let freeWorkers = resources.cpus;
  const running = new Set();
  const slots = (suite) =>
    Math.min(suite.workers, freeWorkers, Math.floor(freeGb / suite.perForkGb));
  while (running.size || (pending.length && !signal?.aborted)) {
    // A suite cannot grow its pool after launch. Wait for at least four
    // workers on long suites unless the host itself caps them lower.
    const index = pending.findIndex((item) =>
      item.run
        ? item.ramGb <= freeGb
        : slots(item) >= Math.min(item.workers, 4),
    );
    if (index === -1 || signal?.aborted) {
      await Promise.race(running);
      continue;
    }
    const [item] = pending.splice(index, 1);
    const job = item.run
      ? item
      : suiteStep(item.pkg, slots(item), item.perForkGb);
    freeGb -= job.ramGb;
    freeWorkers -= job.workers;
    const completion = (job.run ? job.run() : execStep(job)).finally(() => {
      freeGb += job.ramGb;
      freeWorkers += job.workers;
      running.delete(completion);
    });
    running.add(completion);
  }
};

const TRANSIENT_BENCH_OUTPUTS = [
  "demo/mg-sequencer/tests/benchmarks/output/midgard-tx-codec-benchmark.json",
  "demo/mg-sequencer/tests/benchmarks/output/native-phase-a-benchmark.json",
];

// `bench:sequencer-fast` writes JSON reports inside `demo/mg-sequencer/`, which
// `scripts/contrib/files.mjs` includes in workspace input digests. Restore prior
// state afterward so running `bench:fast` never invalidates contrib stamps.
const withPreservedBenchOutputs = async (root, fn) => {
  const snapshots = TRANSIENT_BENCH_OUTPUTS.map((rel) => {
    const abs = resolve(root, rel);
    return {
      abs,
      content: existsSync(abs) ? readFileSync(abs) : null,
    };
  });
  try {
    return await fn();
  } finally {
    for (const { abs, content } of snapshots) {
      try {
        if (content === null) rmSync(abs, { force: true });
        else writeFileSync(abs, content);
      } catch {
        // Best-effort restore.
      }
    }
  }
};

export const resolveFreshMidgardExportBin = (root, env = process.env) => {
  if (env.MIDGARD_EXPORT_BIN?.trim()) return undefined;
  const projectDir = resolve(root, "onchain/plutarch");
  if (!existsSync(join(projectDir, "dist-newstyle"))) return undefined;
  const locate = spawnSync("cabal", ["list-bin", "exe:midgard-export"], {
    cwd: projectDir,
    env,
    encoding: "utf8",
    stdio: ["ignore", "pipe", "pipe"],
  });
  if (locate.error !== undefined || locate.status !== 0) return undefined;
  const binary = locate.stdout.trim().split("\n").pop()?.trim() ?? "";
  if (!binary || !existsSync(binary)) return undefined;
  try {
    const binMtimeMs = statSync(binary).mtimeMs;
    for (const { path } of blueprintSourceFiles(root)) {
      if (statSync(path).mtimeMs > binMtimeMs) return undefined;
    }
    return binary;
  } catch {
    return undefined;
  }
};

export const runVerifyPr = async (
  plan,
  {
    root,
    env = process.env,
    say = (text) => process.stdout.write(text),
    runCommand = defaultRunCommand,
    checkPostgres = (host, port) => probeTcp(host, port),
    ensureBlueprintFn,
    checkNativeFn,
    syncDevnetWorktreeFn = syncDevnetWorktree,
    resolveMidgardExportBinFn = resolveFreshMidgardExportBin,
    hasWorktreeNodeModules = (wt) => existsSync(join(wt, "demo/node_modules")),
    hasWorktreeDevnetDist = (wt) => existsSync(join(wt, DEVNET_STACK_SCRIPT)),
    hasRunEnv = (dir) => existsSync(join(dir, "run.env")),
    cleanupDir = (dir) => removeRunDirWithDockerFallback(dir),
    logDir = resolve(
      root,
      "artifacts",
      `verify-pr-logs-${String(process.pid)}`,
    ),
    echoBench = false,
    signal,
  } = {},
) => {
  const startedAt = performance.now();
  const memoryMonitor = createMemoryMonitor();
  const results = [];

  const record = (entry) => {
    results.push(entry);
    const rss =
      entry.peakRssMiB > 0 ? `, peak ${entry.peakRssMiB.toFixed(0)} MiB` : "";
    const note = entry.note ? ` — ${entry.note}` : "";
    say(
      `[${entry.track}] ${entry.status.toUpperCase()} ${entry.id} (${formatDuration(entry.durationMs)}${rss})${note}\n`,
    );
    return entry;
  };

  if (!plan.benchOnly) {
    const portError = validateOfflinePostgresEnv(env);
    if (portError !== null) {
      record({
        phase: "phase0",
        track: "prep",
        id: "prep:postgres-env",
        status: "failed",
        durationMs: 0,
        peakRssMiB: 0,
        note: portError,
      });
      return {
        results,
        totalDurationMs: Math.round(performance.now() - startedAt),
        memory: memoryMonitor.stop(),
        exitCode: 1,
      };
    }
  }

  const baseEnv = {
    ...env,
    POSTGRES_HOST: env.POSTGRES_HOST ?? "127.0.0.1",
    POSTGRES_PORT: TEST_POSTGRES_PORT,
    POSTGRES_USER: env.POSTGRES_USER ?? "postgres",
    POSTGRES_PASSWORD: env.POSTGRES_PASSWORD ?? "postgres",
    POSTGRES_DB: env.POSTGRES_DB ?? "postgres",
    NETWORK: env.NETWORK ?? "Preprod",
    MIDGARD_TEST_TIER: "all",
  };
  delete baseEnv.MIDGARD_SKIP_DB_TESTS;
  // Vitest reads VITEST_MAX_WORKERS after merging project configs. Both
  // overrides would bypass the watcher's own RAM/CI ceiling.
  delete baseEnv.VITEST_MAX_WORKERS;
  delete baseEnv.MIDGARD_WATCHER_FORKS;
  // Tools and sequencer provision distinct worktree-specific shard families.
  // An inherited common prefix would make them drop one another's databases.
  delete baseEnv.MIDGARD_TEST_DATABASE_PREFIX;

  // `stepSignal: null` explicitly opts out of abort cancellation (required for
  // guaranteed teardown like `devnet:down` after SIGINT/SIGTERM).
  const execStep = async (step, { echo = false, stepSignal = signal } = {}) => {
    if (step.optionalSkipReason) {
      return record({
        phase: step.phase,
        track: step.track,
        id: step.id,
        status: "skipped",
        durationMs: 0,
        peakRssMiB: 0,
        note: step.optionalSkipReason,
      });
    }
    const allocation = step.workers
      ? ` (${step.workers} workers, ${step.ramGb} GiB)`
      : "";
    say(`[${step.track}] START ${step.id}${allocation}\n`);
    const safeName = step.id.replace(/[^a-zA-Z0-9._-]+/gu, "_");
    const logPath = join(logDir, `${safeName}.log`);
    const outcome = await runCommand(step, {
      root,
      env: baseEnv,
      logPath,
      signal: stepSignal === null ? undefined : stepSignal,
      echo,
      memoryMonitor,
      streamOut: say,
    });
    return record({
      phase: step.phase,
      track: step.track,
      id: step.id,
      status: outcome.exitCode === 0 ? "passed" : "failed",
      durationMs: outcome.durationMs,
      peakRssMiB: outcome.peakRssMiB,
      exitCode: outcome.exitCode,
      logPath,
      ...(outcome.note ? { note: outcome.note } : {}),
    });
  };

  let devnetStarted = false;
  let teardownPromise = null;
  let track1Failed = false;
  const teardownDevnet = async () => {
    if (!devnetStarted || !plan.devnetRunDir) return;
    if (teardownPromise !== null) return teardownPromise;
    teardownPromise = (async () => {
      const args = [
        "node",
        DEVNET_STACK_SCRIPT,
        "down",
        "--run-dir",
        plan.devnetRunDir,
        ...(hasRunEnv(plan.devnetRunDir) ? ["--l1"] : []),
      ];
      const downStep = makeStep(
        "devnet:down",
        "phase1",
        "track1:devnet",
        args,
        { cwd: plan.devnetWorktreeDir ?? "." },
      );
      // Pass `null` (not `undefined`) so default-param substitution never
      // re-attaches an already-aborted signal to teardown.
      const outcome = await execStep(downStep, { stepSignal: null });
      if (!track1Failed && outcome.status === "passed") {
        try {
          cleanupDir(plan.devnetRunDir);
        } catch {
          // Best-effort cleanup of passed ephemeral run dir.
        }
      }
    })();
    return teardownPromise;
  };

  let prepFailed = false;
  try {
    // Phase 0: sequential warm prep.
    for (const step of plan.phases.phase0) {
      if (signal?.aborted) break;
      if (step.kind === "postgres") {
        const host = baseEnv.POSTGRES_HOST;
        const port = Number(baseEnv.POSTGRES_PORT);
        if (await checkPostgres(host, port)) {
          record({
            phase: step.phase,
            track: step.track,
            id: step.id,
            status: "skipped",
            durationMs: 0,
            peakRssMiB: 0,
            note: `reusing Postgres on ${host}:${String(port)}`,
          });
          continue;
        }
      } else if (step.kind === "blueprint") {
        const t0 = performance.now();
        try {
          const ensure =
            ensureBlueprintFn ??
            (await import("./contrib/blueprint.mjs")).requireBlueprint;
          const verdict = await ensure(root, { env: baseEnv, signal });
          record({
            phase: step.phase,
            track: step.track,
            id: step.id,
            status: verdict.action === "none" ? "skipped" : "passed",
            durationMs: Math.round(performance.now() - t0),
            peakRssMiB: 0,
            note:
              verdict.action === "none"
                ? "fresh"
                : `${verdict.action}${verdict.from ? ` from ${verdict.from}` : ""}`,
          });
        } catch (error) {
          record({
            phase: step.phase,
            track: step.track,
            id: step.id,
            status: "failed",
            durationMs: Math.round(performance.now() - t0),
            peakRssMiB: 0,
            note: error instanceof Error ? error.message : String(error),
          });
          prepFailed = true;
          break;
        }
        continue;
      } else if (step.kind === "native") {
        const check =
          checkNativeFn ?? (await import("./contrib/native.mjs")).checkNative;
        if (check(root, step.packageName).status === "fresh") {
          record({
            phase: step.phase,
            track: step.track,
            id: step.id,
            status: "skipped",
            durationMs: 0,
            peakRssMiB: 0,
            note: "fresh",
          });
          continue;
        }
      }
      const res = await execStep(step);
      if (res.status === "failed") {
        prepFailed = true;
        break;
      }
    }

    if (!prepFailed) {
      // Phase 1: overlapping Track 1, Track 2, Track 3.
      const runTrack1 = async () => {
        if (plan.phases.phase1.track1.length === 0) return;
        try {
          for (let step of plan.phases.phase1.track1) {
            if (signal?.aborted) break;
            if (step.kind === "devnet-worktree-sync") {
              const t0 = performance.now();
              try {
                const syncInfo = await syncDevnetWorktreeFn({
                  root,
                  worktreeDir: plan.devnetWorktreeDir,
                  env: baseEnv,
                });
                record({
                  phase: step.phase,
                  track: step.track,
                  id: step.id,
                  status: "passed",
                  durationMs: Math.round(performance.now() - t0),
                  peakRssMiB: 0,
                  note: `${syncInfo.created ? "created" : "synced"} ${plan.devnetWorktreeDir} (${String(syncInfo.copiedCount)} updated)`,
                });
              } catch (error) {
                record({
                  phase: step.phase,
                  track: step.track,
                  id: step.id,
                  status: "failed",
                  durationMs: Math.round(performance.now() - t0),
                  peakRssMiB: 0,
                  note: error instanceof Error ? error.message : String(error),
                });
                track1Failed = true;
                break;
              }
              if (!hasWorktreeNodeModules(plan.devnetWorktreeDir)) {
                const inst = await execStep(
                  makeStep(
                    "devnet:bootstrap-install",
                    "phase1",
                    "track1:devnet",
                    pnpmStep(["--dir", "demo", "install", "--frozen-lockfile"]),
                    { cwd: plan.devnetWorktreeDir },
                  ),
                );
                if (inst.status === "failed") {
                  track1Failed = true;
                  break;
                }
              }
              if (!hasWorktreeDevnetDist(plan.devnetWorktreeDir)) {
                const built = await execStep(
                  makeStep(
                    "devnet:bootstrap-build",
                    "phase1",
                    "track1:devnet",
                    pnpmStep([
                      "--dir",
                      "demo",
                      "--filter",
                      "midgard-node-tools",
                      "run",
                      "build",
                    ]),
                    { cwd: plan.devnetWorktreeDir },
                  ),
                );
                if (built.status === "failed") {
                  track1Failed = true;
                  break;
                }
              }
              continue;
            }
            if (step.id === "devnet:up") {
              devnetStarted = true;
              const exportBin = resolveMidgardExportBinFn(root, baseEnv);
              if (exportBin) {
                step = {
                  ...step,
                  env: { ...(step.env ?? {}), MIDGARD_EXPORT_BIN: exportBin },
                };
              }
            }
            const res = await execStep(step);
            if (res.status === "failed") {
              track1Failed = true;
              break;
            }
          }
        } finally {
          await teardownDevnet();
        }
      };
      const { track2, track3 } = plan.phases.phase1;
      const runTrack2 = async () => {
        let formatting;
        for (const step of track2) {
          if (signal?.aborted) break;
          if (step.track === "track2:format") formatting = execStep(step);
          else await execStep(step);
        }
        await formatting;
      };
      const { phase1BudgetGb, devnetReserveGb, track2ReserveGb } =
        plan.resources;
      await runPhase1(
        [
          {
            run: runTrack1,
            ramGb: Math.min(devnetReserveGb, phase1BudgetGb),
            workers: 0,
          },
          {
            run: runTrack2,
            ramGb: Math.min(track2ReserveGb, phase1BudgetGb),
            workers: 0,
          },
          ...track3,
        ],
        plan.resources,
        execStep,
        signal,
      );

      // Phase 2: strictly uncontended fast perf suite.
      for (const step of plan.phases.phase2) {
        if (signal?.aborted) break;
        if (step.id === "bench:sequencer-fast") {
          await withPreservedBenchOutputs(root, () =>
            execStep(step, { echo: echoBench }),
          );
        } else {
          await execStep(step, { echo: echoBench });
        }
      }

      // Phase 3: release-only sharded 52-family live fault-proof campaign.
      for (const step of plan.phases.phase3) {
        if (signal?.aborted) break;
        await execStep(step);
      }
    }
  } finally {
    await teardownDevnet();
    memoryMonitor.stop();
  }

  const memory = memoryMonitor.stop();
  const failed = results.some((r) => r.status === "failed");
  return {
    results,
    totalDurationMs: Math.round(performance.now() - startedAt),
    memory,
    exitCode: failed ? 1 : 0,
  };
};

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
    });
    const exitCode =
      receivedSignal === "SIGINT"
        ? 130
        : receivedSignal === "SIGTERM"
          ? 143
          : outcome.exitCode;
    say(formatSummaryTable(outcome.results, outcome));
    if (options.json) {
      stdout(
        `${JSON.stringify(
          {
            schema: JSON_SCHEMA,
            dryRun: false,
            plan,
            results: outcome.results,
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
