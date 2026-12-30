import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { describe, test } from "node:test";
import { fileURLToPath } from "node:url";

import { workspacePackages } from "./contrib/files.mjs";
import {
  BENCH_RECORD_PREFIX,
  buildBenchSteps,
  buildDevnetDownStep,
  buildPlan,
  cleanGitEnv,
  computeResourcePlan,
  DEFAULT_FAMILIES,
  formatBenchScorecard,
  formatDuration,
  formatPlanText,
  formatSummaryTable,
  isExcludedWorktreeSyncPath,
  JSON_SCHEMA,
  main,
  parseArgs,
  parseBenchRecords,
  parseGitStatusPorcelainZ,
  removeRunDirWithDockerFallback,
  resolveDevnetRunDir,
  resolveDevnetWorktreeDir,
  runVerifyPr,
  sampleProcMemory,
  syncDevnetWorktree,
  UsageError,
  validateOfflinePostgresEnv,
} from "./verify-pr.mjs";

const REPO_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..");

for (const key of Object.keys(process.env)) {
  if (key.startsWith("GIT_")) delete process.env[key];
}

const git = (cwd, args) => {
  const res = spawnSync("git", args, {
    cwd,
    env: cleanGitEnv(),
    encoding: "utf8",
  });
  assert.equal(res.status, 0, `git ${args.join(" ")} failed: ${res.stderr}`);
  return res.stdout;
};

const sampleBenchLine = (overrides = {}) =>
  `${BENCH_RECORD_PREFIX}${JSON.stringify({
    suite: "native-validation",
    workload: "stateless-100k",
    operations: 100_000,
    samples: 1,
    durationMs: 446,
    throughput: { value: 224355, unit: "tx/s" },
    latencyMs: { p50: null, p95: null, p99: null },
    memory: { scope: "worker", rssMiB: 512, hwmMiB: 640 },
    target: { metric: "throughput", operator: ">=", value: 30000 },
    status: "passed",
    ...overrides,
  })}`;

const noopLease = async (_resource, action, { env }) => action(env);

const initTestRepo = (t) => {
  const sandbox = mkdtempSync(join(tmpdir(), "verify-pr-wt-"));
  const repo = join(sandbox, "caller");
  const createdWorktrees = [];
  t.after(() => {
    for (const wt of createdWorktrees) {
      if (existsSync(wt)) {
        spawnSync("git", ["worktree", "remove", "--force", wt], {
          cwd: repo,
          env: cleanGitEnv(),
        });
      }
    }
    rmSync(sandbox, { recursive: true, force: true });
  });
  mkdirSync(join(repo, "demo/midgard-core/src"), { recursive: true });
  mkdirSync(join(repo, "demo/midgard-validation/src"), { recursive: true });
  mkdirSync(join(repo, "demo/vendor"), { recursive: true });
  mkdirSync(join(repo, "onchain/plutarch/src/Midgard/Env"), {
    recursive: true,
  });
  git(repo, ["-c", "init.defaultBranch=main", "init", "--quiet"]);
  writeFileSync(
    join(repo, "demo/package.json"),
    JSON.stringify({ name: "midgard-demo", private: true }),
  );
  writeFileSync(
    join(repo, "demo/midgard-core/package.json"),
    JSON.stringify({ name: "@al-ft/midgard-core" }),
  );
  writeFileSync(
    join(repo, "demo/midgard-validation/package.json"),
    JSON.stringify({
      name: "@al-ft/midgard-validation",
      midgardTasks: {
        build: { steps: [{ command: ["tsup"] }], outputs: ["dist", "vendor"] },
      },
    }),
  );
  writeFileSync(
    join(repo, "demo/midgard-core/src/a.ts"),
    "export const a = 1;\n",
  );
  writeFileSync(
    join(repo, "demo/midgard-core/src/old.ts"),
    "export const old = 1;\n",
  );
  writeFileSync(
    join(repo, "demo/midgard-core/src/generated-deployment-profiles.ts"),
    'export const PROFILE = "preprod-testing";\n',
  );
  writeFileSync(join(repo, "demo/vendor/mpf-1.3.1.tgz"), "tarball-v1\n");
  git(repo, ["add", "--all"]);
  git(repo, [
    "-c",
    "user.name=Test",
    "-c",
    "user.email=test@example.com",
    "commit",
    "--quiet",
    "-m",
    "init",
  ]);
  return {
    sandbox,
    repo,
    trackWorktree: (wt) => {
      createdWorktrees.push(wt);
      return wt;
    },
  };
};

describe("parseArgs", () => {
  test("uses pre-pr defaults and parses space, equals, and boolean forms", () => {
    const defaults = parseArgs([]);
    assert.equal(defaults.mode, "pre-pr");
    assert.equal(defaults.families, DEFAULT_FAMILIES);
    assert.equal(defaults.benchOnly, false);
    assert.equal(defaults.dryRun, false);

    const opts = parseArgs([
      "--mode",
      "release",
      "--skip-plutarch=true",
      "--skip-devnet=false",
      "--skip-bench=0",
      "--families=invalidSignature, doubleSpend",
      "--shards",
      "6",
      "--memory-budget-gb=32.5",
      "--devnet-worktree=/home/dev/.cache/custom-wt",
      "--list=1",
      "--json",
    ]);
    assert.equal(opts.mode, "release");
    assert.equal(opts.skipPlutarch, true);
    assert.equal(opts.skipDevnet, false);
    assert.equal(opts.skipBench, false);
    assert.equal(opts.families, "invalidSignature,doubleSpend");
    assert.equal(opts.shards, 6);
    assert.equal(opts.memoryBudgetGb, 32.5);
    assert.equal(opts.devnetWorktree, "/home/dev/.cache/custom-wt");
    assert.equal(opts.dryRun, true);
    assert.equal(opts.json, true);
  });

  test("rejects invalid arguments with UsageError", () => {
    for (const bad of [
      ["--mode", "invalid"],
      ["--shards", "0"],
      ["--shards", "2.5"],
      ["--memory-budget-gb", "-4"],
      ["--families", " , "],
      ["--skip-devnet=maybe"],
      ["--json="],
      ["--bench-only", "--skip-bench"],
      ["--unknown"],
    ]) {
      assert.throws(() => parseArgs(bad), UsageError, bad.join(" "));
    }
  });
});

describe("computeResourcePlan & buildPlan invariants", () => {
  test("scales concurrency and release shards down to 1 on constrained hosts", () => {
    const tiny = computeResourcePlan({
      availableRamGb: 8,
      cpus: 4,
      devnetEnabled: true,
    });
    assert.equal(tiny.shards, 1);
    assert.equal(tiny.typecheckConcurrency, 1);
    assert.equal(tiny.lintConcurrency, 1);
    assert.equal(tiny.devnetBuildWorkers, 1);
    assert.equal(tiny.devnetReserveGb, tiny.phase1BudgetGb);

    const mid = computeResourcePlan({
      availableRamGb: 24,
      cpus: 32,
      devnetEnabled: false,
    });
    assert.equal(mid.devnetReserveGb, 0);
    assert.equal(mid.shards, 4);

    assert.throws(
      () =>
        buildPlan(
          parseArgs([
            "--mode",
            "quick",
            "--memory-budget-gb",
            "2",
            "--skip-plutarch",
          ]),
          { root: REPO_ROOT, cpus: 32 },
        ),
      /one mg-challenger worker/u,
    );
  });

  test("covers every testable demo workspace package and keeps suite worker/env wiring aligned with package configs", () => {
    const plan = buildPlan(parseArgs(["--mode", "quick"]), {
      root: REPO_ROOT,
      availableRamGb: 32,
      cpus: 16,
      hasCabal: true,
      pid: 100,
      homeDir: "/home/dev",
    });
    const { track2, track3 } = plan.phases.phase1;
    assert.ok(track3.length > 0);
    const expectedPackages = workspacePackages(REPO_ROOT)
      .filter((pkg) => pkg.scripts?.test)
      .map((pkg) => pkg.name)
      .sort();
    assert.deepEqual(track3.map((s) => s.pkg).sort(), expectedPackages);

    const tools = track3.find((s) => s.pkg === "midgard-node-tools");
    assert.equal(tools.env.MIDGARD_NODE_TOOLS_FORKS, String(tools.workers));
    assert.equal(tools.env.MIDGARD_NODE_TEST_FORKS, undefined);

    const validation = track3.find(
      (s) => s.pkg === "@al-ft/midgard-validation",
    );
    assert.equal(validation.env.VITEST_MAX_WORKERS, undefined);
    assert.equal(validation.argv.includes("--maxWorkers"), false);
    assert.equal(
      validation.env.MIDGARD_TEST_MAX_FORKS,
      String(validation.workers),
    );

    const challenger = track3.find((s) => s.pkg === "mg-challenger");
    assert.equal(challenger.env.MIDGARD_WATCHER_FORKS, undefined);
    assert.equal(challenger.argv.includes("--maxWorkers"), false);

    const testSupport = track3.find(
      (s) => s.pkg === "@al-ft/midgard-test-support",
    );
    assert.ok(
      testSupport.argv.includes(
        `--test-concurrency=${String(testSupport.workers)}`,
      ),
    );
    assert.ok(testSupport.argv.includes("tests/*.test.mjs"));

    const typecheck = track2.find((s) => s.id === "static:typecheck");
    assert.ok(
      typecheck.argv.includes(
        `--workspace-concurrency=${String(plan.resources.typecheckConcurrency)}`,
      ),
    );

    // Every single planned Phase 1 step fits within host CPU and RAM bounds.
    for (const step of [...track2, ...track3]) {
      assert.ok(step.workers >= 1 && step.workers <= plan.resources.cpus);
      assert.ok(step.ramGb <= plan.resources.phase1BudgetGb);
    }
  });

  test("bench-only prepares both native crates and pins sequencer fast bench to check/no-write", () => {
    const plan = buildPlan(parseArgs(["--bench-only"]), {
      root: REPO_ROOT,
      availableRamGb: 24,
      cpus: 16,
      pid: 103,
      homeDir: "/home/dev",
    });
    assert.deepEqual(
      plan.phases.phase0.map((s) => s.id),
      [
        "prep:blueprint",
        "prep:native:@al-ft/midgard-validation",
        "prep:native:@al-ft/midgard-mpf-native",
      ],
    );
    const seqBench = plan.phases.phase2.find(
      (s) => s.id === "bench:sequencer-fast",
    );
    assert.equal(seqBench.env.SUBMIT_CHECK_BENCH_VARIANT, "check");
    assert.equal(seqBench.env.BENCH_NO_WRITE, "1");
    assert.ok(seqBench.unsetEnv.includes("SUBMIT_CHECK_BENCH_SHAPE"));
  });

  test("release mode configures graceful sharded teardown and shares devnet:down argv helper", () => {
    const plan = buildPlan(
      parseArgs(["--mode", "release", "--shards", "3", "--skip-plutarch"]),
      {
        root: "/home/dev/midgard",
        availableRamGb: 32,
        cpus: 16,
        pid: 104,
        homeDir: "/home/dev",
      },
    );
    const releaseStep = plan.phases.phase3[0];
    assert.equal(releaseStep.id, "release:watcher-journeys-sharded");
    assert.equal(releaseStep.argv[0], "node");
    assert.equal(
      releaseStep.argv[2],
      "devnet/watcher-journeys/run-sharded-journeys.main.ts",
    );
    assert.equal(
      releaseStep.cwd,
      join(plan.devnetWorktreeDir, "demo/midgard-node-tools"),
    );
    assert.equal(releaseStep.killGraceMs, 30_000);
    assert.equal(releaseStep.gracefulPidSignal, true);
    assert.deepEqual(
      plan.phases.phase1.track1Teardown,
      buildDevnetDownStep(plan.devnetRunDir, plan.devnetWorktreeDir, {
        includeL1: true,
      }),
    );
  });
});

describe("devnet paths, worktree ownership & sync", () => {
  test("derives short non-/tmp run dir and rejects symlinked /tmp or caller-root overrides", (t) => {
    const dir = resolveDevnetRunDir("/home/dev/midgard", {
      pid: 4242,
      homeDir: "/home/dev",
    });
    assert.equal(dir, "/home/dev/midgard/artifacts/vpr-4242");
    assert.ok(
      Buffer.byteLength(`${dir}/cardano/ipc/node.socket`, "utf8") <= 100,
    );

    const deepDir = resolveDevnetRunDir(
      "/home/dev/very/deeply/nested/workspace/directory/that/overflows/sun/path/midgard",
      { pid: 9999, homeDir: "/home/dev" },
    );
    assert.equal(deepDir, "/home/dev/.cache/vpr-9999");

    const scratch = mkdtempSync(join(tmpdir(), "verify-pr-symlink-"));
    t.after(() => rmSync(scratch, { recursive: true, force: true }));
    const fakeCheckout = join(scratch, "checkout");
    const checkoutAlias = join(scratch, "checkout-alias");
    mkdirSync(fakeCheckout, { recursive: true });
    symlinkSync(fakeCheckout, checkoutAlias);

    assert.throws(
      () => resolveDevnetWorktreeDir(fakeCheckout, { override: checkoutAlias }),
      UsageError,
      "symlink alias to caller checkout must be refused",
    );
    assert.throws(
      () =>
        resolveDevnetWorktreeDir("/home/dev/midgard", {
          override: "/tmp/bad-wt",
        }),
      UsageError,
    );
  });

  test("excludes generated package outputs while preserving demo/vendor tarballs", () => {
    assert.equal(
      isExcludedWorktreeSyncPath(
        "demo/vendor/mpf-1.3.1-midgard.1.tgz",
        REPO_ROOT,
      ),
      false,
    );
    assert.equal(
      isExcludedWorktreeSyncPath(
        "demo/midgard-validation/vendor/merkle-patricia-forestry/index.js",
        REPO_ROOT,
      ),
      true,
    );
    assert.equal(
      isExcludedWorktreeSyncPath("demo/mg-node/dist/cli.js", REPO_ROOT),
      true,
    );
    assert.equal(
      isExcludedWorktreeSyncPath(
        "demo/midgard-mpf-native/native/target/release/bin",
        REPO_ROOT,
      ),
      true,
    );
    assert.equal(
      isExcludedWorktreeSyncPath("onchain/plutarch/plutus.json", REPO_ROOT),
      true,
    );
    assert.equal(
      isExcludedWorktreeSyncPath("demo/midgard-core/src/index.ts", REPO_ROOT),
      false,
    );
  });

  test("distinguishes git copy (C) from rename (R) in porcelain-z parsing", () => {
    const copied = parseGitStatusPorcelainZ("C  new-copy.ts\0original.ts\0");
    assert.deepEqual(copied, ["new-copy.ts"]);

    const renamed = parseGitStatusPorcelainZ("R  moved.ts\0old.ts\0");
    assert.deepEqual(renamed.sort(), ["moved.ts", "old.ts"]);
  });

  test("refuses unowned directories, branch worktrees, and detached worktrees without a valid manifest before mutating", (t) => {
    const { sandbox, repo, trackWorktree } = initTestRepo(t);

    // 1. Plain existing directory (not a worktree).
    const plainDir = join(sandbox, "plain-existing");
    mkdirSync(plainDir, { recursive: true });
    writeFileSync(join(plainDir, "user-file.txt"), "keep me\n");
    assert.throws(
      () => syncDevnetWorktree({ root: repo, worktreeDir: plainDir }),
      /not a detached verify-pr-owned worktree/u,
    );
    assert.equal(
      readFileSync(join(plainDir, "user-file.txt"), "utf8"),
      "keep me\n",
    );

    // 2. Registered sibling branch worktree with uncommitted edits.
    const siblingWt = trackWorktree(join(sandbox, "sibling-branch"));
    git(repo, ["worktree", "add", "-b", "feature/wip", siblingWt]);
    writeFileSync(
      join(siblingWt, "demo/midgard-core/src/a.ts"),
      "export const a = 999;\n",
    );
    assert.throws(
      () => syncDevnetWorktree({ root: repo, worktreeDir: siblingWt }),
      /not a detached verify-pr-owned worktree/u,
    );
    assert.equal(
      readFileSync(join(siblingWt, "demo/midgard-core/src/a.ts"), "utf8"),
      "export const a = 999;\n",
    );

    // 3. Detached worktree missing `.verify-pr-sync.json` manifest.
    const unownedDetached = trackWorktree(join(sandbox, "unowned-detached"));
    git(repo, ["worktree", "add", "--detach", unownedDetached, "HEAD"]);
    writeFileSync(
      join(unownedDetached, "demo/midgard-core/src/a.ts"),
      "export const a = 777;\n",
    );
    assert.throws(
      () => syncDevnetWorktree({ root: repo, worktreeDir: unownedDetached }),
      /not a detached verify-pr-owned worktree/u,
    );
    assert.equal(
      readFileSync(join(unownedDetached, "demo/midgard-core/src/a.ts"), "utf8"),
      "export const a = 777;\n",
    );
  });

  test("syncs recreated staged-deletions, renames, demo/vendor tarballs, and skips validation vendor + dist without pruning other worktrees", (t) => {
    const { sandbox, repo, trackWorktree } = initTestRepo(t);
    const wt = trackWorktree(join(sandbox, "cached-wt"));

    // Stage deletion of a.ts, then recreate a.ts as untracked with new content.
    git(repo, ["rm", "--quiet", "demo/midgard-core/src/a.ts"]);
    writeFileSync(
      join(repo, "demo/midgard-core/src/a.ts"),
      "export const a = 42;\n",
    );
    // Rename old.ts -> moved.ts.
    git(repo, [
      "mv",
      "demo/midgard-core/src/old.ts",
      "demo/midgard-core/src/moved.ts",
    ]);
    // Update demo/vendor tarball (source!) and write generated validation vendor + dist (excluded!).
    writeFileSync(join(repo, "demo/vendor/mpf-1.3.1.tgz"), "tarball-v2\n");
    mkdirSync(join(repo, "demo/midgard-validation/vendor"), {
      recursive: true,
    });
    writeFileSync(
      join(repo, "demo/midgard-validation/vendor/generated.js"),
      "gen\n",
    );
    mkdirSync(join(repo, "demo/midgard-core/dist"), { recursive: true });
    writeFileSync(join(repo, "demo/midgard-core/dist/index.js"), "built\n");

    // Register a separate prunable worktree and verify sync never prunes it.
    const unrelated = join(sandbox, "prunable-other");
    git(repo, ["worktree", "add", "--detach", unrelated, "HEAD"]);
    rmSync(unrelated, { recursive: true, force: true });
    const listBefore = git(repo, ["worktree", "list", "--porcelain"]);
    assert.ok(listBefore.includes(unrelated));

    const first = syncDevnetWorktree({ root: repo, worktreeDir: wt });
    assert.equal(first.created, true);
    assert.equal(
      readFileSync(join(wt, "demo/midgard-core/src/a.ts"), "utf8"),
      "export const a = 42;\n",
      "staged deletion recreated as untracked must survive sync",
    );
    assert.equal(existsSync(join(wt, "demo/midgard-core/src/old.ts")), false);
    assert.equal(
      readFileSync(join(wt, "demo/midgard-core/src/moved.ts"), "utf8"),
      "export const old = 1;\n",
    );
    assert.equal(
      readFileSync(join(wt, "demo/vendor/mpf-1.3.1.tgz"), "utf8"),
      "tarball-v2\n",
      "demo/vendor tarball must be synced",
    );
    assert.equal(
      existsSync(join(wt, "demo/midgard-validation/vendor/generated.js")),
      false,
      "declared package output demo/midgard-validation/vendor must be excluded",
    );
    assert.equal(
      existsSync(join(wt, "demo/midgard-core/dist/index.js")),
      false,
    );
    assert.ok(
      git(repo, ["worktree", "list", "--porcelain"]).includes(unrelated),
      "syncDevnetWorktree must not run repo-wide git worktree prune",
    );

    // Re-syncing an owned worktree after reverting edits restores clean files
    // while keeping local-devnet-testing generated profile overrides intact.
    writeFileSync(
      join(wt, "demo/midgard-core/src/generated-deployment-profiles.ts"),
      'export const PROFILE = "local-devnet-testing";\n',
    );
    git(repo, ["reset", "--hard", "HEAD", "--quiet"]);
    const second = syncDevnetWorktree({ root: repo, worktreeDir: wt });
    assert.equal(second.created, false);
    assert.equal(
      readFileSync(join(wt, "demo/midgard-core/src/a.ts"), "utf8"),
      "export const a = 1;\n",
    );
    assert.equal(existsSync(join(wt, "demo/midgard-core/src/old.ts")), true);
    assert.equal(existsSync(join(wt, "demo/midgard-core/src/moved.ts")), false);
    assert.equal(
      readFileSync(
        join(wt, "demo/midgard-core/src/generated-deployment-profiles.ts"),
        "utf8",
      ),
      'export const PROFILE = "local-devnet-testing";\n',
    );
  });
});

describe("sampleProcMemory & Docker cleanup fallback", () => {
  test("sums descendant VmRSS on Linux and reports unavailable child RSS as null on non-Linux", () => {
    const files = {
      "/proc/100/stat": "100 (node) S 1 100 100 0 -1",
      "/proc/100/status": "Name:\tnode\nVmRSS:\t102400 kB\n",
      "/proc/101/stat": "101 (vitest worker) S 100 100 100 0 -1",
      "/proc/101/status": "Name:\tvitest\nVmRSS:\t204800 kB\n",
      "/proc/102/stat": "102 (cargo) S 101 100 100 0 -1",
      "/proc/102/status": "Name:\tcargo\nVmRSS:\t51200 kB\n",
      "/proc/meminfo":
        "MemTotal:       62914560 kB\nMemAvailable:   31457280 kB\n",
    };
    const linuxSnap = sampleProcMemory({
      rootPids: [100, 101],
      readDir: () => ["100", "101", "102", "self"],
      readFile: (path) => files[path],
    });
    assert.equal(linuxSnap.rssMiBByRoot.get(100), 350);
    assert.equal(linuxSnap.rssMiBByRoot.get(101), 250);
    assert.equal(linuxSnap.hostUsedGiB, 30);
    assert.equal(linuxSnap.hostAvailGiB, 30);

    const nonLinuxSnap = sampleProcMemory({
      rootPids: [process.pid, 999999],
      readDir: () => {
        throw new Error("ENOENT");
      },
    });
    assert.equal(typeof nonLinuxSnap.rssMiBByRoot.get(process.pid), "number");
    assert.equal(nonLinuxSnap.rssMiBByRoot.get(999999), null);
  });

  test("validates offline POSTGRES_PORT and falls back to docker alpine on EACCES cleanup", () => {
    assert.equal(validateOfflinePostgresEnv({}), null);
    assert.equal(validateOfflinePostgresEnv({ POSTGRES_PORT: "5433" }), null);
    assert.match(
      validateOfflinePostgresEnv({ POSTGRES_PORT: "55433" }),
      /live devnet stack port/u,
    );
    assert.match(
      validateOfflinePostgresEnv({ POSTGRES_PORT: "5432" }),
      /away from the test server on 5433/u,
    );

    let rmCalls = 0;
    const dockerCalls = [];
    const res = removeRunDirWithDockerFallback("/home/dev/.cache/vpr-55", {
      rmFn: () => {
        rmCalls += 1;
        if (rmCalls === 1) {
          const err = new Error("permission denied");
          err.code = "EACCES";
          throw err;
        }
      },
      hasDockerFn: () => true,
      spawnSyncFn: (cmd, args) => {
        dockerCalls.push([cmd, ...args]);
        return { status: 0 };
      },
    });
    assert.deepEqual(res, { removed: true, usedDockerFallback: true });
    assert.equal(rmCalls, 2);
    assert.equal(dockerCalls.length, 1);
  });
});

describe("runVerifyPr env hygiene, scheduling, gating & scorecard", () => {
  test("sanitizes blueprint/fork overrides and maps PGPORT=5433 onto prep:postgres despite ambient PGPORT=5432", async () => {
    const plan = buildPlan(parseArgs(["--mode", "quick", "--skip-plutarch"]), {
      root: REPO_ROOT,
      availableRamGb: 24,
      cpus: 16,
    });
    const seenById = new Map();
    const outcome = await runVerifyPr(plan, {
      root: REPO_ROOT,
      env: {
        PGPORT: "5432",
        PGHOST: "10.0.0.9",
        MIDGARD_TEST_TIER: "fast",
        MIDGARD_SKIP_DB_TESTS: "1",
        MIDGARD_REAL_BLUEPRINT_PATH: "/stale/custom/plutus.json",
        MIDGARD_FAULT_PROOF_FORKS: "99",
        MIDGARD_VALIDATION_FORKS: "99",
        MIDGARD_NODE_TOOLS_FORKS: "99",
        MIDGARD_NODE_TEST_FORKS: "99",
        MIDGARD_WATCHER_FORKS: "99",
        VITEST_MAX_WORKERS: "99",
        MIDGARD_TEST_DATABASE_PREFIX: "shared_bad",
        SUBMIT_CHECK_BENCH_SHAPE: "1/2",
        SUBMIT_CHECK_BENCH_VARIANT: "twoDecodes",
      },
      say: () => {},
      checkPostgres: async () => false,
      ensureBlueprintFn: async () => ({ action: "none" }),
      checkNativeFn: () => ({ status: "fresh" }),
      runCommand: async (step, { env }) => {
        seenById.set(step.id, env);
        return {
          exitCode: 0,
          durationMs: 1,
          peakRssMiB: 64,
          ...(step.captureBench
            ? { stdout: sampleBenchLine({ suite: step.id }) }
            : {}),
        };
      },
    });
    assert.equal(outcome.exitCode, 0);

    const pgEnv = seenById.get("prep:postgres");
    assert.equal(pgEnv.PGPORT, "5433");
    assert.equal(pgEnv.PGHOST, "127.0.0.1");
    assert.equal(pgEnv.PGUSER, "postgres");
    assert.equal(pgEnv.PGPASSWORD, "postgres");
    assert.equal(pgEnv.PGDATABASE, "postgres");

    const seqBenchEnv = seenById.get("bench:sequencer-fast");
    assert.equal(seqBenchEnv.SUBMIT_CHECK_BENCH_VARIANT, "check");
    assert.equal(seqBenchEnv.SUBMIT_CHECK_BENCH_SHAPE, undefined);
    assert.equal(seqBenchEnv.BENCH_NO_WRITE, "1");

    for (const [id, env] of seenById) {
      assert.equal(env.MIDGARD_REAL_BLUEPRINT_PATH, undefined, id);
      assert.equal(env.MIDGARD_SKIP_DB_TESTS, undefined, id);
      assert.equal(env.MIDGARD_TEST_DATABASE_PREFIX, undefined, id);
      assert.equal(env.MIDGARD_TEST_TIER, "all", id);
      if (id !== "ts:midgard-fault-proofs") {
        assert.equal(env.MIDGARD_FAULT_PROOF_FORKS, undefined, id);
      }
      if (id !== "ts:midgard-node-tools") {
        assert.equal(env.MIDGARD_NODE_TOOLS_FORKS, undefined, id);
      }
      if (id !== "ts:mg-sequencer") {
        assert.equal(env.MIDGARD_NODE_TEST_FORKS, undefined, id);
      }
      assert.equal(env.MIDGARD_VALIDATION_FORKS, undefined, id);
      assert.equal(env.MIDGARD_WATCHER_FORKS, undefined, id);
    }
  });

  test("bounds peak admitted CPU workers and RAM across all tracks on constrained and large hosts", async () => {
    const nextTurn = () => new Promise((done) => setImmediate(done));
    for (const [label, availableRamGb, cpus] of [
      ["8 vCPU / 32 GiB", 32, 8],
      ["4 vCPU / 8 GiB", 8, 4],
      ["32 vCPU / 32 GiB", 32, 32],
    ]) {
      const plan = buildPlan(
        parseArgs(["--mode", "pre-pr", "--skip-plutarch"]),
        {
          root: "/home/dev/midgard",
          availableRamGb,
          cpus,
          pid: 700,
          homeDir: "/home/dev",
        },
      );

      let activeWorkers = 0;
      let peakWorkers = 0;
      let activeGb = 0;
      let peakGb = 0;
      let activePhase1 = 0;
      let benchOverlap = false;
      let devnetActive = false;
      let track1Workers = 0;
      let maxConcurrentSteps = 0;
      const activeSteps = new Set();

      const outcome = await runVerifyPr(plan, {
        root: "/home/dev/midgard",
        say: () => {},
        checkPostgres: async () => true,
        ensureBlueprintFn: async () => ({ action: "none" }),
        checkNativeFn: () => ({ status: "fresh" }),
        syncDevnetWorktreeFn: async ({ worktreeDir }) => ({
          created: false,
          headSha: "a".repeat(40),
          worktreeDir,
          copiedCount: 0,
        }),
        withWorktreeLeaseFn: noopLease,
        hasWorktreeNodeModules: () => true,
        hasWorktreeDevnetDist: () => true,
        hasRunEnv: () => true,
        cleanupDir: () => {},
        runCommand: async (step) => {
          const isTrack1 = step.track === "track1:devnet";
          if (step.phase === "phase1") {
            activePhase1 += 1;
            activeSteps.add(step.id);
            maxConcurrentSteps = Math.max(maxConcurrentSteps, activeSteps.size);
            if (isTrack1) {
              if (!devnetActive) {
                devnetActive = true;
                track1Workers = plan.resources.devnetBuildWorkers;
                activeWorkers += track1Workers;
                activeGb += plan.resources.devnetReserveGb;
              }
            } else {
              activeWorkers += step.workers ?? 1;
              activeGb += step.ramGb ?? 0;
            }
            peakWorkers = Math.max(peakWorkers, activeWorkers);
            peakGb = Math.max(peakGb, activeGb);
          }
          if (step.phase === "phase2" && activePhase1 > 0) {
            benchOverlap = true;
          }
          await nextTurn();
          if (
            step.id === "ts:midgard-fault-proofs" ||
            step.id === "static:typecheck"
          ) {
            await nextTurn();
          }
          if (step.phase === "phase1") {
            activePhase1 -= 1;
            activeSteps.delete(step.id);
            if (isTrack1) {
              if (step.id === "devnet:up") {
                const delta =
                  track1Workers - plan.resources.devnetRuntimeWorkers;
                activeWorkers -= delta;
                track1Workers = plan.resources.devnetRuntimeWorkers;
              }
              if (step.id === "devnet:down") {
                activeWorkers -= track1Workers;
                activeGb -= plan.resources.devnetReserveGb;
                devnetActive = false;
                track1Workers = 0;
              }
            } else {
              activeWorkers -= step.workers ?? 1;
              activeGb -= step.ramGb ?? 0;
            }
          }
          return {
            exitCode: 0,
            durationMs: 2,
            peakRssMiB: 128,
            ...(step.captureBench
              ? { stdout: sampleBenchLine({ suite: step.id }) }
              : {}),
          };
        },
      });

      assert.equal(outcome.exitCode, 0, label);
      assert.equal(
        benchOverlap,
        false,
        `${label}: Phase 2 must wait for Phase 1`,
      );
      assert.ok(
        peakWorkers <= plan.resources.cpus,
        `${label}: peak admitted workers ${String(peakWorkers)} exceeded cpus ${String(plan.resources.cpus)}`,
      );
      assert.ok(
        peakGb <= plan.resources.phase1BudgetGb + 1e-6,
        `${label}: peak admitted RAM ${String(peakGb)} exceeded budget ${String(plan.resources.phase1BudgetGb)}`,
      );
      if (cpus === 32 && availableRamGb === 32) {
        assert.ok(
          maxConcurrentSteps >= 3,
          "32 vCPU / 32 GiB host should overlap devnet, static checks, and TS suites",
        );
      }
    }
  });

  test("gates Phase 2 on devnet:down success and Phase 3 on worktree sync + devnet:down while continuing benchmarks after journey failure", async () => {
    // 1. Ordinary journey failure with passing teardown -> benchmarks STILL run!
    {
      const plan = buildPlan(
        parseArgs(["--mode", "pre-pr", "--skip-plutarch"]),
        {
          root: "/home/dev/midgard",
          availableRamGb: 32,
          cpus: 16,
          pid: 801,
          homeDir: "/home/dev",
        },
      );
      const executed = [];
      const cleaned = [];
      const outcome = await runVerifyPr(plan, {
        root: "/home/dev/midgard",
        say: () => {},
        checkPostgres: async () => true,
        ensureBlueprintFn: async () => ({ action: "none" }),
        checkNativeFn: () => ({ status: "fresh" }),
        syncDevnetWorktreeFn: async ({ worktreeDir }) => ({
          created: false,
          headSha: "a".repeat(40),
          worktreeDir,
          copiedCount: 0,
        }),
        withWorktreeLeaseFn: noopLease,
        hasWorktreeNodeModules: () => true,
        hasWorktreeDevnetDist: () => true,
        hasRunEnv: () => true,
        cleanupDir: (dir) => cleaned.push(dir),
        runCommand: async (step) => {
          executed.push(step.id);
          if (step.id === "devnet:journey") {
            return {
              exitCode: 1,
              durationMs: 2,
              peakRssMiB: 64,
              note: "journey fail",
            };
          }
          return {
            exitCode: 0,
            durationMs: 2,
            peakRssMiB: 64,
            ...(step.captureBench
              ? { stdout: sampleBenchLine({ suite: step.id }) }
              : {}),
          };
        },
      });
      assert.equal(outcome.exitCode, 1);
      assert.ok(executed.includes("devnet:down"));
      assert.ok(executed.includes("bench:mpf-1m"));
      assert.equal(cleaned.length, 0, "keeps failed devnet runDir");
    }

    // 2. Failed devnet:down -> BOTH Phase 2 benchmarks and Phase 3 release are skipped!
    {
      const plan = buildPlan(
        parseArgs(["--mode", "release", "--skip-plutarch"]),
        {
          root: "/home/dev/midgard",
          availableRamGb: 32,
          cpus: 16,
          pid: 802,
          homeDir: "/home/dev",
        },
      );
      const executed = [];
      const leases = [];
      const outcome = await runVerifyPr(plan, {
        root: "/home/dev/midgard",
        say: () => {},
        checkPostgres: async () => true,
        ensureBlueprintFn: async () => ({ action: "none" }),
        checkNativeFn: () => ({ status: "fresh" }),
        syncDevnetWorktreeFn: async ({ worktreeDir }) => ({
          created: false,
          headSha: "a".repeat(40),
          worktreeDir,
          copiedCount: 0,
        }),
        withWorktreeLeaseFn: async (resource, action, opts) => {
          leases.push(resource);
          return action(opts.env);
        },
        hasWorktreeNodeModules: () => true,
        hasWorktreeDevnetDist: () => true,
        hasRunEnv: () => true,
        cleanupDir: () => {},
        runCommand: async (step) => {
          executed.push(step.id);
          if (step.id === "devnet:down") {
            return {
              exitCode: 1,
              durationMs: 2,
              peakRssMiB: 64,
              note: "compose stuck",
            };
          }
          return { exitCode: 0, durationMs: 2, peakRssMiB: 64 };
        },
      });
      assert.equal(outcome.exitCode, 1);
      assert.equal(leases.length, 1);
      assert.match(leases[0], /^verify-pr-worktree:/u);
      assert.equal(
        executed.some((id) => id.startsWith("bench:")),
        false,
        "Phase 2 benchmarks must be skipped when devnet:down fails",
      );
      assert.equal(
        executed.includes("release:watcher-journeys-sharded"),
        false,
        "Phase 3 release must be skipped when devnet:down fails",
      );
    }

    // 3. Failed worktree sync -> Phase 3 release is skipped while independent Phase 2 benchmarks still run!
    {
      const plan = buildPlan(
        parseArgs(["--mode", "release", "--skip-plutarch"]),
        {
          root: "/home/dev/midgard",
          availableRamGb: 32,
          cpus: 16,
          pid: 803,
          homeDir: "/home/dev",
        },
      );
      const executed = [];
      const outcome = await runVerifyPr(plan, {
        root: "/home/dev/midgard",
        say: () => {},
        checkPostgres: async () => true,
        ensureBlueprintFn: async () => ({ action: "none" }),
        checkNativeFn: () => ({ status: "fresh" }),
        syncDevnetWorktreeFn: async () => {
          throw new Error("refusing unowned directory");
        },
        withWorktreeLeaseFn: noopLease,
        runCommand: async (step) => {
          executed.push(step.id);
          return {
            exitCode: 0,
            durationMs: 2,
            peakRssMiB: 64,
            ...(step.captureBench
              ? { stdout: sampleBenchLine({ suite: step.id }) }
              : {}),
          };
        },
      });
      assert.equal(outcome.exitCode, 1);
      assert.equal(
        executed.includes("release:watcher-journeys-sharded"),
        false,
        "Phase 3 release must not run on unsynced worktree",
      );
      assert.ok(
        executed.includes("bench:mpf-1m"),
        "Phase 2 benchmarks still run when no devnet containers started",
      );
    }
  });

  test("devnet:down runs without an aborted signal even when cancelled via AbortController", async () => {
    const plan = buildPlan(
      parseArgs(["--mode", "pre-pr", "--skip-bench", "--skip-plutarch"]),
      {
        root: "/home/dev/midgard",
        availableRamGb: 32,
        cpus: 16,
        pid: 804,
        homeDir: "/home/dev",
      },
    );
    const controller = new AbortController();
    let downSawSignal = "NOT_CALLED";
    const outcome = await runVerifyPr(plan, {
      root: "/home/dev/midgard",
      say: () => {},
      signal: controller.signal,
      checkPostgres: async () => true,
      ensureBlueprintFn: async () => ({ action: "none" }),
      checkNativeFn: () => ({ status: "fresh" }),
      syncDevnetWorktreeFn: async ({ worktreeDir }) => ({
        created: false,
        headSha: "a".repeat(40),
        worktreeDir,
        copiedCount: 0,
      }),
      withWorktreeLeaseFn: noopLease,
      hasWorktreeNodeModules: () => true,
      hasWorktreeDevnetDist: () => true,
      hasRunEnv: () => true,
      cleanupDir: () => {},
      runCommand: async (step, { signal }) => {
        if (step.id === "devnet:journey") {
          controller.abort();
          return {
            exitCode: 1,
            durationMs: 2,
            peakRssMiB: 64,
            note: "aborted",
          };
        }
        if (step.id === "devnet:down") {
          downSawSignal = signal;
          return { exitCode: 0, durationMs: 2, peakRssMiB: 32 };
        }
        return { exitCode: 0, durationMs: 1, peakRssMiB: 32 };
      },
    });
    assert.equal(controller.signal.aborted, true);
    assert.equal(downSawSignal, undefined);
    assert.equal(
      outcome.results.find((r) => r.id === "devnet:down")?.status,
      "passed",
    );
  });

  test("fails closed when a passing benchmark emits 0 VERIFY_PR_BENCH records or invalid JSON, and renders Benchmark Scorecard + JSON", async () => {
    const parsed = parseBenchRecords(
      [
        "normal log line",
        `\x1b[32m${sampleBenchLine({
          suite: "mpf-1m",
          workload: "100k-events",
          operations: 400_000,
          durationMs: 1850,
          throughput: { value: 216216, unit: "ops/s" },
          memory: { scope: "owner", rssMiB: 2253, hwmMiB: 2836 },
          breakdownMs: { apply: 657, proof: 13, mutation: 378, promote: 802 },
          target: { metric: "durationMs", operator: "<", value: 2000 },
          status: "passed",
        })}\x1b[0m`,
        sampleBenchLine({
          suite: "mg-node-projection",
          workload: "reads-address",
          operations: 2000,
          samples: 2000,
          durationMs: null,
          throughput: null,
          latencyMs: { p50: 0.02, p95: 0.12, p99: 0.2 },
          memory: { scope: "worker", rssMiB: null, hwmMiB: null },
          target: { metric: "latencyMs.p99", operator: "<", value: 50 },
          status: "passed",
        }),
      ].join("\n"),
      { stepId: "bench:mpf-1m", treePeakRssMiB: 2900 },
    );
    assert.deepEqual(parsed.errors, []);
    assert.equal(parsed.records.length, 2);
    assert.equal(parsed.records[0].memory.treePeakRssMiB, 2900);
    assert.equal(parsed.records[0].breakdownMs.promote, 802);

    const scorecard = formatBenchScorecard(parsed.records);
    assert.match(scorecard, /Benchmark Scorecard/u);
    assert.match(
      scorecard,
      /Workload\s+Throughput\s+Duration\s+p50\/p95\/p99 ms\s+RSS\/HWM MiB\s+Target\s+Result/u,
    );
    assert.match(
      scorecard,
      /mpf-1m\/100k-events\s+216,216 ops\/s\s+1,850 ms\s+-\s+2,253 \/ 2,836\s+<2,000 ms\s+PASS/u,
    );
    assert.match(
      scorecard,
      /mg-node-projection\/reads-address\s+-\s+-\s+0\.020 \/ 0\.120 \/ 0\.200\s+-\s+p99 <50 ms\s+PASS/u,
    );

    // Silent 0-test cargo exit (exits 0 with no VERIFY_PR_BENCH record) must FAIL.
    const plan = buildPlan(parseArgs(["--bench-only"]), {
      root: REPO_ROOT,
      availableRamGb: 24,
      cpus: 16,
    });
    const silentZero = await runVerifyPr(plan, {
      root: REPO_ROOT,
      say: () => {},
      ensureBlueprintFn: async () => ({ action: "none" }),
      checkNativeFn: () => ({ status: "fresh" }),
      runCommand: async (step) => ({
        exitCode: 0,
        durationMs: 10,
        peakRssMiB: 64,
        stdout:
          step.id === "bench:mpf-1m"
            ? "running 0 tests\ntest result: ok. 0 passed;\n"
            : sampleBenchLine({ suite: step.id }),
      }),
    });
    assert.equal(silentZero.exitCode, 1);
    const mpfRes = silentZero.results.find((r) => r.id === "bench:mpf-1m");
    assert.equal(mpfRes.status, "failed");
    assert.match(mpfRes.note, /emitted 0 VERIFY_PR_BENCH record/u);

    // CLI `--json` includes `benchmarks[]` and human stderr includes Benchmark Scorecard.
    let out = "";
    let err = "";
    const code = await main(["--bench-only", "--json"], {
      root: REPO_ROOT,
      availableRamGb: 24,
      cpus: 16,
      stdout: (t) => {
        out += t;
      },
      stderr: (t) => {
        err += t;
      },
      ensureBlueprintFn: async () => ({ action: "none" }),
      checkNativeFn: () => ({ status: "fresh" }),
      runCommand: async (step) => ({
        exitCode: 0,
        durationMs: 10,
        peakRssMiB: 128,
        stdout: sampleBenchLine({ suite: step.id, workload: "default" }),
      }),
    });
    assert.equal(code, 0);
    const jsonOut = JSON.parse(out);
    assert.equal(jsonOut.schema, JSON_SCHEMA);
    assert.equal(jsonOut.benchmarks.length, buildBenchSteps().length);
    assert.match(err, /Benchmark Scorecard/u);
  });

  test("default subprocess runner captures VERIFY_PR_BENCH from real stdout and finalizes spawn errors once", async (t) => {
    const scratch = mkdtempSync(join(tmpdir(), "verify-pr-proc-"));
    t.after(() => rmSync(scratch, { recursive: true, force: true }));
    const benchLine = sampleBenchLine({
      suite: "real-proc",
      workload: "echo",
      durationMs: 12,
    });
    const plan = {
      mode: "bench-only",
      benchOnly: true,
      devnetEnabled: false,
      plutarchEnabled: false,
      benchEnabled: true,
      releaseCampaignEnabled: false,
      resources: computeResourcePlan({
        availableRamGb: 16,
        cpus: 4,
        devnetEnabled: false,
      }),
      devnetRunDir: undefined,
      devnetWorktreeDir: undefined,
      phases: {
        phase0: [],
        phase1: { track1: [], track1Teardown: null, track2: [], track3: [] },
        phase2: [
          {
            id: "bench:real-echo",
            phase: "phase2",
            track: "bench",
            argv: [
              process.execPath,
              "-e",
              `console.log(${JSON.stringify(benchLine)});`,
            ],
            cwd: ".",
            env: {},
            captureBench: true,
            minBenchRecords: 1,
          },
          {
            id: "bench:missing-bin",
            phase: "phase2",
            track: "bench",
            argv: ["nonexistent-verify-pr-binary-xyz-999"],
            cwd: ".",
            env: {},
            captureBench: true,
            minBenchRecords: 1,
          },
        ],
        phase3: [],
      },
    };
    const outcome = await runVerifyPr(plan, {
      root: scratch,
      logDir: join(scratch, "logs"),
      say: () => {},
    });
    assert.equal(outcome.exitCode, 1);
    assert.equal(outcome.results.length, 2);
    assert.equal(outcome.results[0].status, "passed");
    assert.equal(outcome.benchmarks.length, 1);
    assert.equal(outcome.benchmarks[0].suite, "real-proc");
    assert.equal(outcome.results[1].status, "failed");
    assert.equal(outcome.results[1].exitCode, 1);
    assert.match(outcome.results[1].note ?? "", /ENOENT/u);
  });
});

describe("CLI dry-run & formatting", () => {
  test("dry-run emits JSON plan and human plan text without running commands", async () => {
    let out = "";
    let err = "";
    const code = await main(
      ["--mode", "pre-pr", "--dry-run", "--json", "--memory-budget-gb", "32"],
      {
        root: "/home/dev/midgard",
        cpus: 16,
        hasCabal: true,
        stdout: (t) => {
          out += t;
        },
        stderr: (t) => {
          err += t;
        },
      },
    );
    assert.equal(code, 0);
    assert.equal(err, "");
    const parsed = JSON.parse(out);
    assert.equal(parsed.schema, JSON_SCHEMA);
    assert.equal(parsed.dryRun, true);
    assert.equal(parsed.plan.mode, "pre-pr");

    const planText = formatPlanText(parsed.plan);
    assert.match(planText, /verify-pr plan \(mode=pre-pr/u);
    assert.match(planText, /Benchmarks \(uncontended\):/u);
    assert.equal(formatDuration(450), "450ms");
    assert.equal(formatDuration(12_300), "12.3s");
    assert.equal(formatDuration(125_000), "2m05s");

    const table = formatSummaryTable(
      [
        {
          track: "bench",
          id: "bench:mpf-1m",
          status: "passed",
          durationMs: 4200,
          peakRssMiB: null,
        },
        {
          track: "track2:native-static",
          id: "static:lint",
          status: "failed",
          durationMs: 12000,
          peakRssMiB: 1024,
          logPath: "/repo/artifacts/static_lint.log",
        },
      ],
      {
        totalDurationMs: 16200,
        memory: {
          overallPeakRssMiB: 1024,
          hostPeakUsedGiB: 28.4,
          hostMinAvailGiB: 32.1,
        },
      },
    );
    assert.match(table, /bench:mpf-1m\s+PASSED\s+4\.2s\s+-/u);
    assert.match(table, /static:lint\s+FAILED.*static_lint\.log/u);
    assert.match(table, /verify-pr FAILED: 1 passed, 1 failed, 0 skipped/u);
  });
});
