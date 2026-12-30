import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, test } from "node:test";

import {
  buildBenchSteps,
  buildPlan,
  computeResourcePlan,
  DEFAULT_FAMILIES,
  formatDuration,
  formatPlanText,
  formatSummaryTable,
  isExcludedWorktreeSyncPath,
  JSON_SCHEMA,
  main,
  parseArgs,
  removeRunDirWithDockerFallback,
  resolveDevnetRunDir,
  resolveDevnetWorktreeDir,
  runVerifyPr,
  sampleProcMemory,
  syncDevnetWorktree,
  UsageError,
  validateOfflinePostgresEnv,
} from "./verify-pr.mjs";

const cleanGitEnv = () => {
  const env = { ...process.env };
  for (const key of Object.keys(env)) {
    if (key.startsWith("GIT_")) delete env[key];
  }
  return env;
};

const git = (cwd, args) => {
  const res = spawnSync("git", args, {
    cwd,
    env: cleanGitEnv(),
    encoding: "utf8",
  });
  assert.equal(res.status, 0, `git ${args.join(" ")} failed: ${res.stderr}`);
  return res.stdout;
};

describe("parseArgs", () => {
  test("uses pre-pr defaults", () => {
    const opts = parseArgs([]);
    assert.equal(opts.mode, "pre-pr");
    assert.equal(opts.benchOnly, false);
    assert.equal(opts.skipDevnet, false);
    assert.equal(opts.skipBench, false);
    assert.equal(opts.skipPlutarch, false);
    assert.equal(opts.families, DEFAULT_FAMILIES);
    assert.equal(opts.shards, undefined);
    assert.equal(opts.memoryBudgetGb, undefined);
    assert.equal(opts.devnetWorktree, undefined);
    assert.equal(opts.dryRun, false);
    assert.equal(opts.json, false);
  });

  test("parses all supported flags in space and equals forms, including boolean =true|false", () => {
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

  test("rejects invalid arguments and malformed boolean switches with UsageError", () => {
    assert.throws(() => parseArgs(["--mode", "invalid"]), UsageError);
    assert.throws(() => parseArgs(["--shards", "0"]), UsageError);
    assert.throws(() => parseArgs(["--shards", "2.5"]), UsageError);
    assert.throws(() => parseArgs(["--memory-budget-gb", "-4"]), UsageError);
    assert.throws(() => parseArgs(["--families", " , "]), UsageError);
    assert.throws(() => parseArgs(["--skip-devnet=maybe"]), UsageError);
    assert.throws(() => parseArgs(["--json="]), UsageError);
    assert.throws(
      () => parseArgs(["--bench-only", "--skip-bench"]),
      UsageError,
    );
    assert.throws(() => parseArgs(["--unknown"]), UsageError);
  });
});

describe("computeResourcePlan", () => {
  test("reserves RAM for overlapping tracks and honors explicit shards", () => {
    const tight = computeResourcePlan({
      availableRamGb: 12,
      cpus: 32,
      devnetEnabled: true,
      requestedShards: 3,
    });
    assert.equal(tight.phase1BudgetGb, 6);
    assert.equal(tight.devnetReserveGb, 6);
    assert.equal(tight.shards, 3);
    const mid = computeResourcePlan({
      availableRamGb: 24,
      cpus: 32,
      devnetEnabled: false,
    });
    assert.equal(mid.devnetReserveGb, 0);
    assert.equal(mid.shards, 4);
  });

  test("charges 2.5 GiB per challenger fork and respects CPU and package ceilings", () => {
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
          {
            root: "/home/dev/midgard",
            cpus: 32,
          },
        ),
      /one mg-challenger worker/,
    );
    for (const [availableRamGb, cpus, expected] of [
      [45, 32, 8],
      [24, 32, 7],
      [12, 32, 2],
      [8, 32, 1],
      [45, 4, 2],
    ]) {
      const plan = buildPlan(parseArgs(["--skip-plutarch"]), {
        root: "/home/dev/midgard",
        availableRamGb,
        cpus,
      });
      const challenger = plan.phases.phase1.track3.find(
        (s) => s.id === "ts:mg-challenger",
      );
      assert.equal(
        challenger.env.MIDGARD_WATCHER_FORKS,
        undefined,
        "the verifier must not override the challenger's eight-fork ceiling",
      );
      assert.equal(challenger.env.MIDGARD_TEST_MAX_FORKS, String(expected));
      assert.equal(challenger.ramGb, 2.5 * expected);
      assert.ok(
        plan.phases.phase1.track3.every(
          (s) => s.ramGb <= plan.resources.phase1BudgetGb,
        ),
      );
    }
  });
});

describe("devnet paths & worktree isolation", () => {
  test("places short non-/tmp run dir inside repo artifacts when within socket cap", () => {
    const dir = resolveDevnetRunDir("/home/dev/midgard", {
      pid: 4242,
      homeDir: "/home/dev",
    });
    assert.equal(dir, "/home/dev/midgard/artifacts/vpr-4242");
    assert.ok(!dir.startsWith("/tmp"));
    assert.ok(
      Buffer.byteLength(`${dir}/cardano/ipc/node.socket`, "utf8") <= 100,
    );
  });

  test("falls back to home .cache when repo root would exceed 100-byte socket cap", () => {
    const deepRoot =
      "/home/dev/very/deeply/nested/workspace/directory/that/overflows/sun/path/midgard";
    const dir = resolveDevnetRunDir(deepRoot, {
      pid: 9999,
      homeDir: "/home/dev",
    });
    assert.equal(dir, "/home/dev/.cache/vpr-9999");
    assert.ok(!dir.startsWith("/tmp"));
    assert.ok(
      Buffer.byteLength(`${dir}/cardano/ipc/node.socket`, "utf8") <= 100,
    );
  });

  test("derives cached detached worktree outside /tmp and refuses /tmp or caller root", () => {
    const wt = resolveDevnetWorktreeDir("/home/dev/midgard", {
      homeDir: "/home/dev",
    });
    assert.match(wt, /^\/home\/dev\/\.cache\/vpr-wt-[a-f0-9]{8}$/u);
    assert.throws(
      () =>
        resolveDevnetWorktreeDir("/home/dev/midgard", {
          override: "/tmp/bad-wt",
        }),
      UsageError,
    );
    assert.throws(
      () =>
        resolveDevnetWorktreeDir("/home/dev/midgard", {
          override: "/home/dev/midgard",
        }),
      UsageError,
    );
  });

  test("excludes build outputs, node_modules, target, and plutus.json* from worktree sync", () => {
    assert.equal(
      isExcludedWorktreeSyncPath("demo/node_modules/foo/index.js"),
      true,
    );
    assert.equal(isExcludedWorktreeSyncPath("demo/mg-node/dist/cli.js"), true);
    assert.equal(
      isExcludedWorktreeSyncPath(
        "demo/midgard-mpf-native/native/target/release/bin",
      ),
      true,
    );
    assert.equal(
      isExcludedWorktreeSyncPath("onchain/plutarch/plutus.json"),
      true,
    );
    assert.equal(
      isExcludedWorktreeSyncPath(
        "onchain/plutarch/plutus.json.deployment.json",
      ),
      true,
    );
    assert.equal(
      isExcludedWorktreeSyncPath(
        "onchain/plutarch/build/interactive/plutus.json",
      ),
      true,
    );
    assert.equal(
      isExcludedWorktreeSyncPath("demo/midgard-core/src/index.ts"),
      false,
    );
    assert.equal(
      isExcludedWorktreeSyncPath(
        "demo/midgard-core/src/generated-deployment-profiles.ts",
      ),
      false,
    );
  });

  test("syncDevnetWorktree syncs HEAD + dirty edits into detached worktree without mutating caller checkout", () => {
    const sandbox = mkdtempSync(join(tmpdir(), "verify-pr-wt-"));
    const repo = join(sandbox, "caller");
    const wt = join(sandbox, "cached-wt");
    try {
      mkdirSync(join(repo, "demo/midgard-core/src"), { recursive: true });
      mkdirSync(join(repo, "onchain/plutarch/src/Midgard/Env"), {
        recursive: true,
      });
      git(repo, ["-c", "init.defaultBranch=main", "init", "--quiet"]);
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

      // Dirty edits in caller checkout + excluded build artifacts.
      writeFileSync(
        join(repo, "demo/midgard-core/src/a.ts"),
        "export const a = 2;\n",
      );
      writeFileSync(
        join(repo, "demo/midgard-core/src/new.ts"),
        "export const n = 3;\n",
      );
      rmSync(join(repo, "demo/midgard-core/src/old.ts"));
      mkdirSync(join(repo, "demo/midgard-core/dist"), { recursive: true });
      writeFileSync(join(repo, "demo/midgard-core/dist/index.js"), "built\n");
      writeFileSync(join(repo, "onchain/plutarch/plutus.json"), "{}");

      const first = syncDevnetWorktree({ root: repo, worktreeDir: wt });
      assert.equal(first.created, true);
      assert.equal(
        readFileSync(join(wt, "demo/midgard-core/src/a.ts"), "utf8"),
        "export const a = 2;\n",
      );
      assert.equal(
        readFileSync(join(wt, "demo/midgard-core/src/new.ts"), "utf8"),
        "export const n = 3;\n",
      );
      assert.equal(existsSync(join(wt, "demo/midgard-core/src/old.ts")), false);
      assert.equal(
        existsSync(join(wt, "demo/midgard-core/dist/index.js")),
        false,
      );
      assert.equal(existsSync(join(wt, "onchain/plutarch/plutus.json")), false);

      // Simulate devnet-stack overwriting generated profile inside the isolated worktree.
      writeFileSync(
        join(wt, "demo/midgard-core/src/generated-deployment-profiles.ts"),
        'export const PROFILE = "local-devnet-testing";\n',
      );
      // Caller checkout remains untouched on preprod-testing!
      assert.equal(
        readFileSync(
          join(repo, "demo/midgard-core/src/generated-deployment-profiles.ts"),
          "utf8",
        ),
        'export const PROFILE = "preprod-testing";\n',
      );

      // Revert caller's edit to a.ts & remove new.ts, then re-sync:
      // cached local-devnet-testing generated profile is preserved in wt, while reverted edits are restored.
      git(repo, [
        "checkout",
        "--",
        "demo/midgard-core/src/a.ts",
        "demo/midgard-core/src/old.ts",
      ]);
      rmSync(join(repo, "demo/midgard-core/src/new.ts"));
      const second = syncDevnetWorktree({ root: repo, worktreeDir: wt });
      assert.equal(second.created, false);
      assert.equal(
        readFileSync(join(wt, "demo/midgard-core/src/a.ts"), "utf8"),
        "export const a = 1;\n",
      );
      assert.equal(existsSync(join(wt, "demo/midgard-core/src/old.ts")), true);
      assert.equal(existsSync(join(wt, "demo/midgard-core/src/new.ts")), false);
      assert.equal(
        readFileSync(
          join(wt, "demo/midgard-core/src/generated-deployment-profiles.ts"),
          "utf8",
        ),
        'export const PROFILE = "local-devnet-testing";\n',
      );
    } finally {
      if (existsSync(wt)) {
        spawnSync("git", ["worktree", "remove", "--force", wt], {
          cwd: repo,
          env: cleanGitEnv(),
        });
      }
      rmSync(sandbox, { recursive: true, force: true });
    }
  });
});

describe("buildPlan", () => {
  test("quick mode skips devnet and orders all TS suites in a single queue", () => {
    const plan = buildPlan(parseArgs(["--mode", "quick"]), {
      root: "/home/dev/midgard",
      availableRamGb: 32,
      cpus: 16,
      hasCabal: true,
      pid: 100,
      homeDir: "/home/dev",
    });
    assert.equal(plan.devnetEnabled, false);
    assert.equal(plan.devnetWorktreeDir, undefined);
    assert.equal(plan.phases.phase1.track1.length, 0);
    assert.equal(plan.phases.phase1.track1Teardown, null);
    const { track3 } = plan.phases.phase1;
    assert.deepEqual(
      track3.map((step) => step.id),
      [
        "ts:midgard-fault-proofs",
        "ts:midgard-validation",
        "ts:midgard-l1-follower",
        "ts:midgard-node-tools",
        "ts:mg-sequencer",
        "ts:mg-challenger",
        "ts:da-committee-node",
        "ts:midgard-sdk",
        "ts:midgard-core",
        "ts:mg-node",
        "ts:midgard-replica",
        "ts:lucid-midgard",
        "ts:midgard-da",
        "ts:midgard-mpf-native",
        "ts:l1-node-transport",
        "ts:midgard-user-cli",
        "ts:midgard-app",
        "ts:midgard-test-support",
      ],
    );
    const [proofs, validation, , tools, sequencer] = track3;
    assert.equal(proofs.env.MIDGARD_FAULT_PROOF_FORKS, "8");
    assert.equal(tools.env.MIDGARD_NODE_TEST_FORKS, "4");
    assert.equal(sequencer.env.MIDGARD_NODE_TEST_FORKS, "8");
    assert.deepEqual(validation.argv.slice(-3), ["--", "--maxWorkers", "8"]);
    const coreStep = track3.find((s) => s.id === "ts:midgard-core");
    assert.deepEqual(coreStep.argv.slice(-3), ["--", "--maxWorkers", "4"]);
    assert.equal(coreStep.env.VITEST_MAX_WORKERS, "4");
    assert.equal(track3.at(-1).argv.includes("--maxWorkers"), false);
    assert.equal(plan.phases.phase2.length, buildBenchSteps().length);
    assert.equal(plan.phases.phase3.length, 0);
    assert.ok(
      plan.phases.phase1.track2.some(
        (s) => s.id === "plutarch:tests" && !s.optionalSkipReason,
      ),
    );
  });

  test("pre-pr mode isolates Track 1 into cached devnet worktree with pre-pr journey and spot-check family", () => {
    const plan = buildPlan(parseArgs(["--mode", "pre-pr"]), {
      root: "/home/dev/midgard",
      availableRamGb: 32,
      cpus: 16,
      hasCabal: false,
      pid: 101,
      homeDir: "/home/dev",
    });
    assert.equal(plan.devnetEnabled, true);
    assert.ok(plan.devnetWorktreeDir.startsWith("/home/dev/.cache/vpr-wt-"));
    assert.equal(plan.phases.phase1.track1[0].id, "devnet:sync-worktree");
    for (const step of plan.phases.phase1.track1) {
      assert.equal(step.cwd, plan.devnetWorktreeDir);
    }
    assert.equal(plan.phases.phase1.track1Teardown.cwd, plan.devnetWorktreeDir);
    const up = plan.phases.phase1.track1.find((s) => s.id === "devnet:up");
    assert.ok(up.argv.includes("--warm-cache"));
    assert.ok(up.argv.includes("--stable-window"));
    assert.ok(up.argv.includes("5"));
    assert.ok(up.argv.includes("--further-nodes"));
    const journey = plan.phases.phase1.track1.find(
      (s) => s.id === "devnet:journey",
    );
    assert.deepEqual(journey.argv.slice(-4), [
      "--idle",
      "0",
      "--mode",
      "pre-pr",
    ]);
    const fault = plan.phases.phase1.track1.find(
      (s) => s.id === "devnet:fault-journey",
    );
    assert.deepEqual(fault.argv.slice(-2), ["--families", "invalidSignature"]);
    const plutarch = plan.phases.phase1.track2.find(
      (s) => s.id === "plutarch:tests",
    );
    assert.equal(plutarch.optionalSkipReason, "cabal not found on PATH");
    assert.equal(plan.phases.phase3.length, 0);
  });

  test("release mode switches journey to full and runs sharded 52-family campaign in isolated devnet worktree", () => {
    const plan = buildPlan(
      parseArgs(["--mode", "release", "--shards", "5", "--skip-plutarch"]),
      {
        root: "/home/dev/midgard",
        availableRamGb: 40,
        cpus: 32,
        hasCabal: true,
        pid: 102,
        homeDir: "/home/dev",
      },
    );
    const journey = plan.phases.phase1.track1.find(
      (s) => s.id === "devnet:journey",
    );
    assert.deepEqual(journey.argv.slice(-4), ["--idle", "0", "--mode", "full"]);
    assert.equal(
      plan.phases.phase1.track2.some((s) => s.id === "plutarch:tests"),
      false,
    );
    assert.equal(plan.phases.phase3.length, 1);
    assert.equal(plan.phases.phase3[0].cwd, plan.devnetWorktreeDir);
    assert.deepEqual(plan.phases.phase3[0].argv.slice(-5), [
      "run",
      "watcher-journeys:sharded",
      "--",
      "--shards",
      "5",
    ]);
  });

  test("bench-only mode plans only native-validation/blueprint prep and the 4 fast benchmarks", () => {
    const plan = buildPlan(parseArgs(["--bench-only"]), {
      root: "/home/dev/midgard",
      availableRamGb: 24,
      cpus: 16,
      pid: 103,
      homeDir: "/home/dev",
    });
    assert.equal(plan.benchOnly, true);
    assert.deepEqual(
      plan.phases.phase0.map((s) => s.id),
      ["prep:blueprint", "prep:native:@al-ft/midgard-validation"],
    );
    assert.deepEqual(
      plan.phases.phase2.map((s) => s.id),
      [
        "bench:native-validation",
        "bench:mg-node-projection",
        "bench:mpf-1m",
        "bench:sequencer-fast",
      ],
    );
    assert.equal(plan.phases.phase1.track1.length, 0);
    assert.equal(plan.phases.phase1.track2.length, 0);
    assert.equal(plan.phases.phase1.track3.length, 0);
  });
});

describe("validateOfflinePostgresEnv & Docker cleanup fallback", () => {
  test("refuses live-stack POSTGRES_PORT=55433 or non-5433 ports, allows unset or 5433", () => {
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
  });

  test("falls back to docker alpine cleanup when rmSync hits EACCES on container-owned files", () => {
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
    assert.equal(dockerCalls[0][0], "docker");
    assert.ok(dockerCalls[0].includes("alpine"));
  });
});

describe("sampleProcMemory", () => {
  test("sums descendant VmRSS in MiB and reads host meminfo", () => {
    const files = {
      "/proc/100/stat": "100 (node) S 1 100 100 0 -1",
      "/proc/100/status": "Name:\tnode\nVmRSS:\t102400 kB\n",
      "/proc/101/stat": "101 (vitest worker) S 100 100 100 0 -1",
      "/proc/101/status": "Name:\tvitest\nVmRSS:\t204800 kB\n",
      "/proc/102/stat": "102 (cargo) S 101 100 100 0 -1",
      "/proc/102/status": "Name:\tcargo\nVmRSS:\t51200 kB\n",
      "/proc/999/stat": "999 (other) S 1 999 999 0 -1",
      "/proc/999/status": "Name:\tother\nVmRSS:\t999999 kB\n",
      "/proc/meminfo":
        "MemTotal:       62914560 kB\nMemAvailable:   31457280 kB\n",
    };
    const snap = sampleProcMemory({
      rootPids: [100, 101],
      readDir: () => ["100", "101", "102", "999", "self", "meminfo"],
      readFile: (path) => {
        if (!(path in files)) throw new Error("ENOENT");
        return files[path];
      },
    });
    assert.equal(snap.rssMiBByRoot.get(100), 350);
    assert.equal(snap.rssMiBByRoot.get(101), 250);
    assert.equal(snap.hostUsedGiB, 30);
    assert.equal(snap.hostAvailGiB, 30);
  });
});

describe("runVerifyPr orchestration invariants", () => {
  test("refuses ambient POSTGRES_PORT=55433 before running any step", async () => {
    const plan = buildPlan(parseArgs(["--mode", "quick"]), {
      root: "/home/dev/midgard",
      availableRamGb: 24,
      cpus: 16,
      hasCabal: false,
    });
    const ran = [];
    const outcome = await runVerifyPr(plan, {
      root: "/home/dev/midgard",
      env: { POSTGRES_PORT: "55433" },
      say: () => {},
      runCommand: async (step) => {
        ran.push(step.id);
        return { exitCode: 0, durationMs: 1, peakRssMiB: 10 };
      },
    });
    assert.equal(outcome.exitCode, 1);
    assert.deepEqual(ran, []);
    assert.equal(outcome.results[0].id, "prep:postgres-env");
    assert.match(outcome.results[0].note, /55433/u);
  });

  test("prevents inherited overrides of coverage, worker caps and database isolation", async () => {
    const plan = buildPlan(
      parseArgs(["--mode", "quick", "--skip-bench", "--skip-plutarch"]),
      {
        root: "/home/dev/midgard",
        availableRamGb: 24,
        cpus: 16,
      },
    );
    const seenEnvs = [];
    const outcome = await runVerifyPr(plan, {
      root: "/home/dev/midgard",
      env: {
        MIDGARD_TEST_TIER: "fast",
        MIDGARD_SKIP_DB_TESTS: "1",
        MIDGARD_WATCHER_FORKS: "99",
        VITEST_MAX_WORKERS: "99",
        MIDGARD_TEST_DATABASE_PREFIX: "midgard_test_shared",
      },
      say: () => {},
      checkPostgres: async () => true,
      ensureBlueprintFn: async () => ({ action: "none" }),
      checkNativeFn: () => ({ status: "fresh" }),
      runCommand: async (_step, { env }) => {
        seenEnvs.push(env);
        return { exitCode: 0, durationMs: 1, peakRssMiB: 16 };
      },
    });
    assert.equal(outcome.exitCode, 0);
    assert.ok(seenEnvs.length > 0);
    for (const env of seenEnvs) {
      assert.equal(env.MIDGARD_TEST_TIER, "all");
      assert.equal(env.MIDGARD_SKIP_DB_TESTS, undefined);
      assert.equal(env.POSTGRES_PORT, "5433");
      assert.equal(env.MIDGARD_WATCHER_FORKS, undefined);
      assert.equal(env.VITEST_MAX_WORKERS, undefined);
      assert.equal(env.MIDGARD_TEST_DATABASE_PREFIX, undefined);
    }
  });

  test("backfills within RAM, overlaps long suites and formatting, and drains every track before benchmarks even on failure", async () => {
    const plan = buildPlan(parseArgs(["--mode", "pre-pr"]), {
      root: "/home/dev/midgard",
      availableRamGb: 32,
      cpus: 32,
      hasCabal: false,
      pid: 777,
      homeDir: "/home/dev",
    });

    const active = new Set();
    const nextTurn = () => new Promise((resolve) => setImmediate(resolve));
    let activeGb = 0;
    let peakGb = 0;
    let activePhase1 = 0;
    let benchStartedWhilePhase1Active = false;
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
        headSha: "abc",
        worktreeDir,
        copiedCount: 0,
      }),
      hasWorktreeNodeModules: () => true,
      hasWorktreeDevnetDist: () => true,
      hasRunEnv: () => true,
      cleanupDir: (dir) => cleaned.push(dir),
      runCommand: async (step) => {
        executed.push(step.id);
        if (step.phase === "phase1") activePhase1 += 1;
        active.add(step.id);
        activeGb += step.ramGb ?? 0;
        peakGb = Math.max(peakGb, activeGb);
        if (step.phase === "phase2" && activePhase1 > 0) {
          benchStartedWhilePhase1Active = true;
        }
        // Other commands complete on microtasks. Keep formatting alive
        // through lint, and the longest suite running until both tracks drain.
        if (step.id === "ts:midgard-fault-proofs") {
          await nextTurn();
          await nextTurn();
        }
        if (step.id === "ts:mg-sequencer") {
          assert.ok(active.has("ts:midgard-fault-proofs"));
          assert.equal(step.env.MIDGARD_NODE_TEST_FORKS, String(step.workers));
        }
        if (step.id === "ts:mg-challenger") {
          assert.ok(active.has("ts:midgard-fault-proofs"));
          // Of 26 GiB, eight proof workers own 12. Up to five watcher
          // workers fit alongside them, fewer while other suites run.
          assert.ok(step.workers >= 4 && step.workers <= 5);
          assert.equal(step.env.MIDGARD_TEST_MAX_FORKS, String(step.workers));
          assert.equal(step.ramGb, 2.5 * step.workers);
        }
        if (step.id === "static:fmt-check") await nextTurn();
        if (step.id === "static:lint") {
          assert.ok(active.has("static:fmt-check"));
        }
        await Promise.resolve();
        active.delete(step.id);
        activeGb -= step.ramGb ?? 0;
        if (step.phase === "phase1") activePhase1 -= 1;
        if (step.id === "devnet:journey") {
          return {
            exitCode: 1,
            durationMs: 5,
            peakRssMiB: 256,
            note: "simulated failure",
          };
        }
        return { exitCode: 0, durationMs: 2, peakRssMiB: 128 };
      },
    });

    assert.equal(outcome.exitCode, 1);
    assert.ok(peakGb >= 24 && peakGb <= plan.resources.phase1BudgetGb);
    const tests = executed.filter((id) => id.startsWith("ts:"));
    assert.equal(tests[0], "ts:midgard-fault-proofs");
    assert.deepEqual(
      tests.toSorted(),
      plan.phases.phase1.track3.map((s) => s.id).sort(),
    );
    assert.ok(executed.includes("static:fmt-check"));
    assert.ok(executed.includes("bench:sequencer-fast"));
    assert.equal(
      benchStartedWhilePhase1Active,
      false,
      "Phase 2 must wait for Phase 1",
    );
    assert.ok(!executed.includes("prep:postgres"), "reuses listening Postgres");
    assert.ok(
      !executed.includes("devnet:fault-journey"),
      "stops track 1 after journey fails",
    );
    assert.ok(
      executed.includes("devnet:down"),
      "always tears down devnet in finally",
    );
    assert.equal(
      cleaned.length,
      0,
      "keeps failed devnet run dir for log inspection",
    );
    const downResult = outcome.results.find((r) => r.id === "devnet:down");
    assert.equal(downResult?.status, "passed");
  });

  test("devnet:down runs without an aborted signal even when the run is cancelled via AbortController", async () => {
    const plan = buildPlan(
      parseArgs(["--mode", "pre-pr", "--skip-bench", "--skip-plutarch"]),
      {
        root: "/home/dev/midgard",
        availableRamGb: 32,
        cpus: 16,
        pid: 779,
        homeDir: "/home/dev",
      },
    );
    const controller = new AbortController();
    let downSawSignal = "NOT_CALLED";
    let downCompleted = false;

    const outcome = await runVerifyPr(plan, {
      root: "/home/dev/midgard",
      say: () => {},
      signal: controller.signal,
      checkPostgres: async () => true,
      ensureBlueprintFn: async () => ({ action: "none" }),
      checkNativeFn: () => ({ status: "fresh" }),
      syncDevnetWorktreeFn: async ({ worktreeDir }) => ({
        created: false,
        headSha: "abc",
        worktreeDir,
        copiedCount: 0,
      }),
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
          assert.equal(
            signal,
            undefined,
            "devnet:down must not inherit aborted signal",
          );
          downCompleted = true;
          return { exitCode: 0, durationMs: 3, peakRssMiB: 32 };
        }
        return { exitCode: 0, durationMs: 1, peakRssMiB: 32 };
      },
    });

    assert.equal(controller.signal.aborted, true);
    assert.equal(downSawSignal, undefined);
    assert.equal(downCompleted, true);
    assert.equal(
      outcome.results.find((r) => r.id === "devnet:down")?.status,
      "passed",
    );
  });

  test("forwards a fresh caller midgard-export binary into devnet:up and budgets validation at 2.25 GiB/fork", async () => {
    const plan = buildPlan(
      parseArgs(["--mode", "pre-pr", "--skip-bench", "--skip-plutarch"]),
      {
        root: "/home/dev/midgard",
        availableRamGb: 32,
        cpus: 16,
        pid: 780,
        homeDir: "/home/dev",
      },
    );
    const valStep = plan.phases.phase1.track3.find(
      (s) => s.id === "ts:midgard-validation",
    );
    assert.equal(valStep?.perForkGb, 2.25);

    let devnetUpExportBin;
    const outcome = await runVerifyPr(plan, {
      root: "/home/dev/midgard",
      say: () => {},
      checkPostgres: async () => true,
      ensureBlueprintFn: async () => ({ action: "none" }),
      checkNativeFn: () => ({ status: "fresh" }),
      syncDevnetWorktreeFn: async ({ worktreeDir }) => ({
        created: false,
        headSha: "abc",
        worktreeDir,
        copiedCount: 0,
      }),
      resolveMidgardExportBinFn: () => "/home/dev/midgard/bin/midgard-export",
      hasWorktreeNodeModules: () => true,
      hasWorktreeDevnetDist: () => true,
      hasRunEnv: () => true,
      cleanupDir: () => {},
      runCommand: async (step) => {
        if (step.id === "devnet:up") {
          devnetUpExportBin = step.env?.MIDGARD_EXPORT_BIN;
        }
        return { exitCode: 0, durationMs: 1, peakRssMiB: 32 };
      },
    });
    assert.equal(outcome.exitCode, 0);
    assert.equal(devnetUpExportBin, "/home/dev/midgard/bin/midgard-export");
  });

  test("removes ephemeral devnet run dir when Track 1 passes", async () => {
    const plan = buildPlan(
      parseArgs(["--mode", "pre-pr", "--skip-bench", "--skip-plutarch"]),
      {
        root: "/home/dev/midgard",
        availableRamGb: 32,
        cpus: 16,
        pid: 778,
        homeDir: "/home/dev",
      },
    );
    const cleaned = [];
    const outcome = await runVerifyPr(plan, {
      root: "/home/dev/midgard",
      say: () => {},
      checkPostgres: async () => true,
      ensureBlueprintFn: async () => ({ action: "none" }),
      checkNativeFn: () => ({ status: "fresh" }),
      syncDevnetWorktreeFn: async ({ worktreeDir }) => ({
        created: false,
        headSha: "abc",
        worktreeDir,
        copiedCount: 0,
      }),
      hasWorktreeNodeModules: () => true,
      hasWorktreeDevnetDist: () => true,
      hasRunEnv: () => true,
      cleanupDir: (dir) => cleaned.push(dir),
      runCommand: async () => ({ exitCode: 0, durationMs: 1, peakRssMiB: 64 }),
    });
    assert.equal(outcome.exitCode, 0);
    assert.deepEqual(cleaned, [plan.devnetRunDir]);
  });

  test("preserves prior transient bench JSON outputs around bench:sequencer-fast so contrib stamps stay fresh", async () => {
    const scratch = mkdtempSync(join(tmpdir(), "verify-pr-bench-out-"));
    try {
      const outDir = join(scratch, "demo/mg-sequencer/tests/benchmarks/output");
      mkdirSync(outDir, { recursive: true });
      const codecFile = join(outDir, "midgard-tx-codec-benchmark.json");
      const phaseAFile = join(outDir, "native-phase-a-benchmark.json");
      writeFileSync(codecFile, '{"existing":true}\n');
      const plan = buildPlan(parseArgs(["--bench-only"]), {
        root: scratch,
        availableRamGb: 24,
        cpus: 16,
      });
      const outcome = await runVerifyPr(plan, {
        root: scratch,
        say: () => {},
        ensureBlueprintFn: async () => ({ action: "none" }),
        checkNativeFn: () => ({ status: "fresh" }),
        runCommand: async (step) => {
          if (step.id === "bench:sequencer-fast") {
            writeFileSync(codecFile, '{"overwritten":true}\n');
            writeFileSync(phaseAFile, '{"created":true}\n');
          }
          return { exitCode: 0, durationMs: 1, peakRssMiB: 32 };
        },
      });
      assert.equal(outcome.exitCode, 0);
      assert.equal(readFileSync(codecFile, "utf8"), '{"existing":true}\n');
      assert.equal(existsSync(phaseAFile), false);
    } finally {
      rmSync(scratch, { recursive: true, force: true });
    }
  });
});

describe("CLI main & formatting", () => {
  test("dry-run emits JSON plan without running any commands", async () => {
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
    assert.ok(parsed.plan.devnetWorktreeDir);
  });

  test("dry-run text and summary table format cleanly", () => {
    const plan = buildPlan(parseArgs(["--mode", "quick"]), {
      root: "/home/dev/midgard",
      availableRamGb: 24,
      cpus: 16,
      hasCabal: true,
      pid: 55,
      homeDir: "/home/dev",
    });
    const planText = formatPlanText(plan);
    assert.match(planText, /verify-pr plan \(mode=quick/u);
    assert.match(
      planText,
      /Phase 2 \(Uncontended Fast Perf Suite: 3 hard gates \+ sequencer timing\)/u,
    );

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
          peakRssMiB: 512,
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
    assert.match(table, /bench:mpf-1m\s+PASSED\s+4\.2s\s+512 MiB/u);
    assert.match(table, /static:lint\s+FAILED.*static_lint\.log/u);
    assert.match(table, /verify-pr FAILED: 1 passed, 1 failed, 0 skipped/u);
  });
});
