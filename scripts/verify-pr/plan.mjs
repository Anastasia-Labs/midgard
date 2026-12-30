import { spawnSync } from "node:child_process";
import { availableParallelism, homedir } from "node:os";
import { join } from "node:path";

import { readAvailableRamGb } from "../../demo/midgard-test-support/forks-pool.js";
import { buildBenchSteps } from "./benchmarks.mjs";
import {
  DEVNET_STACK_SCRIPT,
  resolveDevnetRunDir,
  resolveDevnetWorktreeDir,
  UsageError,
} from "./worktree.mjs";

export { UsageError };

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

export const CHALLENGER_FORK_GB = 2.5;
export const VALIDATION_FORK_GB = 4;

// Longest suites first: [package, worker ceiling, peak GiB per worker].
// Heavy suites (validation, challenger) preserve their own live-RAM ceilings
// under `MIDGARD_TEST_MAX_FORKS` instead of forcing `--maxWorkers` upward.
export const TRACK3_PACKAGES = [
  ["@al-ft/midgard-fault-proofs", 8, 1.5],
  ["@al-ft/midgard-validation", 8, VALIDATION_FORK_GB],
  ["@al-ft/midgard-l1-follower", 4, 1.25],
  ["midgard-node-tools", 4, 1.5],
  ["mg-sequencer", 8, 1.5],
  ["mg-challenger", 8, CHALLENGER_FORK_GB],
  ["da-committee-node", 4, 1.5],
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
  ["@al-ft/midgard-test-support", 4, 0.5],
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

export const USAGE = `usage: node scripts/verify-pr.mjs [options]
  --mode pre-pr|quick|release   Verification profile (default: pre-pr)
  --bench-only                  Run only the uncontended fast benchmarks
  --skip-devnet                 Skip live devnet track (and release sharded campaign)
  --skip-bench                  Skip uncontended fast benchmarks
  --skip-plutarch               Skip Plutarch cabal test midgard-tests
  --families <csv>              Spot-check fault families (default: ${DEFAULT_FAMILIES})
  --shards <N>                  Shard count for release 52-family campaign
  --memory-budget-gb <N>        Override detected available RAM budget (GiB)
  --devnet-worktree <path>      Override cached detached git worktree for live devnet
  --dry-run, --list             Print the execution plan without running commands
  --json                        Emit machine-readable JSON on stdout (logs to stderr)
  -h, --help                    Show this help message`;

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

export const makeStep = (id, phase, track, argv, extra = {}) => ({
  id,
  phase,
  track,
  argv,
  cwd: ".",
  env: {},
  ...extra,
});

export const pnpmStep = (args) => ["node", "scripts/pnpm.mjs", ...args];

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
  const osReserveGb = 6;
  const phase1BudgetGb = Math.max(
    CHALLENGER_FORK_GB,
    Math.floor((ramGb - osReserveGb) * 4) / 4,
  );
  const devnetReserveGb = devnetEnabled ? Math.min(6, phase1BudgetGb) : 0;
  const devnetBuildWorkers = devnetEnabled
    ? clamp(1, 4, Math.floor(hostCpus / 4))
    : 0;
  const devnetRuntimeWorkers = devnetEnabled
    ? clamp(1, 2, Math.floor(hostCpus / 4))
    : 0;
  const typecheckConcurrency = clamp(
    1,
    6,
    Math.min(
      Math.max(1, Math.floor(hostCpus / 2)),
      Math.floor(phase1BudgetGb / 1.5),
    ),
  );
  const lintConcurrency = clamp(
    1,
    devnetEnabled ? 2 : 3,
    Math.min(
      Math.max(1, Math.floor(hostCpus / 4)),
      Math.floor(Math.max(4, ramGb - osReserveGb - devnetReserveGb) / 5),
    ),
  );
  const nativeWorkers = clamp(1, 4, Math.floor(hostCpus / 2));
  const track2ReserveGb = Math.min(
    phase1BudgetGb,
    Math.max(typecheckConcurrency * 1.25, lintConcurrency * 4),
  );
  const shards =
    requestedShards ??
    clamp(
      1,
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
    devnetBuildWorkers,
    devnetRuntimeWorkers,
    typecheckConcurrency,
    track2ReserveGb,
    lintConcurrency,
    nativeWorkers,
    shards,
  };
};

export const suiteStep = (pkg, workers, perForkGb, maxBudgetGb = Infinity) => {
  const count = String(workers);
  const effectiveRamGb = Math.min(workers * perForkGb, maxBudgetGb);
  if (pkg === "@al-ft/midgard-test-support") {
    return makeStep(
      "ts:midgard-test-support",
      "phase1",
      "track3:ts",
      ["node", "--test", `--test-concurrency=${count}`, "tests/*.test.mjs"],
      {
        cwd: "demo/midgard-test-support",
        env: { MIDGARD_TEST_MAX_FORKS: count },
        pkg,
        workers,
        perForkGb,
        ramGb: effectiveRamGb,
      },
    );
  }
  const env = { MIDGARD_TEST_MAX_FORKS: count };
  let args = [];
  if (pkg === "@al-ft/midgard-fault-proofs") {
    env.MIDGARD_FAULT_PROOF_FORKS = count;
  } else if (pkg === "midgard-node-tools") {
    env.MIDGARD_NODE_TOOLS_FORKS = count;
  } else if (pkg === "mg-sequencer") {
    env.MIDGARD_NODE_TEST_FORKS = count;
  } else if (pkg !== "mg-challenger" && pkg !== "@al-ft/midgard-validation") {
    // Challenger and validation enforce higher per-fork live-RAM ceilings
    // under MIDGARD_TEST_MAX_FORKS; smaller suites accept --maxWorkers.
    env.VITEST_MAX_WORKERS = count;
    args = ["--", "--maxWorkers", count];
  }
  return makeStep(
    `ts:${pkg.replace(/^@al-ft\//u, "")}`,
    "phase1",
    "track3:ts",
    pnpmStep(["--dir", "demo", "--filter", pkg, "run", "test", ...args]),
    { env, pkg, workers, perForkGb, ramGb: effectiveRamGb },
  );
};

export const buildDevnetDownStep = (
  devnetRunDir,
  devnetWorktreeDir,
  { includeL1 = true } = {},
) =>
  makeStep(
    "devnet:down",
    "phase1",
    "track1:devnet",
    [
      "node",
      DEVNET_STACK_SCRIPT,
      "down",
      "--run-dir",
      devnetRunDir,
      ...(includeL1 ? ["--l1"] : []),
    ],
    { cwd: devnetWorktreeDir ?? "." },
  );

const detectCabal = () => {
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
          nativePrepStep("@al-ft/midgard-mpf-native"),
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

  const capRam = (gb) => Math.min(resources.phase1BudgetGb, gb);
  const cargoEnv = {
    CARGO_BUILD_JOBS: String(resources.nativeWorkers),
    RUST_TEST_THREADS: String(resources.nativeWorkers),
  };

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
      {
        env: cargoEnv,
        workers: resources.nativeWorkers,
        ramGb: capRam(Math.max(1, resources.nativeWorkers * 0.75)),
      },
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
      {
        env: cargoEnv,
        workers: resources.nativeWorkers,
        ramGb: capRam(Math.max(1, resources.nativeWorkers * 0.75)),
      },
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
      {
        env: { GOMAXPROCS: String(resources.nativeWorkers) },
        workers: resources.nativeWorkers,
        ramGb: capRam(Math.max(0.5, resources.nativeWorkers * 0.5)),
      },
    ),
    makeStep(
      "static:fmt-check",
      "phase1",
      "track2:format",
      pnpmStep(["--dir", "demo", "run", "format-check"]),
      { workers: 1, ramGb: capRam(0.5) },
    ),
    makeStep(
      "static:typecheck",
      "phase1",
      "track2:native-static",
      pnpmStep([
        "--dir",
        "demo",
        "-r",
        "--if-present",
        "--no-sort",
        `--workspace-concurrency=${String(resources.typecheckConcurrency)}`,
        "run",
        "typecheck",
      ]),
      {
        workers: resources.typecheckConcurrency,
        ramGb: capRam(resources.typecheckConcurrency * 1.25),
      },
    ),
    makeStep(
      "static:lint",
      "phase1",
      "track2:native-static",
      pnpmStep(["--dir", "demo", "run", "lint"]),
      {
        env: { MIDGARD_LINT_CONCURRENCY: String(resources.lintConcurrency) },
        workers: resources.lintConcurrency,
        ramGb: capRam(resources.lintConcurrency * 4),
      },
    ),
    makeStep(
      "static:preflight-fast",
      "phase1",
      "track2:native-static",
      [
        "node",
        "scripts/preflight.mjs",
        ...FAST_PREFLIGHT_IDS.flatMap((id) => ["--run", id]),
      ],
      { workers: 1, ramGb: capRam(0.5) },
    ),
    ...(!options.skipPlutarch
      ? [
          makeStep(
            "plutarch:tests",
            "phase1",
            "track2:native-static",
            ["cabal", "test", "midgard-tests", "--test-show-details=direct"],
            {
              cwd: "onchain/plutarch",
              env: { TASTY_NUM_THREADS: String(resources.nativeWorkers) },
              workers: resources.nativeWorkers,
              ramGb: capRam(Math.max(1.5, resources.nativeWorkers * 0.75)),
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
    return suiteStep(pkg, workers, perForkGb, resources.phase1BudgetGb);
  });

  const phase3 = releaseCampaignEnabled
    ? [
        makeStep(
          "release:watcher-journeys-sharded",
          "phase3",
          "release:sharded-fp",
          [
            "node",
            "devnet/watcher-journeys/run-journey-source.mjs",
            "devnet/watcher-journeys/run-sharded-journeys.main.ts",
            "--shards",
            String(resources.shards),
          ],
          {
            cwd: join(devnetWorktreeDir, "demo/midgard-node-tools"),
            killGraceMs: 30_000,
            gracefulPidSignal: true,
          },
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
          ? buildDevnetDownStep(devnetRunDir, devnetWorktreeDir, {
              includeL1: true,
            })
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
