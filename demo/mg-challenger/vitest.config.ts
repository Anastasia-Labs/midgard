import { availableParallelism } from "node:os";
import { fileURLToPath } from "node:url";

import { durationShards } from "@al-ft/midgard-test-support/duration-shards";
import {
  blueprintStampGlobalSetup,
  interactiveEmulatorBlueprint,
  interactiveEmulatorPlugin,
  interactiveEmulatorSetup,
  interactiveEmulatorSourceTransform,
  isolatedForksPool,
  midgardSourceEnvironments,
  rawSqlLoaderPlugin,
  runSharedFixturesGlobalSetup,
  withDurationTier,
  workspaceBundleProjects,
} from "@al-ft/midgard-test-support/vitest";
import { defineConfig } from "vitest/config";

/**
 * How many test files may run at once. Overridable with
 * `MIDGARD_WATCHER_FORKS`; anything that is not a positive integer falls back
 * to the default, which is half the host's CPUs clamped to [2, 8]. A two-core
 * shared runner therefore keeps the historical two-fork ceiling, while a
 * development host runs the suite in roughly a fifth of that wall time; the
 * suite's total CPU work does not change with the cap.
 */
const DEFAULT_MIN_FORKS = 2;
const DEFAULT_MAX_FORKS = 8;

const parseMaxForks = (raw: string | undefined): number => {
  if (raw !== undefined) {
    const parsed = Number(raw.trim());
    if (Number.isInteger(parsed) && parsed >= 1) {
      return parsed;
    }
  }
  return Math.min(
    DEFAULT_MAX_FORKS,
    Math.max(DEFAULT_MIN_FORKS, Math.floor(availableParallelism() / 2)),
  );
};

const maxForks = parseMaxForks(process.env.MIDGARD_WATCHER_FORKS);

/**
 * The files the interactive-emulator project runs on the 72 h emulator
 * profile: journeys that need protocol time, and every suite that exercises
 * the execution dispute (00000006), which the 900 s testing profiles exclude
 * because their maturity cannot hold it.
 */
const interactiveTests = [
  "./tests/adversarial-fuzz/adversarial-fuzz-validation-trace.test.ts",
  "./tests/fault-proofs/watcher-installed-journey.test.ts",
  "./tests/fault-proofs/follower-validation-dispute-journey.test.ts",
  "./tests/fault-proofs/follower-validation-source-award-journey.test.ts",
  "./tests/fault-proofs/fault-decision-bridge-deferral-backoff.test.ts",
  "./tests/fault-proofs/published-deposit-trace-live-tail.test.ts",
];

/** CI seconds per file: shards are packed by them, and they split the
 * suite into its fast and slow tiers (`MIDGARD_TEST_TIER=fast|slow`; unset,
 * as in CI, runs everything). */
const durationTablePath = fileURLToPath(
  new URL("./tests/support/ci-file-durations.json", import.meta.url),
);

const config = defineConfig({
  plugins: [rawSqlLoaderPlugin()],
  test: {
    // Refuses the run when onchain/plutarch/plutus.json is stale.
    projects: [
      // Workspace packages load from a per-run source bundle; files that need
      // them module-by-module run in `testing-profile:source`.
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            name: "testing-profile",
            include: ["./tests/**/*.test.ts"],
            exclude: interactiveTests,
            // The node initialization frame the origin fixtures replay is
            // derived from the blueprint once per run. The interactive
            // project reads another blueprint, so it never derives one.
            globalSetup: [
              blueprintStampGlobalSetup,
              runSharedFixturesGlobalSetup,
            ],
          },
        },
        { packageDirectory: fileURLToPath(new URL(".", import.meta.url)) },
      ),
      // Bundled too: its plugin selects the emulator profile in a midgard-core
      // module, and the bundle applies the same rewrite to the source it
      // bundles.
      ...workspaceBundleProjects(
        {
          extends: true,
          plugins: [interactiveEmulatorPlugin()],
          test: {
            name: "interactive-emulator",
            include: interactiveTests,
            globalSetup: [interactiveEmulatorSetup],
            env: { MIDGARD_REAL_BLUEPRINT_PATH: interactiveEmulatorBlueprint },
          },
        },
        {
          packageDirectory: fileURLToPath(new URL(".", import.meta.url)),
          sourceTransforms: [interactiveEmulatorSourceTransform],
        },
      ),
    ],
    // Packs Node CI's `--shard=i/3` by the CI seconds each file took and starts
    // the longest files first: a handful of indexer, runtime and journey files
    // carry most of the suite's seconds, and Vitest's default hash sharding
    // left one shard at about twice another's wall time. The table refreshes
    // itself from CI; see `@al-ft/midgard-test-support/duration-shards`.
    ...durationShards({
      tablePath: durationTablePath,
      reporters: ["default"],
    }),
    environment: "node",
    // Vitest 4 narrowed `restoreMocks` to `vi.spyOn` spies; `mockReset` keeps
    // the Vitest 3 reset of every `vi.fn` (implementation, once-queue, calls)
    // before each test, so a module-scope mock cannot carry state forward.
    restoreMocks: true,
    mockReset: true,
    // Several files perform CPU-heavy replay and emulator evaluation. Under
    // Vitest 3 an unbounded thread pool starved the worker RPC long enough for
    // successful tests to be reported as `Timeout calling onTaskUpdate`.
    // Isolated forks keep evaluator state file-local (running the suite
    // without isolation fails ~75 tests on shared module state); the fork
    // ceiling bounds contention and memory on shared CI runners. The worker
    // settings every package shares are stated in `isolatedForksPool`.
    ...isolatedForksPool({ maxForks }),
    // The heaviest restart/rewind tests can exceed Vitest's 5s default on
    // shared runners. Headroom for slow runners, not a license for slow tests.
    testTimeout: 60_000,
    // Suites drop their test databases in `afterAll`; each `DROP DATABASE …
    // WITH (FORCE)` can outlast the 10 s hook default on a loaded CI runner.
    hookTimeout: 120_000,
  },
  environments: midgardSourceEnvironments(),
});

export default withDurationTier(config, {
  tablePath: durationTablePath,
  packageDirectory: fileURLToPath(new URL(".", import.meta.url)),
});
