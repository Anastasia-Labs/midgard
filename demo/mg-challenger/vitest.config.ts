import { fileURLToPath } from "node:url";

import { durationShards } from "@al-ft/midgard-test-support/duration-shards";
import {
  blueprintStampGlobalSetup,
  computeSafeMaxForks,
  interactiveEmulatorBlueprint,
  interactiveEmulatorPlugin,
  interactiveEmulatorSetup,
  interactiveEmulatorSourceTransform,
  isolatedForksPool,
  midgardSourceEnvironments,
  rawSqlLoaderPlugin,
  runSharedFixturesGlobalSetup,
  sharedForksPool,
  withDurationTier,
  workspaceBundleProjects,
} from "@al-ft/midgard-test-support/vitest";
import { defineConfig } from "vitest/config";

import { sharedForkTests } from "./tests/support/vitest-shared-tests.js";

/**
 * How many test files may run at once. Overridable with
 * `MIDGARD_WATCHER_FORKS` (or capped globally by `MIDGARD_TEST_MAX_FORKS`);
 * CI stays at the two-fork ceiling for shared two-core runners, while a local
 * host scales cleanly by available RAM and CPU:
 * - Isolated WASM/emulator/fuzz workers (~2.2–2.6 GiB peak RSS each): capped at 8.
 * - Reused pure/SQLite workers (`sharedForksPool`, no CML reserve): capped at 12.
 */
const isolatedMaxForks = computeSafeMaxForks({
  envVar: "MIDGARD_WATCHER_FORKS",
  perForkRssGb: 2.5,
  maxCap: 8,
  ciCap: 2,
});
const sharedMaxForks = computeSafeMaxForks({
  envVar: "MIDGARD_WATCHER_FORKS",
  perForkRssGb: 0.6,
  maxCap: 12,
  ciCap: 2,
});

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
      // Pure/non-mutating unit & SQLite tests reuse fork workers without
      // per-file process spawn or CML WASM reservation. Separate `groupOrder`
      // lets this lighter pool use `sharedMaxForks` without overlapping RAM
      // with the isolated WASM projects.
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            name: "testing-profile:shared",
            include: [...sharedForkTests],
            ...sharedForksPool({ maxForks: sharedMaxForks }),
            sequence: { groupOrder: 1 },
            globalSetup: [
              blueprintStampGlobalSetup,
              runSharedFixturesGlobalSetup,
            ],
          },
        },
        { packageDirectory: fileURLToPath(new URL(".", import.meta.url)) },
      ),
      // Workspace packages load from a per-run source bundle; files that need
      // them module-by-module run in `testing-profile:source`.
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            name: "testing-profile",
            include: ["./tests/**/*.test.ts"],
            exclude: [...interactiveTests, ...sharedForkTests],
            ...isolatedForksPool({ maxForks: isolatedMaxForks }),
            // The node initialization frame the origin fixtures replay is
            // derived from the blueprint once per run.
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
            ...isolatedForksPool({ maxForks: isolatedMaxForks }),
            globalSetup: [
              interactiveEmulatorSetup,
              runSharedFixturesGlobalSetup,
            ],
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
    // Pool settings (`isolatedForksPool` vs `sharedForksPool`) are declared
    // per project rather than on root `test`, because Vitest merges root
    // `execArgv` into `extends: true` projects (which would otherwise inject
    // `cml-memory-reserve.js` into `testing-profile:shared`).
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
