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
import { configDefaults, defineConfig } from "vitest/config";

import { sharedUnitTests } from "./tests/support/shared-unit-tests.js";
import {
  NODE_TEST_FORKS_OPTIONS,
  parsePositiveInteger,
} from "./tests/test-env.js";

const packageDirectory = fileURLToPath(new URL(".", import.meta.url));

/**
 * The files the interactive-emulator project runs on the 72 h emulator
 * profile: every suite that exercises the execution dispute (00000006), which
 * the 900 s testing profiles exclude because their maturity cannot hold it.
 */
const interactiveTests = [
  "./tests/validation-trace-defense-end-to-end-emulator.test.ts",
  "./tests/validation-trace-defense-fiber-emulator.test.ts",
  "./tests/validation-trace-defense-funding-emulator.test.ts",
  "./tests/validation-trace-defense-max-shape-emulator.test.ts",
  "./tests/validation-trace-defense-race-emulator.test.ts",
  "./tests/validation-trace-defense-references-emulator.test.ts",
  "./tests/validation-trace-defense-replacement-emulator.test.ts",
  "./tests/validation-trace-defense-restart-emulator.test.ts",
  "./tests/validation-trace-defense-survey-emulator.test.ts",
];

// A committed `bail` makes the suite's cost and its result set unreproducible:
// with `bail: 3` a run with three early failures silently skips most of the
// files, so a green-looking summary and a red one describe different suites. It
// is opt-in per run instead — `MIDGARD_NODE_TEST_BAIL=3 pnpm test`.
const bail = parsePositiveInteger(process.env.MIDGARD_NODE_TEST_BAIL);

/** CI seconds per file: shards are packed by them, and they split the
 * suite into its fast and slow tiers (`MIDGARD_TEST_TIER=fast|slow`; unset,
 * as in CI, runs everything). */
const durationTablePath = fileURLToPath(
  new URL("./tests/support/ci-file-durations.json", import.meta.url),
);

/** Every project's global setup: creates one database per worker shard, with
 * the node schema, before any file runs, after refusing a stale onchain/plutarch/plutus.json,
 * and gives the run its shared fixture directory. Each project lists it, and
 * `tests/global-setup.ts` runs its work once per run. */
const runSetup = [
  blueprintStampGlobalSetup,
  runSharedFixturesGlobalSetup,
  "./tests/global-setup.ts",
];

const maxForks = computeSafeMaxForks(NODE_TEST_FORKS_OPTIONS);

const config = defineConfig({
  plugins: [rawSqlLoaderPlugin()],
  test: {
    // Pins each file to its worker's shard before the file loads, in every
    // project (tests/test-env.ts states the invariant).
    setupFiles: ["./tests/pin-database-shard.ts"],
    // Packs Node CI's `--shard=i/3` by the CI seconds each file took and starts
    // the longest files first: a few database and emulator files run two to
    // three minutes each while most files take seconds, so a giant that starts
    // last sets a fork's wall time by itself.
    // The table is keyed by package-relative path, so a file weighs the same in
    // `mg-sequencer` and `mg-sequencer:source`. Each CI shard is its own job
    // with its own Postgres service, so the per-worker database scheme above
    // holds inside every shard unchanged. The table refreshes itself from CI;
    // see `@al-ft/midgard-test-support/duration-shards`.
    ...durationShards({
      tablePath: durationTablePath,
      reporters: [["default", { summary: false }]],
    }),
    // Workspace packages load from a per-run source bundle; files that need
    // them module-by-module run in the `mg-sequencer:source` project. Pure
    // non-Postgres, non-WASM-emulator, non-mocking unit tests reuse fork
    // workers (`sharedForksPool`, `isolate: false`, no CML reserve).
    projects: [
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            name: "mg-sequencer:unit",
            ...sharedForksPool({ maxForks }),
            // Run after isolated projects so shared and isolated fork pools
            // never oversubscribe memory concurrently.
            sequence: { groupOrder: 2 },
            globalSetup: [runSharedFixturesGlobalSetup],
            include: [...sharedUnitTests],
            exclude: [...configDefaults.exclude],
          },
        },
        { packageDirectory },
      ),
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            name: "mg-sequencer",
            // Declared per isolated project (not on the root) so `extends: true`
            // does not concatenate `--import=.../cml-memory-reserve.js` into
            // `mg-sequencer:unit`'s `sharedForksPool` execArgv.
            ...isolatedForksPool({ maxForks }),
            sequence: { groupOrder: 0 },
            // Declared here, not on the root, so the bundle serves the setup's
            // workspace imports too; the source project inherits it.
            globalSetup: [...runSetup],
            // Vitest 3's filter resolution does not reliably match an
            // eight-way extension brace, so keep the
            // overwhelmingly common TypeScript lane explicit. Otherwise a
            // focused `*.test.ts` invocation can report "No test files found"
            // and never exercise a release gate.
            include: [
              "./tests/**/*.test.ts",
              "./tests/**/*.test.{js,mjs,cjs,mts,cts,jsx,tsx}",
            ],
            exclude: [
              ...configDefaults.exclude,
              ...interactiveTests,
              ...sharedUnitTests,
            ],
          },
        },
        { packageDirectory },
      ),
      ...workspaceBundleProjects(
        {
          extends: true,
          plugins: [interactiveEmulatorPlugin()],
          test: {
            name: "interactive-emulator",
            ...isolatedForksPool({ maxForks }),
            sequence: { groupOrder: 1 },
            include: interactiveTests,
            // Holds every submission to the fault-proof scene's emulator to the
            // Van Rossem limits, as the fault-proof suite does.
            setupFiles: [
              "../midgard-fault-proofs/tests/support/emulator/van-rossem-submit-guard.ts",
            ],
            globalSetup: [...runSetup, interactiveEmulatorSetup],
            env: {
              // The suite's env defaults name the testing profile; this project
              // compiles the emulator profile instead.
              MIDGARD_DEPLOYMENT_PROFILE: "preprod-emulator-testing",
              MIDGARD_REAL_BLUEPRINT_PATH: interactiveEmulatorBlueprint,
            },
          },
        },
        {
          packageDirectory,
          sourceTransforms: [interactiveEmulatorSourceTransform],
        },
      ),
    ],
    testTimeout: 420_000,
    // Suites drop their test databases in `afterAll`; each `DROP DATABASE …
    // WITH (FORCE)` can outlast the 10 s hook default on a loaded CI runner.
    hookTimeout: 120_000,
    ...(bail === undefined ? {} : { bail }),
    environment: "node",
  },
  environments: midgardSourceEnvironments(),
  esbuild: {
    target: "es2020",
  },
});

export default withDurationTier(config, {
  tablePath: durationTablePath,
  packageDirectory,
});
