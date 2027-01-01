import { fileURLToPath } from "node:url";

import { durationShards } from "@al-ft/midgard-test-support/duration-shards";
import {
  blueprintStampGlobalSetup,
  computeSafeMaxForks,
  curatedEmulatorBlueprint,
  curatedEmulatorPlugin,
  curatedEmulatorSetup,
  curatedEmulatorSourceTransform,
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

import { curatedTests, interactiveTests } from "./vitest.interactive-tests.mjs";
import { unitTests } from "./vitest.unit-tests.mjs";

/**
 * How many test files may run at once. Overridable with
 * `MIDGARD_FAULT_PROOF_FORKS`, bounded by available RAM and host CPUs (and
 * capped to 2 in CI). See docs/fault-proofs/testing-status.md for the gate
 * commands.
 */
const maxForks = computeSafeMaxForks({
  envVar: "MIDGARD_FAULT_PROOF_FORKS",
  perForkRssGb: 1.5,
  maxCap: 16,
  ciCap: 2,
});

const packageDirectory = fileURLToPath(new URL(".", import.meta.url));
const emulatorSetupFiles = [
  "./tests/support/emulator/van-rossem-submit-guard.ts",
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
    maxWorkers: maxForks,
    projects: [
      // Pure / non-emulator test files share fork workers without CML memory
      // reservation or the emulator submit guard.
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            name: "unit",
            include: unitTests,
            globalSetup: [blueprintStampGlobalSetup],
            ...sharedForksPool({ maxForks }),
          },
        },
        { packageDirectory },
      ),
      // Workspace packages load from a per-run source bundle; files that need
      // them module-by-module run in `testing-profile:source`.
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            name: "testing-profile",
            include: ["./tests/**/*.test.{ts,tsx}"],
            exclude: [...interactiveTests, ...curatedTests, ...unitTests],
            setupFiles: emulatorSetupFiles,
            globalSetup: [
              blueprintStampGlobalSetup,
              runSharedFixturesGlobalSetup,
            ],
            ...isolatedForksPool({ maxForks }),
          },
        },
        { packageDirectory },
      ),
      // Bundled too: its plugin selects the emulator profile in a midgard-core
      // module, and the bundle applies the same rewrite to the source it
      // bundles. Files that need module-by-module loading run in
      // `interactive-emulator:source`.
      ...workspaceBundleProjects(
        {
          extends: true,
          plugins: [interactiveEmulatorPlugin()],
          test: {
            name: "interactive-emulator",
            include: interactiveTests,
            setupFiles: emulatorSetupFiles,
            globalSetup: [
              interactiveEmulatorSetup,
              runSharedFixturesGlobalSetup,
            ],
            env: {
              MIDGARD_REAL_BLUEPRINT_PATH: interactiveEmulatorBlueprint,
            },
            ...isolatedForksPool({ maxForks }),
          },
        },
        {
          packageDirectory,
          sourceTransforms: [interactiveEmulatorSourceTransform],
        },
      ),
      // Bundled with its profile rewrite applied as a source transform, matching
      // `interactive-emulator`.
      ...workspaceBundleProjects(
        {
          extends: true,
          plugins: [curatedEmulatorPlugin()],
          test: {
            name: "curated-emulator",
            include: curatedTests,
            setupFiles: emulatorSetupFiles,
            globalSetup: [curatedEmulatorSetup, runSharedFixturesGlobalSetup],
            env: { MIDGARD_REAL_BLUEPRINT_PATH: curatedEmulatorBlueprint },
            ...isolatedForksPool({ maxForks }),
          },
        },
        {
          packageDirectory,
          sourceTransforms: [curatedEmulatorSourceTransform],
        },
      ),
    ],
    // Packs `--shard=i/n` by the CI seconds each file took and starts the
    // longest files first: a few emulator files run for many minutes while
    // most take seconds, Vitest's default hash sharding put 75 minutes of them
    // in one CI shard and 41 in another, and a whale that starts late sets a
    // fork's wall time by itself. The table refreshes itself from CI; see
    // `@al-ft/midgard-test-support/duration-shards`.
    ...durationShards({
      tablePath: durationTablePath,
      reporters: ["verbose"],
    }),
  },
  environments: midgardSourceEnvironments(),
});

export default withDurationTier(config, {
  tablePath: durationTablePath,
  packageDirectory,
});
