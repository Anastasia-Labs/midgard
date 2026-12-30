import { fileURLToPath } from "node:url";

import {
  computeSafeMaxForks,
  isolatedForksPool,
  midgardSourceEnvironments,
  preprodPublicBlueprint,
  preprodPublicPlugin,
  preprodPublicSetup,
  preprodPublicSourceTransform,
  preprodRehearsalPlugin,
  preprodRehearsalSourceTransform,
  rawSqlLoaderPlugin,
  sharedForksPool,
  workspaceBundleProjects,
} from "@al-ft/midgard-test-support/vitest";
import { configDefaults, defineConfig } from "vitest/config";

// The shard vocabulary is mg-sequencer's: tooling tests reuse its per-worker
// Postgres sharding and its schema. This is a config-time import, so
// it reaches the file directly; test-time code imports the same helpers by
// package name (`mg-sequencer/tests/test-env`).
import {
  defaultTestDatabasePrefix,
  parsePositiveInteger,
} from "../mg-sequencer/tests/test-env.js";

// Own database shards, so a tooling run can never share a database with a
// concurrently running mg-sequencer suite (mg-sequencer/tests/test-env.ts
// explains why two database-touching files must never share one). A linked git
// worktree gets a worktree-specific family; the main checkout keeps
// `midgard_tools_test`.
process.env.MIDGARD_TEST_DATABASE_PREFIX ??=
  defaultTestDatabasePrefix("midgard_tools_test");

const bail = parsePositiveInteger(process.env.MIDGARD_NODE_TEST_BAIL);
const packageDirectory = fileURLToPath(new URL(".", import.meta.url));
const maxForks = computeSafeMaxForks({
  envVar: "MIDGARD_NODE_TOOLS_FORKS",
  perForkRssGb: 1.0,
  maxCap: 12,
  ciCap: 4,
});

// mg-sequencer's shard pin: each DB-touching file runs on its worker's own
// shard of this package's family, whatever it imports. Declared on every
// isolated/DB project rather than the root, so the workspace bundle serves
// the mg-sequencer code it imports (see `workspaceBundleProjects`).
const setupFiles = ["../mg-sequencer/tests/pin-database-shard.ts"];

// Pure non-PG, non-emulator, non-mocking unit tests verified safe to share
// fork workers (`isolate: false`, no CML memory reserve, no DB shard pin).
const pureSharedTests = [
  "./tests/acceptance-native-boundary.test.ts",
  "./tests/acceptance-native-canonical-depth.test.ts",
  "./tests/devnet-stack-acceptance-cli.test.ts",
  "./tests/devnet-stack-acceptance-payout-current.test.ts",
  "./tests/devnet-stack-acceptance-payout-lineage.test.ts",
  "./tests/devnet-stack-acceptance-payout-order-moves.test.ts",
  "./tests/devnet-stack-acceptance-payout-sources.test.ts",
  "./tests/devnet-stack-bond-pool.test.ts",
  "./tests/devnet-stack-celestia-local-node.test.ts",
  "./tests/devnet-stack-chaos-cancellation.test.ts",
  "./tests/devnet-stack-chaos-stable.test.ts",
  "./tests/devnet-stack-code-stamp.test.ts",
  "./tests/devnet-stack-dist-freshness.test.ts",
  "./tests/devnet-stack-endurance-reasons.test.ts",
  "./tests/devnet-stack-endurance-supervision.test.ts",
  "./tests/devnet-stack-exec.test.ts",
  "./tests/devnet-stack-fault-journey.test.ts",
  "./tests/devnet-stack-fresh-controller.test.ts",
  "./tests/devnet-stack-funding-budget.test.ts",
  "./tests/devnet-stack-journal-lock.test.ts",
  "./tests/devnet-stack-journey-fee-baseline.test.ts",
  "./tests/devnet-stack-journey-fee-collection.test.ts",
  "./tests/devnet-stack-journey-settlement-failfast.test.ts",
  "./tests/devnet-stack-lock-process.test.ts",
  "./tests/devnet-stack-native-block-admission.test.ts",
  "./tests/devnet-stack-native-stream-initial-acknowledgement.test.ts",
  "./tests/devnet-stack-node-slot-config.test.ts",
  "./tests/devnet-stack-reserve-float.test.ts",
  "./tests/devnet-stack-service-hold.test.ts",
  "./tests/devnet-stack-service-readiness.test.ts",
  "./tests/devnet-stack-supervisor-refusal.test.ts",
  "./tests/devnet-stack-up-wiring.test.ts",
  "./tests/devnet-stack-validated-probe-supervisor.test.ts",
  "./tests/devnet-stack-warm-cache.test.ts",
  "./tests/e2e-finalize-stack-run.test.ts",
  "./tests/e2e-service-supervisor.test.ts",
  "./tests/e2e-stress-l2-throughput.test.ts",
  "./tests/full-stack-celestia.test.ts",
  "./tests/full-stack-deployment-l1-access.test.ts",
  "./tests/full-stack-deployment.test.ts",
  "./tests/full-stack-locks.test.ts",
  "./tests/full-stack-origin.test.ts",
  "./tests/full-stack-payout.test.ts",
  "./tests/full-stack-public-monitoring.test.ts",
  "./tests/full-stack-release.test.ts",
  "./tests/full-stack-watcher.test.ts",
  "./tests/full-stack.test.ts",
  "./tests/operator-compose-follower.test.ts",
  "./tests/sharded-plan.test.ts",
  "./tests/sign-deployment-release.test.ts",
  "./tests/stress-corpus.test.ts",
  "./tests/stress-open-loop-hardening.test.ts",
  "./tests/stress-open-loop-placement.test.ts",
  "./tests/stress-route-clients.test.ts",
  "./tests/stress-wallets.ledger-exact-signature.test.ts",
  "./tests/stress-wallets.test.ts",
  "./tests/transfer-check.test.ts",
  "./tests/wallets-fund.test.ts",
];

// Sign a public release and open it as public listen does, or run operator-2's
// node on a public stack's deployment, so they compile the preprod-public
// profile against a blueprint built for it.
const preprodPublicTests = [
  "./tests/sign-deployment-release.public.test.ts",
  "./tests/full-stack-public-release.test.ts",
  "./tests/full-stack-public-node-containers.test.ts",
  "./tests/full-stack-attached-public.test.ts",
];
// Load a preprod-public stack configuration, which needs only the compiled
// profile.
const preprodPublicStackTests = ["./tests/full-stack-public-config.test.ts"];
// The same for the preprod-rehearsal profile, which takes the public route,
// and for loading operator-2's node attached to such a stack.
const preprodRehearsalStackTests = [
  "./tests/full-stack-rehearsal-config.test.ts",
  "./tests/full-stack-attached-public-config.test.ts",
];

export default defineConfig({
  plugins: [rawSqlLoaderPlugin()],
  test: {
    maxWorkers: maxForks,
    reporters: [["default", { summary: false }]],
    // Workspace packages load from a per-run source bundle; files that need
    // them module-by-module run in `<name>:source`.
    projects: [
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            ...sharedForksPool({ maxForks }),
            sequence: { groupOrder: 0 },
            name: "midgard-node-tools:pure",
            include: pureSharedTests,
          },
        },
        { packageDirectory },
      ),
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            ...isolatedForksPool({ maxForks }),
            sequence: { groupOrder: 1 },
            name: "midgard-node-tools",
            // On the project, so the bundle serves the mg-sequencer helpers it
            // imports (see `workspaceBundleProjects`).
            globalSetup: ["./tests/global-setup.ts"],
            setupFiles,
            include: ["./tests/**/*.test.ts"],
            exclude: [
              ...configDefaults.exclude,
              ...pureSharedTests,
              ...preprodPublicTests,
              ...preprodPublicStackTests,
              ...preprodRehearsalStackTests,
            ],
          },
        },
        { packageDirectory },
      ),
      ...workspaceBundleProjects(
        {
          extends: true,
          plugins: [preprodPublicPlugin()],
          test: {
            ...isolatedForksPool({ maxForks }),
            sequence: { groupOrder: 1 },
            name: "preprod-public-release",
            include: preprodPublicTests,
            globalSetup: [preprodPublicSetup],
            setupFiles,
            env: {
              MIDGARD_DEPLOYMENT_PROFILE: "preprod-public",
              MIDGARD_REAL_BLUEPRINT_PATH: preprodPublicBlueprint,
            },
          },
        },
        {
          packageDirectory,
          sourceTransforms: [preprodPublicSourceTransform],
        },
      ),
      ...workspaceBundleProjects(
        {
          extends: true,
          plugins: [preprodPublicPlugin()],
          test: {
            ...isolatedForksPool({ maxForks }),
            sequence: { groupOrder: 1 },
            name: "preprod-public-stack",
            include: preprodPublicStackTests,
            setupFiles,
            env: { MIDGARD_DEPLOYMENT_PROFILE: "preprod-public" },
          },
        },
        {
          packageDirectory,
          sourceTransforms: [preprodPublicSourceTransform],
        },
      ),
      ...workspaceBundleProjects(
        {
          extends: true,
          plugins: [preprodRehearsalPlugin()],
          test: {
            ...isolatedForksPool({ maxForks }),
            sequence: { groupOrder: 1 },
            name: "preprod-rehearsal-stack",
            include: preprodRehearsalStackTests,
            setupFiles,
            env: { MIDGARD_DEPLOYMENT_PROFILE: "preprod-rehearsal" },
          },
        },
        {
          packageDirectory,
          sourceTransforms: [preprodRehearsalSourceTransform],
        },
      ),
    ],
    testTimeout: 420_000,
    ...(bail === undefined ? {} : { bail }),
    environment: "node",
  },
  environments: midgardSourceEnvironments(),
  esbuild: {
    target: "es2022",
  },
});
