import { fileURLToPath } from "node:url";

import {
  isolatedForksPool,
  midgardSourceEnvironments,
  preprodPublicBlueprint,
  preprodPublicPlugin,
  preprodPublicSetup,
  preprodRehearsalPlugin,
  rawSqlLoaderPlugin,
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
  testMaxForks,
} from "../mg-sequencer/tests/test-env.js";

// Own database shards, so a tooling run can never share a database with a
// concurrently running mg-sequencer suite (mg-sequencer/tests/test-env.ts
// explains why two database-touching files must never share one). A linked git
// worktree gets a worktree-specific family; the main checkout keeps
// `midgard_tools_test`.
process.env.MIDGARD_TEST_DATABASE_PREFIX ??=
  defaultTestDatabasePrefix("midgard_tools_test");

const bail = parsePositiveInteger(process.env.MIDGARD_NODE_TEST_BAIL);

// mg-sequencer's shard pin: each file runs on its worker's own shard of this
// package's family, whatever it imports. Declared on every project rather
// than the root, so the workspace bundle serves the mg-sequencer code it
// imports (see `workspaceBundleProjects`).
const setupFiles = ["../mg-sequencer/tests/pin-database-shard.ts"];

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
    ...isolatedForksPool({ maxForks: testMaxForks() }),
    reporters: [["default", { summary: false }]],
    // Workspace packages load from a per-run source bundle; files that need
    // them module-by-module run in `midgard-node-tools:source`.
    projects: [
      ...workspaceBundleProjects(
        {
          extends: true,
          test: {
            name: "midgard-node-tools",
            // On the project, so the bundle serves the mg-sequencer helpers it
            // imports (see `workspaceBundleProjects`).
            globalSetup: ["./tests/global-setup.ts"],
            setupFiles,
            include: ["./tests/**/*.test.ts"],
            exclude: [
              ...configDefaults.exclude,
              ...preprodPublicTests,
              ...preprodPublicStackTests,
              ...preprodRehearsalStackTests,
            ],
          },
        },
        { packageDirectory: fileURLToPath(new URL(".", import.meta.url)) },
      ),
      // Not bundled: its plugin rewrites a midgard-core module.
      {
        extends: true,
        plugins: [preprodPublicPlugin()],
        test: {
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
      // Not bundled: its plugin rewrites a midgard-core module.
      {
        extends: true,
        plugins: [preprodPublicPlugin()],
        test: {
          name: "preprod-public-stack",
          include: preprodPublicStackTests,
          setupFiles,
          env: { MIDGARD_DEPLOYMENT_PROFILE: "preprod-public" },
        },
      },
      // Not bundled: its plugin rewrites a midgard-core module.
      {
        extends: true,
        plugins: [preprodRehearsalPlugin()],
        test: {
          name: "preprod-rehearsal-stack",
          include: preprodRehearsalStackTests,
          setupFiles,
          env: { MIDGARD_DEPLOYMENT_PROFILE: "preprod-rehearsal" },
        },
      },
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
