import { fileURLToPath } from "node:url";

import {
  computeSafeMaxForks,
  DEFAULT_ISOLATED_TEST_PATTERN,
  discoverTestFiles,
  isolatedForksPool,
  midgardSourceEnvironments,
  parseCliExcludes,
  sharedForksPool,
  workspaceBundleProjects,
} from "@al-ft/midgard-test-support/vitest";
import { configDefaults, defineConfig } from "vitest/config";

const PACKAGE_DIR = fileURLToPath(new URL(".", import.meta.url));
const EXTRA_ISOLATED_PATTERN =
  /@lucid-evolution\/|cardano-multiplatform-lib|anastasia-labs\/cardano-multiplatform|testDatabases|openPostgresFactStore/u;
const ISOLATED_TESTS = discoverTestFiles({
  packageDirectory: PACKAGE_DIR,
  match: (_rel, source) =>
    DEFAULT_ISOLATED_TEST_PATTERN.test(source) ||
    EXTRA_ISOLATED_PATTERN.test(source),
});
const CLI_EXCLUDES = parseCliExcludes();

const FORKS = computeSafeMaxForks({
  envVar: "MIDGARD_L1_FOLLOWER_FORKS",
  perForkRssGb: 0.6,
  maxCap: 6,
  ciCap: 4,
});

const sharedProjects = workspaceBundleProjects(
  {
    extends: true,
    test: {
      name: "l1-follower",
      include: ["tests/**/*.test.ts"],
      exclude: [
        ...configDefaults.exclude,
        "**/dist/**",
        ...CLI_EXCLUDES,
        ...ISOLATED_TESTS,
      ],
      ...sharedForksPool({ maxForks: FORKS }),
    },
  },
  { packageDirectory: PACKAGE_DIR },
).map((project) =>
  project.test.name.endsWith(":source")
    ? { ...project, test: { ...project.test, isolate: true } }
    : project,
);

const isolatedProjects = workspaceBundleProjects(
  {
    extends: true,
    test: {
      name: "l1-follower-isolated",
      include: ISOLATED_TESTS,
      exclude: [...configDefaults.exclude, "**/dist/**", ...CLI_EXCLUDES],
      ...isolatedForksPool({ maxForks: FORKS }),
    },
  },
  { packageDirectory: PACKAGE_DIR },
);

export default defineConfig({
  test: {
    environment: "node",
    // The property tests run 10^4 random apply/rollback operations on Postgres.
    testTimeout: 900_000,
    hookTimeout: 120_000,
    projects: [...isolatedProjects, ...sharedProjects],
  },
  environments: midgardSourceEnvironments(),
});
