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
const ISOLATED_TESTS = discoverTestFiles({
  packageDirectory: PACKAGE_DIR,
  match: DEFAULT_ISOLATED_TEST_PATTERN,
});
const CLI_EXCLUDES = parseCliExcludes();

const MAX_FORKS = computeSafeMaxForks({
  envVar: "MIDGARD_REPLICA_FORKS",
  perForkRssGb: 0.5,
  maxCap: 6,
  ciCap: 4,
});

const sharedProjects = workspaceBundleProjects(
  {
    extends: true,
    test: {
      name: "midgard-replica",
      include: ["./tests/**/*.test.ts"],
      exclude: [...configDefaults.exclude, ...ISOLATED_TESTS, ...CLI_EXCLUDES],
      ...sharedForksPool({ maxForks: MAX_FORKS }),
    },
  },
  { packageDirectory: PACKAGE_DIR },
).map((project) =>
  project.test.name.endsWith(":source")
    ? { ...project, test: { ...project.test, isolate: true } }
    : project,
);

const isolatedProjects =
  ISOLATED_TESTS.length === 0
    ? []
    : workspaceBundleProjects(
        {
          extends: true,
          test: {
            name: "midgard-replica-isolated",
            include: ISOLATED_TESTS,
            exclude: [...configDefaults.exclude, ...CLI_EXCLUDES],
            ...isolatedForksPool({ maxForks: MAX_FORKS }),
          },
        },
        { packageDirectory: PACKAGE_DIR },
      );

export default defineConfig({
  environments: midgardSourceEnvironments(),
  test: {
    testTimeout: 60_000,
    hookTimeout: 120_000,
    projects: [...isolatedProjects, ...sharedProjects],
  },
});
