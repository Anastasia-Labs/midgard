import path from "node:path";
import { fileURLToPath } from "node:url";

import {
  blueprintStampGlobalSetup,
  computeSafeMaxForks,
  discoverTestFiles,
  isolatedForksPool,
  midgardSourceEnvironments,
  parseCliExcludes,
  sharedForksPool,
  workspaceBundleProjects,
} from "@al-ft/midgard-test-support/vitest";
import { configDefaults, defineConfig } from "vitest/config";

const PACKAGE_DIR = fileURLToPath(new URL(".", import.meta.url));
const ISOLATED_PATTERN =
  /\bEmulator\b|makeEmulator|@lucid-evolution\/uplc|scalus-uplc|uplc-evaluator|deep-datum|lucid-inline-datum|lucid-plutus-data|\bvi\.(?:mock|doMock|unmock|resetModules|stubEnv|stubGlobal)\b|process\.env\.[A-Z0-9_]+\s*=|delete\s+process\.env/u;

const ISOLATED_TESTS = discoverTestFiles({
  packageDirectory: PACKAGE_DIR,
  match: ISOLATED_PATTERN,
});
const CLI_EXCLUDES = parseCliExcludes();

const FORKS = computeSafeMaxForks({
  envVar: "MIDGARD_SDK_FORKS",
  perForkRssGb: 1.0,
  maxCap: 8,
  ciCap: 4,
});

const sharedProjects = workspaceBundleProjects(
  {
    extends: true,
    test: {
      name: "sdk",
      include: ["./tests/**/*.test.{ts,tsx}"],
      exclude: [...configDefaults.exclude, ...ISOLATED_TESTS, ...CLI_EXCLUDES],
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
      name: "sdk-isolated",
      include: ISOLATED_TESTS,
      exclude: [...configDefaults.exclude, ...CLI_EXCLUDES],
      ...isolatedForksPool({ maxForks: FORKS }),
    },
  },
  { packageDirectory: PACKAGE_DIR },
);

export default defineConfig({
  test: {
    // Refuses the run when onchain/plutarch/plutus.json is stale.
    globalSetup: [blueprintStampGlobalSetup],
    testTimeout: 30_000,
    reporters: "verbose",
    projects: [...sharedProjects, ...isolatedProjects],
  },
  resolve: {
    alias: {
      "@": path.resolve(PACKAGE_DIR, "./src"),
    },
  },
  environments: midgardSourceEnvironments(),
});
