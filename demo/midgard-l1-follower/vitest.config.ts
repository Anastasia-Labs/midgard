import { readdirSync, readFileSync } from "node:fs";
import { join, relative } from "node:path";
import { fileURLToPath } from "node:url";

import {
  computeSafeMaxForks,
  isolatedForksPool,
  midgardSourceEnvironments,
  sharedForksPool,
  workspaceBundleProjects,
} from "@al-ft/midgard-test-support/vitest";
import { configDefaults, defineConfig } from "vitest/config";

const PACKAGE_DIR = fileURLToPath(new URL(".", import.meta.url));
const ISOLATED_PATTERN =
  /@lucid-evolution\/|cardano-multiplatform-lib|anastasia-labs\/cardano-multiplatform|testDatabases|openPostgresFactStore|\bvi\.(?:mock|doMock|unmock|resetModules|stubEnv|stubGlobal)\b|process\.env\.[A-Z0-9_]+\s*=|delete\s+process\.env/u;

const listIsolatedTests = (): string[] => {
  const found: string[] = [];
  const walk = (dir: string): void => {
    for (const entry of readdirSync(dir, { withFileTypes: true })) {
      if (entry.name === "node_modules" || entry.name === "dist") continue;
      const full = join(dir, entry.name);
      if (entry.isDirectory()) walk(full);
      else if (
        /\.test\.tsx?$/u.test(entry.name) &&
        ISOLATED_PATTERN.test(readFileSync(full, "utf8"))
      ) {
        found.push(`./${relative(PACKAGE_DIR, full).split("\\").join("/")}`);
      }
    }
  };
  walk(join(PACKAGE_DIR, "tests"));
  return found.sort();
};

const cliExcludes = (): string[] => {
  const out: string[] = [];
  for (let i = 2; i < process.argv.length; i += 1) {
    const arg = process.argv[i];
    if (arg === "--exclude" && process.argv[i + 1] !== undefined) {
      out.push(process.argv[++i]!);
    } else if (arg?.startsWith("--exclude=") === true) {
      out.push(arg.slice("--exclude=".length));
    }
  }
  return out;
};

const ISOLATED_TESTS = listIsolatedTests();
const CLI_EXCLUDES = cliExcludes();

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
