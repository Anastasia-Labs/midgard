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
const WORKER_THREAD_TESTS = "./tests/**/*.worker-thread.test.ts";

// Files touching WASM/Lucid/CML, module-level mocking, or shared beforeAll
// catalogues stay isolated per file; the remaining pure TS files share warm
// fork workers without CML preload.
const ISOLATED_PATTERN =
  /@lucid-evolution\/|cardano-multiplatform-lib|anastasia-labs\/cardano-multiplatform|\bvi\.(?:mock|doMock|unmock|resetModules|stubEnv|stubGlobal)\b|process\.env\.[A-Z0-9_]+\s*=|delete\s+process\.env/u;
const ISOLATED_FILES = new Set([
  "./tests/deployment-profile.test.ts",
  "./tests/deployment-release.test.ts",
]);

const listIsolatedTests = (): string[] => {
  const found: string[] = [];
  const walk = (dir: string): void => {
    for (const entry of readdirSync(dir, { withFileTypes: true })) {
      if (entry.name === "node_modules" || entry.name === "dist") continue;
      const full = join(dir, entry.name);
      if (entry.isDirectory()) walk(full);
      else if (
        /\.test\.tsx?$/u.test(entry.name) &&
        !entry.name.endsWith(".worker-thread.test.ts")
      ) {
        const rel = `./${relative(PACKAGE_DIR, full).split("\\").join("/")}`;
        if (
          ISOLATED_FILES.has(rel) ||
          ISOLATED_PATTERN.test(readFileSync(full, "utf8"))
        ) {
          found.push(rel);
        }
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
  envVar: "MIDGARD_CORE_FORKS",
  perForkRssGb: 0.7,
  maxCap: 8,
  ciCap: 4,
});

const sharedProjects = workspaceBundleProjects(
  {
    extends: true,
    test: {
      name: "core",
      include: ["./tests/**/*.test.{ts,tsx}"],
      exclude: [
        ...configDefaults.exclude,
        WORKER_THREAD_TESTS,
        ...ISOLATED_TESTS,
        ...CLI_EXCLUDES,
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
      name: "core-isolated",
      include: ISOLATED_TESTS,
      exclude: [...configDefaults.exclude, ...CLI_EXCLUDES],
      ...isolatedForksPool({ maxForks: FORKS }),
    },
  },
  { packageDirectory: PACKAGE_DIR },
);

export default defineConfig({
  test: {
    reporters: "verbose",
    projects: [
      ...isolatedProjects,
      ...sharedProjects,
      {
        // Depth cases that must also hold on a worker thread's stack, where
        // the node's validation worker runs the same code.
        extends: true,
        test: {
          name: "core-worker-thread",
          include: [WORKER_THREAD_TESTS],
          exclude: [...configDefaults.exclude, ...CLI_EXCLUDES],
          pool: "threads",
          maxWorkers: FORKS,
        },
      },
    ],
  },
  environments: midgardSourceEnvironments(),
});
