import { readdirSync, readFileSync } from "node:fs";
import { join, relative } from "node:path";
import { fileURLToPath } from "node:url";

import { durationShards } from "@al-ft/midgard-test-support/duration-shards";
import {
  blueprintStampGlobalSetup,
  computeSafeMaxForks,
  isolatedForksPool,
  midgardSourceEnvironments,
  sharedForksPool,
  workspaceBundleProjects,
} from "@al-ft/midgard-test-support/vitest";
import { configDefaults, defineConfig } from "vitest/config";

const PACKAGE_DIR = fileURLToPath(new URL(".", import.meta.url));
const WORKER_THREAD_TESTS = "./tests/**/*.worker-thread.test.ts";

// Keep WASM/Lucid/UPLC/native-evaluator/mock/env-mutating files isolated per
// file; run the remaining ~145 pure TS files in warm shared forks.
const ISOLATED_PATTERN =
  /@lucid-evolution\/|cardano-multiplatform-lib|anastasia-labs\/cardano-multiplatform|scalus-uplc|uplc-evaluator|\bEmulator\b|native-validator|plutus-script-evaluator|plutus-script-capability|\bvi\.(?:mock|doMock|unmock|resetModules|stubEnv|stubGlobal)\b|process\.env\.[A-Z0-9_]+\s*=|delete\s+process\.env/u;

const listIsolatedTests = (): string[] => {
  const found: string[] = [];
  const walk = (dir: string): void => {
    for (const entry of readdirSync(dir, { withFileTypes: true })) {
      if (entry.name === "node_modules" || entry.name === "dist") continue;
      const full = join(dir, entry.name);
      if (entry.isDirectory()) walk(full);
      else if (
        /\.test\.tsx?$/u.test(entry.name) &&
        !entry.name.endsWith(".worker-thread.test.ts") &&
        // Breadth registrations import their Lucid fixtures indirectly.
        (entry.name.startsWith("data-breadth-boundary-") ||
          ISOLATED_PATTERN.test(readFileSync(full, "utf8")))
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
const TEST_EXCLUDES = cliExcludes();
if (process.env.MIDGARD_BOUNDARY_CORPUS_JSONL !== undefined) {
  // The corpus generator collects all kinds from the original file.
  TEST_EXCLUDES.push("./tests/data-breadth-boundary-*.test.ts");
}

const FORKS = computeSafeMaxForks({
  envVar: "MIDGARD_VALIDATION_FORKS",
  // A single maximum-breadth fork peaked at 3.66 GiB locally.
  perForkRssGb: 4,
  maxCap: 8,
  ciCap: 4,
});

const sharedProjects = workspaceBundleProjects(
  {
    extends: true,
    test: {
      name: "validation",
      include: ["./tests/**/*.test.{ts,tsx}"],
      exclude: [
        ...configDefaults.exclude,
        WORKER_THREAD_TESTS,
        ...ISOLATED_TESTS,
        ...TEST_EXCLUDES,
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
      name: "validation-isolated",
      include: ISOLATED_TESTS,
      exclude: [...configDefaults.exclude, ...TEST_EXCLUDES],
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
    ...durationShards({
      tablePath: join(PACKAGE_DIR, "tests/support/slow-file-durations.json"),
      reporters: ["verbose" as const],
    }),
    projects: [
      ...isolatedProjects,
      ...sharedProjects,
      {
        // Depth cases that must also hold on a worker thread's stack, where
        // the node's validation worker runs the same code.
        extends: true,
        test: {
          name: "validation-worker-thread",
          include: [WORKER_THREAD_TESTS],
          exclude: [...configDefaults.exclude, ...TEST_EXCLUDES],
          pool: "threads",
          maxWorkers: FORKS,
        },
      },
    ],
  },
  environments: midgardSourceEnvironments(),
});
