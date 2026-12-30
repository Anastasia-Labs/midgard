import { readdirSync, readFileSync } from "node:fs";
import { join, relative } from "node:path";
import { fileURLToPath } from "node:url";

import {
  blueprintStampGlobalSetup,
  computeSafeMaxForks,
  isolatedForksPool,
  midgardSourceEnvironments,
  rawSqlLoaderPlugin,
  runSharedFixturesGlobalSetup,
  sharedForksPool,
  workspaceBundleProjects,
} from "@al-ft/midgard-test-support/vitest";
import { configDefaults, defineConfig } from "vitest/config";

const PACKAGE_DIR = fileURLToPath(new URL(".", import.meta.url));
const ISOLATED_PATTERN =
  /@lucid-evolution\/|cardano-multiplatform-lib|\bEmulator\b|postgres-database|postgresTestDatabases|fork-sim-postgres-shard|committee-store|held-blocks|committee-members|backfill-members|member-networks|test-producer|runtime-chain|landing-chain|retention-chain|openHeldBlocks|closedHeldBlocksDatabase|openTestCommitteeStore|PostgresCommitteeStore|startTestBuilder|config\.load-committee-config|availability-(?:discovery|responder)|\bvi\.(?:mock|doMock|unmock|resetModules|stubEnv|stubGlobal)\b|process\.env\.[A-Z0-9_]+\s*=|delete\s+process\.env|committee-load/u;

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
  envVar: "MIDGARD_DA_COMMITTEE_FORKS",
  perForkRssGb: 1.5,
  maxCap: 4,
  ciCap: 2,
});

const GLOBAL_SETUP = [
  blueprintStampGlobalSetup,
  runSharedFixturesGlobalSetup,
  "./tests/global-setup.ts",
];

const sharedProjects = workspaceBundleProjects(
  {
    extends: true,
    test: {
      name: "da-committee-node",
      include: configDefaults.include,
      exclude: [
        ...configDefaults.exclude,
        "**/dist/**",
        ...ISOLATED_TESTS,
        ...CLI_EXCLUDES,
      ],
      globalSetup: GLOBAL_SETUP,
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
      name: "da-committee-node-isolated",
      include: ISOLATED_TESTS,
      exclude: [...configDefaults.exclude, "**/dist/**", ...CLI_EXCLUDES],
      globalSetup: GLOBAL_SETUP,
      ...isolatedForksPool({ maxForks: FORKS }),
    },
  },
  { packageDirectory: PACKAGE_DIR },
);

export default defineConfig({
  // The deployment input is derived through midgard-node's sources, which
  // import their schema as raw SQL.
  plugins: [rawSqlLoaderPlugin()],
  test: {
    environment: "node",
    // Vitest 4 narrowed `restoreMocks` to `vi.spyOn` spies; `mockReset` keeps
    // the Vitest 3 reset of every `vi.fn` (implementation, once-queue, calls)
    // before each test, so a module-scope mock cannot carry state forward.
    restoreMocks: true,
    mockReset: true,
    // Suites drop their test databases in `afterAll`; each `DROP DATABASE …
    // WITH (FORCE)` can outlast the 10 s hook default on a loaded CI runner.
    hookTimeout: 120_000,
    projects: [...isolatedProjects, ...sharedProjects],
  },
  environments: midgardSourceEnvironments(),
});
