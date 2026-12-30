/**
 * Test environment defaults and the per-worker Postgres shard.
 *
 * This module has no vitest and no `@/` imports on purpose: `vitest.config.ts`
 * and `tests/global-setup.ts` both need the shard vocabulary before any test
 * worker exists, and `tests/pin-database-shard.ts` applies the env inside one.
 */
import { readFileSync } from "node:fs";
import { availableParallelism, freemem } from "node:os";
import { dirname } from "node:path";
import { fileURLToPath } from "node:url";

import { disposableDatabaseName } from "@al-ft/midgard-test-support/database-identity";

import {
  testDatabasePrefix,
  worktreeIdentity,
} from "../../../scripts/lib/worktree-identity.mjs";

export const parsePositiveInteger = (
  raw: string | undefined,
): number | undefined => {
  if (raw === undefined) {
    return undefined;
  }
  const parsed = Number(raw.trim());
  if (!Number.isInteger(parsed) || parsed < 1) {
    return undefined;
  }
  return parsed;
};

/**
 * Shared dynamic fork sizing parameters passed to Wave 0's
 * `computeSafeMaxForks` in `vitest.config.ts`.
 */
export const NODE_TEST_FORKS_OPTIONS = {
  envVar: "MIDGARD_NODE_TEST_FORKS",
  perForkRssGb: 1.5,
  maxCap: 12,
  ciCap: 4,
} as const;

const BYTES_PER_GIB = 1024 ** 3;
const MIN_FORKS = 2;
const RESERVE_RAM_GB = 6;
const CPU_FRACTION = 0.5;

const availableMemoryGb = (): number => {
  let hostBytes: number | undefined;
  try {
    const match = /^MemAvailable:\s+(\d+)\s+kB$/mu.exec(
      readFileSync("/proc/meminfo", "utf8"),
    );
    if (match !== null) {
      hostBytes = Number(match[1]) * 1024;
    }
  } catch {
    // Non-Linux hosts or restricted /proc fall back to os.freemem().
  }
  hostBytes ??= freemem();
  let cgroupBytes: number | undefined;
  for (const [limitPath, usagePath] of [
    ["/sys/fs/cgroup/memory.max", "/sys/fs/cgroup/memory.current"],
    [
      "/sys/fs/cgroup/memory/memory.limit_in_bytes",
      "/sys/fs/cgroup/memory/memory.usage_in_bytes",
    ],
  ] as const) {
    try {
      const rawLimit = readFileSync(limitPath, "utf8").trim();
      if (rawLimit === "max" || rawLimit === "") continue;
      const limit = Number(rawLimit);
      const usage = Number(readFileSync(usagePath, "utf8").trim());
      if (Number.isFinite(limit) && limit > 0 && Number.isFinite(usage)) {
        cgroupBytes = Math.max(0, limit - usage);
        break;
      }
    } catch {
      // File absent on non-Linux or mismatched cgroup version.
    }
  }
  const effectiveBytes =
    cgroupBytes === undefined ? hostBytes : Math.min(hostBytes, cgroupBytes);
  return effectiveBytes / BYTES_PER_GIB;
};

/**
 * How many test files may run at once. Overridable with
 * `MIDGARD_NODE_TEST_FORKS` (or globally capped by `MIDGARD_TEST_MAX_FORKS`);
 * scales with available RAM and CPUs locally and stays capped at 4 on CI.
 * Kept free of `@al-ft/midgard-test-support/vitest` imports so test workers
 * loading `pin-database-shard.ts` never import config-time modules.
 */
export const testMaxForks = (): number => {
  const explicit = parsePositiveInteger(
    process.env[NODE_TEST_FORKS_OPTIONS.envVar],
  );
  if (explicit !== undefined) return explicit;
  const isCi = process.env.CI === "true" || process.env.CI === "1";
  const forks = isCi
    ? NODE_TEST_FORKS_OPTIONS.ciCap
    : Math.min(
        NODE_TEST_FORKS_OPTIONS.maxCap,
        Math.max(
          MIN_FORKS,
          Math.min(
            Math.floor(availableParallelism() * CPU_FRACTION),
            Math.floor(
              Math.max(0, availableMemoryGb() - RESERVE_RAM_GB) /
                NODE_TEST_FORKS_OPTIONS.perForkRssGb,
            ),
          ),
        ),
      );
  const globalCap = parsePositiveInteger(process.env.MIDGARD_TEST_MAX_FORKS);
  return globalCap === undefined ? forks : Math.min(forks, globalCap);
};

/**
 * The suite never shares one database between concurrently running files.
 *
 * Every database-touching file gets the database of the worker it happens to
 * land on, and a fork pool worker only ever runs one file at a time, so two
 * files can never clear each other's tables mid-assertion. `VITEST_POOL_ID` is
 * the worker slot (1-based); `_w0` is the fallback for anything run outside a
 * pooled worker.
 *
 * `MIDGARD_TEST_DATABASE_PREFIX` lets another package that reuses this shard
 * scheme (midgard-node-tools) keep its own shard family, so two suites on the
 * same server never share a database even when they run concurrently. An
 * explicit value always wins. Without one, the main checkout keeps the
 * historical `midgard_test` and a linked git worktree gets
 * `midgard_test_<hash>` (`scripts/lib/worktree-identity.mjs`), so two
 * checkouts running the suite against the shared server never share a shard
 * either.
 */
export const defaultTestDatabasePrefix = (family: string): string =>
  testDatabasePrefix(
    family,
    worktreeIdentity(dirname(fileURLToPath(import.meta.url))),
  );

export const TEST_DATABASE_PREFIX =
  process.env.MIDGARD_TEST_DATABASE_PREFIX ??
  defaultTestDatabasePrefix("midgard_test");

export const testDatabaseNameForShard = (shard: string | number): string =>
  disposableDatabaseName(TEST_DATABASE_PREFIX, shard);

export const testDatabaseName = (): string =>
  testDatabaseNameForShard(process.env.VITEST_POOL_ID ?? "0");

/** Every shard a run whose pool ids reach `poolIds` can reach. */
export const testDatabaseNames = (poolIds: number): readonly string[] => {
  const names = ["0"];
  for (let shard = 1; shard <= poolIds; shard += 1) {
    names.push(String(shard));
  }
  return names.map(testDatabaseNameForShard);
};

export const TEST_ENV_DEFAULTS: Readonly<Record<string, string>> = {
  L1_OPERATOR_SEED_PHRASE:
    "panther fly crawl express smile lend company blue slogan dawn wall tip angle tomorrow battle myth category vanish misery ocean include salon wood rail",
  L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX:
    "second salad helmet humble left noise inform person swamp surround twice animal fitness sing laundry saddle stove guess cabin rural kidney reject oil fee",
  L1_REFERENCE_SCRIPT_SEED_PHRASE:
    "cactus chalk grit reopen true slight whale sand law sibling silver fringe cement twist process bracket history leopard churn federal coral three hockey fossil",
  L1_REFERENCE_SCRIPT_ADDRESS:
    "addr_test1qpdjresrrk294hy9ndtqly955ldlhy688507shkfxpwtgf39vzk9uwp87k96zkd5yal83h9x0qheeu0lrqp9lldvsqjs5s4ggd",
  NETWORK: "Preprod",
  MIDGARD_DEPLOYMENT_PROFILE: "preprod-testing",
  POSTGRES_HOST: "127.0.0.1",
  POSTGRES_PORT: "5433",
  POSTGRES_USER: "postgres",
  POSTGRES_PASSWORD: "postgres",
  TESTNET_GENESIS_WALLET_SEED_PHRASE_A:
    "panther fly crawl express smile lend company blue slogan dawn wall tip angle tomorrow battle myth category vanish misery ocean include salon wood rail",
  TESTNET_GENESIS_WALLET_SEED_PHRASE_B:
    "second salad helmet humble left noise inform person swamp surround twice animal fitness sing laundry saddle stove guess cabin rural kidney reject oil fee",
  TESTNET_GENESIS_WALLET_SEED_PHRASE_C:
    "cactus chalk grit reopen true slight whale sand law sibling silver fringe cement twist process bracket history leopard churn federal coral three hockey fossil",
};

/**
 * Apply the suite's env defaults and pin this process to its database shard.
 *
 * The shard name is assigned, not defaulted: an ambient `POSTGRES_DB` names the
 * node's own database (CI sets `POSTGRES_DB=midgard` job-wide for the
 * acceptance steps that surround the suite), and honouring it
 * here would put every worker of a parallel run on one database. The refusal
 * below still fires on that ambient value, so an operator who deliberately
 * points the suite at the protected `midgard` database gets the same loud
 * error it has always produced rather than a silent redirect.
 */
export const applyMidgardNodeTestEnv = (): void => {
  const explicitPostgresDb =
    process.env.POSTGRES_DB !== undefined && process.env.POSTGRES_DB !== "";

  for (const [key, value] of Object.entries(TEST_ENV_DEFAULTS)) {
    if (process.env[key] === undefined || process.env[key] === "") {
      process.env[key] = value;
    }
  }

  if (
    process.env.POSTGRES_DB === "midgard" &&
    process.env.MIDGARD_ALLOW_TEST_DATABASE_MIDGARD !== "1" &&
    process.env.CI !== "true"
  ) {
    throw new Error(
      explicitPostgresDb
        ? "Refusing to run Midgard tests against POSTGRES_DB=midgard. Use an isolated test database, or set MIDGARD_ALLOW_TEST_DATABASE_MIDGARD=1 only for an intentionally disposable local environment."
        : "Refusing to default Midgard tests to POSTGRES_DB=midgard. Use an isolated test database.",
    );
  }

  process.env.POSTGRES_DB = testDatabaseName();
};
