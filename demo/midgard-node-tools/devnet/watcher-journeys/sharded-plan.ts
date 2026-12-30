import { existsSync, readFileSync, writeFileSync } from "node:fs";
import { basename, join, resolve } from "node:path";

import { parse as parseDotenv } from "dotenv";

import {
  MAX_CARDANO_SOCKET_PATH_BYTES,
  type RunEnv,
} from "../../src/devnet-stack/layout.js";
import {
  rewriteRunEnvText,
  slugForRunDir,
} from "../../src/devnet-stack/warm-cache.js";
import { journeyFamilyDirectory } from "./artifacts.js";

/** Synthetic category key for the forced invalid-marked-valid journey. */
export const FORCED_INVALID_MARKED_VALID_CATEGORY =
  "forced-invalid-marked-valid";

/**
 * Base port offset strictly above `scripts/lib/worktree-identity.mjs`'s
 * `10..990` linked-worktree offset range so sharded runs never collide with
 * sibling worktrees' default devnet ports (`OGMIOS >= 3537`, `KUPO >= 3642`,
 * `POSTGRES >= 6744`).
 */
export const SHARDED_PORT_BASE_OFFSET = 1200;
/** Per-worktree-bucket port stride (1 template + up to 19 shards × 10). */
export const SHARDED_WORKTREE_STRIDE = 200;

const baseStrideForWorktree = (portOffset: number): number =>
  SHARDED_PORT_BASE_OFFSET +
  Math.floor(portOffset / 10) * SHARDED_WORKTREE_STRIDE;

/** Allocates template L1 ports strictly above sibling worktree defaults. */
export const planTemplatePorts = (portOffset: number) => {
  const stride = baseStrideForWorktree(portOffset);
  return {
    ogmiosPort: 2337 + stride,
    kupoPort: 2442 + stride,
    postgresPort: 5544 + stride,
  };
};

/** Exact `result.json` path matching `artifacts.ts` (including `transition-trace`). */
export const shardFamilyResultPath = (
  shardDir: string,
  familyName: string,
): string => join(journeyFamilyDirectory(shardDir, familyName), "result.json");

/**
 * Builds the environment for one shard child process, handling forced-only
 * shards without passing an empty category list to `selectJourneyFixtures`.
 */
export const buildShardProcessEnv = (input: {
  readonly shard: Pick<
    PlannedShard,
    "shardDir" | "categories" | "includeForcedInvalid"
  >;
  readonly blueprintPath: string;
  readonly baseEnv?: NodeJS.ProcessEnv;
}): NodeJS.ProcessEnv => {
  const { shard, blueprintPath, baseEnv = process.env } = input;
  const env: NodeJS.ProcessEnv = {
    ...baseEnv,
    MIDGARD_WATCHER_JOURNEY_RUN_DIR: shard.shardDir,
    MIDGARD_WATCHER_JOURNEY_INCLUDE_FORCED_INVALID: shard.includeForcedInvalid
      ? "true"
      : "false",
    MIDGARD_REAL_BLUEPRINT_PATH: blueprintPath,
  };
  if (shard.categories.length === 0 && shard.includeForcedInvalid) {
    env.MIDGARD_WATCHER_JOURNEY_CATEGORIES = "";
    env.MIDGARD_WATCHER_JOURNEY_FORCED_ONLY = "true";
  } else {
    delete env.MIDGARD_WATCHER_JOURNEY_FORCED_ONLY;
    env.MIDGARD_WATCHER_JOURNEY_CATEGORIES = shard.categories.join(",");
  }
  return env;
};

/**
 * Lean Postgres tuning per sharded isolated-chain container (~90 MiB RSS vs
 * ~600 MiB default), safe across 8–12 concurrent standalone watcher shards.
 */
export const SHARDED_POSTGRES_TUNING: Readonly<Record<string, string>> =
  Object.freeze({
    MIDGARD_ISOLATED_CHAIN_POSTGRES_MAX_CONNECTIONS: "64",
    MIDGARD_ISOLATED_CHAIN_POSTGRES_SHARED_BUFFERS: "64MB",
    MIDGARD_ISOLATED_CHAIN_POSTGRES_EFFECTIVE_CACHE_SIZE: "256MB",
    MIDGARD_ISOLATED_CHAIN_POSTGRES_WORK_MEM: "4MB",
    MIDGARD_ISOLATED_CHAIN_POSTGRES_MAINTENANCE_WORK_MEM: "32MB",
    MIDGARD_ISOLATED_CHAIN_POSTGRES_MAX_WAL_SIZE: "256MB",
    MIDGARD_ISOLATED_CHAIN_POSTGRES_SYNCHRONOUS_COMMIT: "off",
  });

export type ShardWorkItem = Readonly<{
  name: string;
  forcedInvalid: boolean;
  userEvents: number;
  historyBlocks: number;
  weightSec: number;
}>;

export type ShardAssignment = Readonly<{
  index: number;
  items: readonly ShardWorkItem[];
  categories: readonly string[];
  includeForcedInvalid: boolean;
  estimatedWeightSec: number;
}>;

export type PlannedShard = ShardAssignment &
  Readonly<{
    shardDir: string;
    runId: string;
    composeProject: string;
    ogmiosPort: number;
    kupoPort: number;
    postgresPort: number;
  }>;

/**
 * Estimates wall-clock weight in seconds for LPT bin-packing: direct families
 * complete in ~45s; each staged user event adds `event_wait_ms` (300s) plus
 * block confirmation overhead (~320s).
 */
export const estimateFamilyWeightSec = (input: {
  readonly userEvents?: number;
  readonly historyBlocks?: number;
}): number =>
  45 + (input.userEvents ?? 0) * 320 + (input.historyBlocks ?? 0) * 20;

/**
 * Chooses a RAM- and CPU-safe default shard count (`<= maxShards`, default 8).
 * Each standalone shard uses ~1.6 GiB RSS (cardano-node + ogmios + kupo +
 * lean postgres + host watcher) and ~1–2 vCPU.
 */
export const computeDefaultShardCount = (input: {
  readonly totalItems: number;
  readonly availableRamGb: number;
  readonly cpus: number;
  readonly maxShards?: number;
  readonly reserveRamGb?: number;
  readonly perShardRamGb?: number;
}): number => {
  if (input.totalItems <= 0) return 0;
  const maxShards = input.maxShards ?? 8;
  const reserveRamGb = input.reserveRamGb ?? 6;
  const perShardRamGb = input.perShardRamGb ?? 1.6;
  const byRam = Math.floor(
    Math.max(0, input.availableRamGb - reserveRamGb) / perShardRamGb,
  );
  const byCpu = Math.floor(input.cpus / 2);
  return Math.max(
    1,
    Math.min(input.totalItems, maxShards, Math.max(1, Math.min(byRam, byCpu))),
  );
};

/**
 * Longest-Processing-Time-first (LPT) bin-packing of fault-proof families
 * across `shardCount` shards so heavy `userEvents` families spread evenly.
 */
export const packShardsLpt = (
  items: readonly ShardWorkItem[],
  shardCount: number,
): readonly ShardAssignment[] => {
  if (!Number.isSafeInteger(shardCount) || shardCount < 1)
    throw new Error(`shardCount must be a positive integer, got ${shardCount}`);
  if (items.length === 0) return [];
  const count = Math.min(shardCount, items.length);
  const bins = Array.from({ length: count }, (_, index) => ({
    index,
    items: [] as ShardWorkItem[],
    estimatedWeightSec: 0,
  }));
  const sorted = [...items].sort((left, right) =>
    right.weightSec !== left.weightSec
      ? right.weightSec - left.weightSec
      : left.name < right.name
        ? -1
        : left.name > right.name
          ? 1
          : 0,
  );
  for (const item of sorted) {
    let best = bins[0]!;
    for (let i = 1; i < bins.length; i += 1) {
      if (bins[i]!.estimatedWeightSec < best.estimatedWeightSec)
        best = bins[i]!;
    }
    best.items.push(item);
    best.estimatedWeightSec += item.weightSec;
  }
  return bins.map((bin) => ({
    index: bin.index,
    items: bin.items,
    categories: bin.items
      .filter((item) => !item.forcedInvalid)
      .map((item) => item.name),
    includeForcedInvalid: bin.items.some((item) => item.forcedInvalid),
    estimatedWeightSec: bin.estimatedWeightSec,
  }));
};

/**
 * Guards every shard directory against both the watcher's non-`/tmp` durable
 * storage check (`mg-challenger`) and Linux's 108-byte `sockaddr_un.sun_path`
 * limit (enforced at 100 UTF-8 bytes for `cardano/ipc/node.socket`).
 */
export const validateShardBaseDir = (
  baseDir: string,
  shardCount: number,
  runTag?: string,
): void => {
  const normalized = resolve(baseDir);
  if (normalized === "/tmp" || normalized.startsWith("/tmp/"))
    throw new Error(
      `Shard base directory ${normalized} must not be under /tmp (mg-challenger refuses /tmp durable storage paths); pass a short path outside /tmp via --run-dir`,
    );
  const templateLeaf =
    runTag === undefined ? "tpl" : `tpl-${slugForRunDir(runTag)}`;
  const candidates = [
    join(normalized, templateLeaf),
    ...Array.from({ length: shardCount }, (_, index) =>
      join(normalized, `s${index}`),
    ),
  ];
  for (const dir of candidates) {
    const socketPath = join(dir, "cardano/ipc/node.socket");
    const bytes = Buffer.byteLength(socketPath, "utf8");
    if (bytes > MAX_CARDANO_SOCKET_PATH_BYTES) {
      throw new Error(
        `Shard socket path ${socketPath} is ${bytes} bytes, exceeding the ${MAX_CARDANO_SOCKET_PATH_BYTES}-byte sun_path limit; pass a shorter --run-dir outside /tmp`,
      );
    }
  }
};

/**
 * Assigns short shard paths, unique Compose project names, and non-overlapping
 * Ogmios/Kupo/Postgres host ports shifted above `worktree-identity`'s `10..990`
 * offset range (`>= 1200`) so shards never collide with sibling worktrees.
 */
export const planShards = (input: {
  readonly baseDir: string;
  readonly assignments: readonly ShardAssignment[];
  readonly worktreeHash?: string;
  readonly portOffset: number;
  readonly runTag: string;
}): readonly PlannedShard[] => {
  const baseDir = resolve(input.baseDir);
  validateShardBaseDir(baseDir, input.assignments.length, input.runTag);
  const tag = slugForRunDir(input.runTag);
  const prefix =
    input.worktreeHash === undefined || input.worktreeHash === ""
      ? `midgard_isolated_chain_wj_${tag}`
      : `midgard_isolated_chain_${input.worktreeHash}_wj_${tag}`;
  const template = planTemplatePorts(input.portOffset);
  const allocatedPorts = new Set<number>([
    template.ogmiosPort,
    template.kupoPort,
    template.postgresPort,
  ]);
  const baseStride = baseStrideForWorktree(input.portOffset);
  return input.assignments.map((assignment) => {
    const shardDir = join(baseDir, `s${assignment.index}`);
    const stride = baseStride + (assignment.index + 1) * 10;
    const ogmiosPort = 2337 + stride;
    const kupoPort = 2442 + stride;
    const postgresPort = 5544 + stride;
    for (const port of [ogmiosPort, kupoPort, postgresPort]) {
      if (!Number.isInteger(port) || port < 1 || port > 65535)
        throw new Error(`Invalid shard port ${port}`);
      if (allocatedPorts.has(port))
        throw new Error(`Duplicate shard port ${port}`);
      allocatedPorts.add(port);
    }
    return {
      ...assignment,
      shardDir,
      runId: `wj_${tag}_s${assignment.index}`,
      composeProject: `${prefix}_s${assignment.index}`,
      ogmiosPort,
      kupoPort,
      postgresPort,
    };
  });
};

/**
 * Rewrites `run.env`, `config/config.json`, and `compose.host-paths.json` in a
 * cloned watcher-journey shard directory so Compose mounts, host genesis paths,
 * project names, and ports are 100% isolated from the template and peer shards.
 */
export const rewriteClonedWatcherShardFiles = (input: {
  readonly templateDir: string;
  readonly shard: Pick<
    PlannedShard,
    | "shardDir"
    | "runId"
    | "composeProject"
    | "ogmiosPort"
    | "kupoPort"
    | "postgresPort"
  >;
}): void => {
  const { templateDir, shard } = input;
  const runEnvPath = join(shard.shardDir, "run.env");
  const currentEnvText = readFileSync(runEnvPath, "utf8");
  const parsed = parseDotenv(currentEnvText);
  const withTuning = {
    ...parsed,
    ...SHARDED_POSTGRES_TUNING,
  };
  const tuningText = `${Object.entries(withTuning)
    .map(([key, value]) => `${key}=${value}`)
    .join("\n")}\n`;
  writeFileSync(
    runEnvPath,
    rewriteRunEnvText(tuningText, {
      runId: shard.runId,
      runDir: shard.shardDir,
      composeProject: shard.composeProject,
      ogmiosPort: shard.ogmiosPort,
      kupoPort: shard.kupoPort,
      postgresPort: shard.postgresPort,
    }),
    { mode: 0o600 },
  );

  const configPath = join(shard.shardDir, "config/config.json");
  if (existsSync(configPath)) {
    const config = JSON.parse(readFileSync(configPath, "utf8")) as Record<
      string,
      unknown
    >;
    const rewrittenConfig = Object.fromEntries(
      Object.entries(config).map(([key, value]) => [
        key,
        key.endsWith("GenesisFile") && typeof value === "string"
          ? join(shard.shardDir, "genesis", basename(value))
          : value,
      ]),
    );
    writeFileSync(configPath, `${JSON.stringify(rewrittenConfig, null, 2)}\n`);
  }

  const hostPathsFile = join(shard.shardDir, "compose.host-paths.json");
  if (existsSync(hostPathsFile)) {
    const raw = readFileSync(hostPathsFile, "utf8");
    writeFileSync(hostPathsFile, raw.replaceAll(templateDir, shard.shardDir));
  }
};

export const readShardPostgresImage = (runEnvPath: string): string => {
  const env = parseDotenv(readFileSync(runEnvPath, "utf8"));
  const image = env.MIDGARD_ISOLATED_CHAIN_POSTGRES_IMAGE;
  if (!image) throw new Error(`${runEnvPath} missing POSTGRES_IMAGE`);
  return image;
};

export type ShardTemplateMeta = Readonly<{
  schemaVersion: "midgard-wj-warm-v1";
  cacheKey: string;
  templateDir: string;
  tipSlot: number;
  capturedAtMs: number;
  postgresImage: string;
}>;

export type RunEnvPorts = Pick<
  RunEnv,
  "ogmiosPort" | "kupoPort" | "postgresPort"
>;
