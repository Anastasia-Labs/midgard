import { createHash } from "node:crypto";
import {
  existsSync,
  globSync,
  mkdirSync,
  readdirSync,
  readFileSync,
  renameSync,
  rmSync,
} from "node:fs";
import { homedir } from "node:os";
import { join, relative, resolve } from "node:path";

import { compose, ogmiosHealth, startL1 } from "./chain.js";
import type { DevnetDaBackend } from "./da-backend.js";
import { writeDurableJson } from "./durable.js";
import { requireSuccess } from "./exec.js";
import type { CommitteeSize } from "./identities.js";
import {
  type Layout,
  pickIsolatedChainPostgresTuningEnv,
  readRunEnv,
  type RunEnv,
} from "./layout.js";
import { acquireLock, ControllerLockBusy } from "./lock.js";
import {
  cloneDevnetTree,
  deriveWorktreeIdentity,
  removeDirectoryWithDockerState,
  rewriteJournalPaths,
  writeRewrittenRunEnv,
} from "./warm-cache-fs.js";

export { rewriteJournalPaths, rewriteRunEnvText } from "./warm-cache-fs.js";

export const WARM_CACHE_SCHEMA_VERSION = "midgard-devnet-warm-cache-v1";
/** Only reuse snapshots that have used at most 50% of the 3k/f forecast horizon. */
const WARM_CACHE_MAX_HORIZON_FRACTION = 0.5;

export type WarmSnapshotMetadata = {
  readonly schemaVersion: typeof WARM_CACHE_SCHEMA_VERSION;
  readonly cacheKey: string;
  readonly templateRunDir: string;
  readonly tipSlot: number;
  readonly capturedAtMs: number;
  readonly postgresImage: string;
};

type ShelleyGenesisForecast = {
  readonly systemStart: string;
  readonly slotLength: number;
  readonly securityParam: number;
  readonly activeSlotsCoeff: number;
};

export const sha256File = (path: string): string =>
  createHash("sha256").update(readFileSync(path)).digest("hex");

const warmCacheRoot = (): string =>
  process.env.MIDGARD_DEVNET_WARM_CACHE_DIR
    ? resolve(process.env.MIDGARD_DEVNET_WARM_CACHE_DIR)
    : join(homedir(), ".cache/midgard-devnet-warm");

/** Hash only the code skipped on a cache hit. The chain scripts include the image pins. */
export const snapshotCacheKey = (
  {
    toolsRoot,
    isolatedScripts,
    blueprintPath,
  }: { toolsRoot: string; isolatedScripts: string; blueprintPath: string },
  settings: Record<string, unknown>,
  watcherSources: string[] = [],
): string => {
  const files = globSync(
    [
      "src/devnet-stack/{funding,funding-budget,deploy,chain,reserve-float*}.ts",
      "devnet/isolated-chain/compose.yaml",
      "../mg-sequencer/src/{deployable-scripts*,index.commands-reference-scripts}.ts",
      "../mg-sequencer/src/transactions/{reference-publication*,reference-scripts*}.ts",
      ...watcherSources,
    ],
    { cwd: toolsRoot },
  );
  for (const entry of readdirSync(isolatedScripts, {
    recursive: true,
    withFileTypes: true,
  }))
    if (entry.isFile())
      files.push(relative(toolsRoot, join(entry.parentPath, entry.name)));
  const payload = {
    ...settings,
    blueprintSha256: sha256File(blueprintPath),
    preprodConfigSha256: sha256File(
      join(toolsRoot, "devnet/preprod/configuration.json"),
    ),
    fundingPolicySha256: sha256File(
      join(toolsRoot, "devnet/preprod/funding-policy.json"),
    ),
    producers: files
      .sort()
      .map((path) => [path, sha256File(join(toolsRoot, path))]),
  };
  return createHash("sha256")
    .update(JSON.stringify(payload))
    .digest("hex")
    .slice(0, 24);
};

export const computeWarmCacheKey = (input: {
  readonly layout: Pick<
    Layout,
    "repoRoot" | "toolsRoot" | "isolatedChainScripts"
  >;
  readonly furtherNodes: number;
  readonly committeeSize: CommitteeSize;
  readonly daBackend: DevnetDaBackend;
  readonly env?: Readonly<Record<string, string | undefined>>;
}): string => {
  const { layout } = input;
  const plutarch = join(layout.repoRoot, "onchain/plutarch");
  const blueprintPath = join(plutarch, "plutus.json");
  return snapshotCacheKey(
    {
      toolsRoot: layout.toolsRoot,
      isolatedScripts: layout.isolatedChainScripts,
      blueprintPath,
    },
    {
      schemaVersion: WARM_CACHE_SCHEMA_VERSION,
      deploymentProfileJson: readFileSync(
        `${blueprintPath}.deployment.json`,
        "utf8",
      ),
      furtherNodes: input.furtherNodes,
      committeeSize: input.committeeSize,
      daBackend: input.daBackend,
      postgresTuning: Object.entries(
        pickIsolatedChainPostgresTuningEnv(input.env ?? process.env),
      ).sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0)),
    },
  );
};

/**
 * Ouroboros Praos forecast horizon check: a single-pool stopped chain can only
 * resume forging if wall-clock slot minus snapshot tip slot stays safely inside
 * `3k / f` (bounded here at 50% of `3k / f` so the cloned run has generous
 * forging headroom).
 */
export const evaluateWarmSnapshotHorizon = (
  genesis: ShelleyGenesisForecast,
  tipSlot: number,
  nowMs = Date.now(),
): {
  readonly usable: boolean;
  readonly gapSlots: number;
  readonly maxGapSlots: number;
  readonly stabilityWindowSlots: number;
} => {
  const stabilityWindowSlots = Math.floor(
    (3 * genesis.securityParam) / genesis.activeSlotsCoeff,
  );
  const wallSlot = Math.floor(
    (nowMs - Date.parse(genesis.systemStart)) / (genesis.slotLength * 1_000),
  );
  const gapSlots = wallSlot - tipSlot;
  const maxGapSlots = Math.floor(
    stabilityWindowSlots * WARM_CACHE_MAX_HORIZON_FRACTION,
  );
  return {
    usable: gapSlots >= 0 && gapSlots <= maxGapSlots,
    gapSlots,
    maxGapSlots,
    stabilityWindowSlots,
  };
};

export const readValidWarmSnapshot = (
  snapshotDir: string,
  expectedCacheKey: string,
  nowMs = Date.now(),
):
  | {
      readonly metadata: WarmSnapshotMetadata;
      readonly gapSlots: number;
      readonly maxGapSlots: number;
    }
  | undefined => {
  const metaPath = join(snapshotDir, "warm-snapshot.json");
  const genesisPath = join(snapshotDir, "genesis/shelley-genesis.json");
  const manifestPath = join(
    snapshotDir,
    "deploymentInfo/contract-deployment-info.json",
  );
  const runEnvPath = join(snapshotDir, "run.env");
  if (
    ![metaPath, genesisPath, manifestPath, runEnvPath].every((path) =>
      existsSync(path),
    )
  )
    return undefined;
  try {
    const metadata = JSON.parse(
      readFileSync(metaPath, "utf8"),
    ) as WarmSnapshotMetadata;
    if (
      metadata.schemaVersion !== WARM_CACHE_SCHEMA_VERSION ||
      metadata.cacheKey !== expectedCacheKey
    )
      return undefined;
    const genesis = JSON.parse(
      readFileSync(genesisPath, "utf8"),
    ) as ShelleyGenesisForecast;
    const horizon = evaluateWarmSnapshotHorizon(
      genesis,
      metadata.tipSlot,
      nowMs,
    );
    if (!horizon.usable) return undefined;
    return {
      metadata,
      gapSlots: horizon.gapSlots,
      maxGapSlots: horizon.maxGapSlots,
    };
  } catch {
    return undefined;
  }
};

/**
 * Restores a fresh run directory from a valid warm snapshot if one exists for
 * `cacheKey` and is still safely within `3k/f`. Returns the cloned `RunEnv` on
 * hit, or `undefined` on miss.
 */
export const tryRestoreWarmSnapshot = (
  layout: Layout,
  cacheKey: string,
): RunEnv | undefined => {
  if (existsSync(layout.runEnv) || existsSync(layout.runDir)) return undefined;
  const cacheDir = warmCacheRoot();
  const snapshotDir = join(cacheDir, cacheKey);
  const valid = readValidWarmSnapshot(snapshotDir, cacheKey);
  if (valid === undefined) return undefined;
  const identity = deriveWorktreeIdentity(layout);
  const stagingDir = `${layout.runDir}.warm-clone-${process.pid}`;
  rmSync(stagingDir, { recursive: true, force: true });
  try {
    cloneDevnetTree(snapshotDir, stagingDir, valid.metadata.postgresImage);
    writeRewrittenRunEnv(join(stagingDir, "run.env"), identity);
    rewriteJournalPaths(
      join(stagingDir, "stack/journal.json"),
      valid.metadata.templateRunDir,
      layout.runDir,
    );
    rewriteJournalPaths(
      join(stagingDir, "deploymentInfo/deployment-run-state.json"),
      valid.metadata.templateRunDir,
      layout.runDir,
    );
    renameSync(stagingDir, layout.runDir);
  } catch (error) {
    removeDirectoryWithDockerState(stagingDir, valid.metadata.postgresImage);
    throw error;
  }
  console.log(
    `warm-cache: restored snapshot ${cacheKey} (gap ${valid.gapSlots}/${valid.maxGapSlots} slots inside 3k/f horizon)`,
  );
  return readRunEnv(layout);
};

/** Only capture a warm snapshot for freshly generated runs, never resumed ones. */
export const shouldCaptureWarmSnapshot = (input: {
  readonly cacheKey: string | undefined;
  readonly isFreshRun: boolean;
  readonly warmRestored: boolean;
}): boolean =>
  input.cacheKey !== undefined && input.isFreshRun && !input.warmRestored;

/**
 * Cleanly stops L1, captures a consistent warm snapshot under `cacheKey`, and
 * restarts L1 so the caller continues immediately. Skips gracefully if another
 * process is concurrently capturing the same key.
 */
export const captureWarmSnapshot = async (
  layout: Layout,
  run: RunEnv,
  cacheKey: string,
): Promise<void> => {
  const cacheDir = warmCacheRoot();
  mkdirSync(cacheDir, { recursive: true, mode: 0o700 });
  let release: () => void;
  try {
    release = acquireLock(join(cacheDir, `${cacheKey}.lock`));
  } catch (error) {
    if (error instanceof ControllerLockBusy) {
      console.log(
        `warm-cache: snapshot ${cacheKey} is being captured by another process; skipping`,
      );
      return;
    }
    throw error;
  }
  const snapshotDir = join(cacheDir, cacheKey);
  const stagingDir = join(cacheDir, `.staging-${cacheKey}-${process.pid}`);
  try {
    const tipSlot = (await ogmiosHealth(run)).lastKnownTip?.slot;
    if (tipSlot === undefined) {
      console.log("warm-cache: Ogmios reported no tip slot; skipping capture");
      return;
    }
    console.log(
      `warm-cache: stopping L1 cleanly to snapshot ${cacheKey} at tip slot ${tipSlot}`,
    );
    requireSuccess(
      await compose(layout, run, ["down"], "l1-warm-snapshot-down"),
      "stopping L1 for warm snapshot",
    );
    try {
      removeDirectoryWithDockerState(stagingDir, run.postgresImage);
      cloneDevnetTree(layout.runDir, stagingDir, run.postgresImage);
      writeDurableJson(
        join(stagingDir, "warm-snapshot.json"),
        {
          schemaVersion: WARM_CACHE_SCHEMA_VERSION,
          cacheKey,
          templateRunDir: layout.runDir,
          tipSlot,
          capturedAtMs: Date.now(),
          postgresImage: run.postgresImage,
        } satisfies WarmSnapshotMetadata,
        0o600,
      );
      removeDirectoryWithDockerState(snapshotDir, run.postgresImage);
      renameSync(stagingDir, snapshotDir);
      console.log(`warm-cache: saved snapshot ${cacheKey} (${snapshotDir})`);
    } finally {
      removeDirectoryWithDockerState(stagingDir, run.postgresImage);
      await startL1(layout, run);
    }
  } finally {
    release();
  }
};
