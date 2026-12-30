import { type ChildProcess, spawn, spawnSync } from "node:child_process";
import {
  chmodSync,
  copyFileSync,
  existsSync,
  mkdirSync,
  readFileSync,
  renameSync,
  writeFileSync,
} from "node:fs";
import { availableParallelism, homedir } from "node:os";
import { join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";
import { parse as parseDotenv } from "dotenv";

import { removeDirectoryWithDockerState } from "../../src/devnet-stack/warm-cache.js";
import { selectJourneyFixtures } from "./catalogue.js";
import {
  computeDefaultShardCount,
  estimateFamilyWeightSec,
  FORCED_INVALID_MARKED_VALID_CATEGORY,
  packShardsLpt,
  planShards,
  planTemplatePorts,
  readShardPostgresImage,
  rewriteClonedWatcherShardFiles,
  SHARDED_POSTGRES_TUNING,
  type ShardTemplateMeta,
  type ShardWorkItem,
} from "./sharded-plan.js";
import {
  cloneWatcherTemplate,
  collectShardFamilyResults,
  computeTemplateCacheKey,
  queryWorktreeIdentity,
  readAvailableRamGb,
  readOgmiosTipSlot,
  readValidCachedTemplate,
  runCheckedSync,
  runShardProcess,
  sampleDockerMemBytes,
} from "./sharded-runtime.js";

const toolsRoot = resolve(fileURLToPath(new URL("../../", import.meta.url)));
const repoRoot = resolve(toolsRoot, "../..");
const isolatedScripts = join(toolsRoot, "devnet/isolated-chain/scripts");
const wjGenerateScript = join(
  toolsRoot,
  "devnet/watcher-journeys/scripts/generate.sh",
);
const blueprintPath =
  process.env.MIDGARD_REAL_BLUEPRINT_PATH ??
  join(repoRoot, "onchain/plutarch/plutus.json");
const transportBinarySource = join(
  repoRoot,
  "demo/l1-node-transport/dist/native/midgard-l1-node-transport",
);

type CliOptions = {
  shards?: number;
  families?: string;
  includeForcedInvalid?: boolean;
  runDir?: string;
  warmCache: boolean;
  keepShards: boolean;
  reportPath?: string;
  dryRun: boolean;
};

const parseCli = (rawArgv: readonly string[]): CliOptions => {
  const argv =
    rawArgv[0] !== undefined &&
    !rawArgv[0].startsWith("-") &&
    /\.(?:m?[jt]s)$/u.test(rawArgv[0])
      ? rawArgv.slice(1)
      : rawArgv;
  const options: CliOptions = {
    warmCache: true,
    keepShards: false,
    dryRun: false,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]!;
    if (arg === "--") continue;
    if (arg === "--shards") {
      const value = Number(argv[++i]);
      if (!Number.isSafeInteger(value) || value < 1)
        throw new Error(`--shards must be a positive integer, got ${argv[i]}`);
      options.shards = value;
    } else if (arg === "--families") options.families = argv[++i];
    else if (arg === "--include-forced-invalid")
      options.includeForcedInvalid = true;
    else if (arg === "--no-forced-invalid")
      options.includeForcedInvalid = false;
    else if (arg === "--run-dir") options.runDir = argv[++i];
    else if (arg === "--warm-cache") options.warmCache = true;
    else if (arg === "--no-warm-cache") options.warmCache = false;
    else if (arg === "--keep-shards") options.keepShards = true;
    else if (arg === "--report") options.reportPath = argv[++i];
    else if (arg === "--dry-run") options.dryRun = true;
    else throw new Error(`Unknown option: ${arg}`);
  }
  return options;
};

const main = async (): Promise<void> => {
  const options = parseCli(process.argv.slice(2));
  const startedAt = Date.now();
  const requestedCsv =
    options.families ??
    FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.filter(
      (category) => category !== "daHashPreimage",
    ).join(",");
  const fixtures = selectJourneyFixtures(requestedCsv);
  const includeForcedInvalid =
    options.includeForcedInvalid ?? options.families === undefined;
  const workItems: ShardWorkItem[] = [
    ...fixtures.map((fixture) => ({
      name: fixture.category,
      forcedInvalid: false,
      userEvents: fixture.userEvents ?? 0,
      historyBlocks: fixture.historyBlocks ?? 0,
      weightSec: estimateFamilyWeightSec(fixture),
    })),
    ...(includeForcedInvalid
      ? [
          {
            name: FORCED_INVALID_MARKED_VALID_CATEGORY,
            forcedInvalid: true,
            userEvents: 1,
            historyBlocks: 0,
            weightSec: estimateFamilyWeightSec({ userEvents: 1 }),
          },
        ]
      : []),
  ];

  const shardCount =
    options.shards ??
    computeDefaultShardCount({
      totalItems: workItems.length,
      availableRamGb: readAvailableRamGb(),
      cpus: availableParallelism(),
    });
  const assignments = packShardsLpt(workItems, shardCount);
  const runTag = String(process.pid);
  const baseDir = resolve(
    options.runDir ?? join(homedir(), `.cache/wj-${runTag}`),
  );
  const identity = queryWorktreeIdentity(repoRoot, toolsRoot);
  const shards = planShards({
    baseDir,
    assignments,
    worktreeHash: identity.worktreeHash,
    portOffset: identity.portOffset,
    runTag,
  });

  if (options.dryRun) {
    console.log(
      JSON.stringify(
        {
          baseDir,
          shardCount: shards.length,
          totalFamilies: workItems.length,
          shards: shards.map((s) => ({
            shard: s.index,
            shardDir: s.shardDir,
            composeProject: s.composeProject,
            ports: {
              ogmios: s.ogmiosPort,
              kupo: s.kupoPort,
              postgres: s.postgresPort,
            },
            estimatedWeightSec: s.estimatedWeightSec,
            families: s.items.map((item) => item.name),
          })),
        },
        null,
        2,
      ),
    );
    return;
  }

  if (!existsSync(transportBinarySource))
    throw new Error(
      `Missing native transport binary at ${transportBinarySource}; build l1-node-transport first`,
    );

  const activeComposeDirs = new Set<string>();
  const createdDirs = new Set<string>();
  const failedTeardownDirs = new Set<string>();
  const activeChildren = new Set<ChildProcess>();
  let teardownStarted = false;
  const teardownAll = (): readonly string[] => {
    if (teardownStarted) return [...failedTeardownDirs];
    teardownStarted = true;
    for (const child of activeChildren) {
      try {
        child.kill("SIGTERM");
      } catch {
        // Ignore already exited child.
      }
    }
    for (const dir of [...activeComposeDirs]) {
      const result = spawnSync("sh", [join(isolatedScripts, "down.sh"), dir], {
        stdio: "inherit",
      });
      if (result.error !== undefined || result.status !== 0) {
        failedTeardownDirs.add(dir);
        console.error(
          `watcher-journeys:sharded: teardown failed for ${dir} (status=${String(result.status)}): retaining directory for inspection`,
        );
      }
      activeComposeDirs.delete(dir);
    }
    return [...failedTeardownDirs];
  };
  for (const sig of ["SIGINT", "SIGTERM", "SIGHUP"] as const) {
    process.on(sig, () => {
      teardownAll();
      process.exit(130);
    });
  }

  let templateDir: string;
  let templateSourceDir: string;
  let postgresImage: string | undefined;
  let warmCacheHit = false;
  const templateStartedAt = Date.now();
  const cacheDir =
    process.env.MIDGARD_WJ_WARM_CACHE_DIR ??
    join(homedir(), ".cache/midgard-wj-warm");
  const cacheKey = computeTemplateCacheKey({
    toolsRoot,
    isolatedScripts,
    blueprintPath,
    transportBinaryPath: transportBinarySource,
  });

  try {
    mkdirSync(baseDir, { recursive: true, mode: 0o700 });
    const cached = options.warmCache
      ? readValidCachedTemplate(cacheDir, cacheKey)
      : undefined;
    if (cached !== undefined) {
      warmCacheHit = true;
      templateDir = cached.dir;
      templateSourceDir = cached.meta.templateDir;
      postgresImage = cached.meta.postgresImage;
      console.log(
        `watcher-journeys:sharded: reusing warm template ${cacheKey} (${cached.dir})`,
      );
    } else {
      templateDir = join(baseDir, `tpl-${runTag}`);
      templateSourceDir = templateDir;
      if (existsSync(templateDir))
        throw new Error(
          `Refusing to overwrite pre-existing template directory ${templateDir}`,
        );
      const tplPorts = planTemplatePorts(identity.portOffset);
      console.log(
        `watcher-journeys:sharded: booting & deploying fresh template in ${templateDir}`,
      );
      createdDirs.add(templateDir);
      runCheckedSync("sh", [wjGenerateScript], {
        cwd: toolsRoot,
        env: {
          ...process.env,
          ...SHARDED_POSTGRES_TUNING,
          MIDGARD_WATCHER_JOURNEY_RUN_DIR: templateDir,
          MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT: String(tplPorts.ogmiosPort),
          MIDGARD_ISOLATED_CHAIN_KUPO_PORT: String(tplPorts.kupoPort),
          MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT: String(tplPorts.postgresPort),
        },
        label: "template generate.sh",
      });
      copyFileSync(
        transportBinarySource,
        join(templateDir, "work/midgard-l1-node-transport"),
      );
      chmodSync(join(templateDir, "work/midgard-l1-node-transport"), 0o755);
      postgresImage = readShardPostgresImage(join(templateDir, "run.env"));
      activeComposeDirs.add(templateDir);
      runCheckedSync("sh", [join(isolatedScripts, "up.sh"), templateDir], {
        cwd: toolsRoot,
        label: "template up.sh",
      });
      runCheckedSync(
        process.execPath,
        [
          "node_modules/vitest/vitest.mjs",
          "run",
          "-c",
          "vitest.watcher-journeys.config.ts",
          "devnet/watcher-journeys/deployment.test.ts",
        ],
        {
          cwd: toolsRoot,
          env: {
            ...process.env,
            MIDGARD_WATCHER_JOURNEY_RUN_DIR: templateDir,
            MIDGARD_REAL_BLUEPRINT_PATH: blueprintPath,
          },
          label: "template deployment.test.ts",
        },
      );
      const tplEnv = parseDotenv(
        readFileSync(join(templateDir, "run.env"), "utf8"),
      );
      const tipSlot = await readOgmiosTipSlot(
        Number(tplEnv.MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT),
      );
      runCheckedSync("sh", [join(isolatedScripts, "down.sh"), templateDir], {
        cwd: toolsRoot,
        label: "template down.sh",
      });
      activeComposeDirs.delete(templateDir);
      if (options.warmCache) {
        mkdirSync(cacheDir, { recursive: true, mode: 0o700 });
        const staging = join(cacheDir, `.staging-${cacheKey}-${process.pid}`);
        const dest = join(cacheDir, cacheKey);
        removeDirectoryWithDockerState(staging, postgresImage);
        cloneWatcherTemplate(templateDir, staging, postgresImage);
        writeFileSync(
          join(staging, "warm-template.json"),
          JSON.stringify(
            {
              schemaVersion: "midgard-wj-warm-v1",
              cacheKey,
              templateDir,
              tipSlot,
              capturedAtMs: Date.now(),
              postgresImage,
            } satisfies ShardTemplateMeta,
            null,
            2,
          ),
        );
        removeDirectoryWithDockerState(dest, postgresImage);
        renameSync(staging, dest);
        console.log(
          `watcher-journeys:sharded: cached warm template ${cacheKey} at tip slot ${tipSlot}`,
        );
      }
    }
    const templateDurationMs = Date.now() - templateStartedAt;

    console.log(
      `watcher-journeys:sharded: cloning ${shards.length} shards for ${workItems.length} families`,
    );
    const cloneStartedAt = Date.now();
    const bootQueue = [...shards];
    const bootWorkers = Array.from(
      { length: Math.min(4, bootQueue.length) },
      async () => {
        while (bootQueue.length > 0) {
          const shard = bootQueue.shift()!;
          if (existsSync(shard.shardDir))
            throw new Error(
              `Refusing to overwrite pre-existing shard directory ${shard.shardDir}`,
            );
          createdDirs.add(shard.shardDir);
          cloneWatcherTemplate(templateDir, shard.shardDir, postgresImage!);
          rewriteClonedWatcherShardFiles({
            templateDir: templateSourceDir,
            shard,
          });
          activeComposeDirs.add(shard.shardDir);
          await new Promise<void>((resolveUp, rejectUp) => {
            const child = spawn(
              "sh",
              [join(isolatedScripts, "up.sh"), shard.shardDir],
              { cwd: toolsRoot, stdio: "inherit" },
            );
            child.once("error", rejectUp);
            child.once("exit", (code) =>
              code === 0
                ? resolveUp()
                : rejectUp(
                    new Error(`shard s${shard.index} up.sh exited ${code}`),
                  ),
            );
          });
        }
      },
    );
    await Promise.all(bootWorkers);
    const cloneAndBootMs = Date.now() - cloneStartedAt;

    let peakDockerMemBytes = 0;
    const projects = shards.map((s) => s.composeProject);
    const sampler = setInterval(() => {
      peakDockerMemBytes = Math.max(
        peakDockerMemBytes,
        sampleDockerMemBytes(projects),
      );
    }, 5_000);
    sampler.unref();

    const executeStartedAt = Date.now();
    const outcomes = await Promise.all(
      shards.map((shard) =>
        runShardProcess({ shard, toolsRoot, blueprintPath, activeChildren }),
      ),
    ).finally(() => clearInterval(sampler));
    peakDockerMemBytes = Math.max(
      peakDockerMemBytes,
      sampleDockerMemBytes(projects),
    );
    const executeDurationMs = Date.now() - executeStartedAt;

    const familyResults = collectShardFamilyResults(outcomes);

    const totalWallMs = Date.now() - startedAt;
    const report = {
      totalWallMs,
      templateDurationMs,
      cloneAndBootMs,
      executeDurationMs,
      warmCacheHit,
      shardCount: shards.length,
      peakDockerMemMiB: Math.round(peakDockerMemBytes / 1024 ** 2),
      shards: outcomes.map((o) => ({
        shard: o.shard.index,
        exitCode: o.code,
        durationMs: o.durationMs,
        families: o.shard.items.map((item) => item.name),
      })),
      families: familyResults,
    };
    const reportPath = resolve(
      options.reportPath ?? join(baseDir, "sharded-report.json"),
    );
    writeFileSync(reportPath, `${JSON.stringify(report, null, 2)}\n`);

    console.log("\n=== Sharded Watcher Journeys Summary ===");
    console.log(
      `Total wall: ${(totalWallMs / 1000).toFixed(1)}s | Template (${warmCacheHit ? "warm" : "cold"}): ${(templateDurationMs / 1000).toFixed(1)}s | Clone+boot: ${(cloneAndBootMs / 1000).toFixed(1)}s | Shards exec: ${(executeDurationMs / 1000).toFixed(1)}s | Peak Docker RAM: ${report.peakDockerMemMiB} MiB`,
    );
    for (const entry of familyResults) {
      console.log(
        `  [s${entry.shard}] ${entry.family.padEnd(36)} ${entry.status}`,
      );
    }
    console.log(`Report: ${reportPath}`);

    const allPassed =
      outcomes.every((o) => o.code === 0) &&
      familyResults.every((f) => f.status === "passed");
    if (!allPassed) process.exitCode = 1;
  } finally {
    const failedTeardowns = teardownAll();
    if (failedTeardowns.length > 0) process.exitCode = 1;
    if (!options.keepShards) {
      const cleanupImage =
        postgresImage ??
        "postgres:15.15-alpine@sha256:d4c38e1c60871a1e8fe5d05b639980ac7827c9e6920a5df663a16f86f398aca6";
      for (const dir of createdDirs) {
        if (failedTeardownDirs.has(dir)) continue;
        removeDirectoryWithDockerState(dir, cleanupImage);
      }
    }
  }
};

await main();
