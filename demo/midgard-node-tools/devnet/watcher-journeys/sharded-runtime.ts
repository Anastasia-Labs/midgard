import { type ChildProcess, spawn, spawnSync } from "node:child_process";
import { existsSync, readFileSync } from "node:fs";
import { freemem } from "node:os";
import { join } from "node:path";
import { createInterface } from "node:readline";

import {
  evaluateWarmSnapshotHorizon,
  sha256File,
  snapshotCacheKey,
} from "../../src/devnet-stack/warm-cache.js";
import {
  buildShardProcessEnv,
  type PlannedShard,
  SHARDED_POSTGRES_TUNING,
  shardFamilyResultPath,
  type ShardTemplateMeta,
} from "./sharded-plan.js";

export const readAvailableRamGb = (): number => {
  try {
    const match = /^MemAvailable:\s+(\d+)\s+kB$/mu.exec(
      readFileSync("/proc/meminfo", "utf8"),
    );
    if (match !== null) return (Number(match[1]) * 1024) / 1024 ** 3;
  } catch {
    // Fallback to os.freemem().
  }
  return freemem() / 1024 ** 3;
};

export const computeTemplateCacheKey = (input: {
  readonly toolsRoot: string;
  readonly isolatedScripts: string;
  readonly blueprintPath: string;
  readonly transportBinaryPath: string;
}): string =>
  snapshotCacheKey(
    input,
    {
      schemaVersion: "midgard-wj-warm-v1",
      deploymentRecord: existsSync(`${input.blueprintPath}.deployment.json`)
        ? readFileSync(`${input.blueprintPath}.deployment.json`, "utf8")
        : "",
      transportBinarySha256: sha256File(input.transportBinaryPath),
      postgresTuning: SHARDED_POSTGRES_TUNING,
    },
    [
      "devnet/watcher-journeys/{deployment.test.ts,scripts/generate.sh}",
      "../mg-sequencer/tests/helpers/{published-workflow-deployment*,reference-publication-chain*}.ts",
    ],
  );

export const readOgmiosTipSlot = async (
  ogmiosPort: number,
): Promise<number> => {
  const response = await fetch(`http://127.0.0.1:${ogmiosPort}/health`, {
    signal: AbortSignal.timeout(10_000),
  });
  if (!response.ok)
    throw new Error(`Ogmios health returned ${response.status}`);
  const body = (await response.json()) as { lastKnownTip?: { slot?: number } };
  if (typeof body.lastKnownTip?.slot !== "number")
    throw new Error("Ogmios health did not include lastKnownTip.slot");
  return body.lastKnownTip.slot;
};

export const readValidCachedTemplate = (
  cacheDir: string,
  cacheKey: string,
): { readonly dir: string; readonly meta: ShardTemplateMeta } | undefined => {
  const dir = join(cacheDir, cacheKey);
  const metaPath = join(dir, "warm-template.json");
  const genesisPath = join(dir, "genesis/shelley-genesis.json");
  const liveDepPath = join(dir, "deploymentInfo/live-deployment.json");
  if (![metaPath, genesisPath, liveDepPath].every(existsSync)) return undefined;
  try {
    const meta = JSON.parse(
      readFileSync(metaPath, "utf8"),
    ) as ShardTemplateMeta;
    if (
      meta.schemaVersion !== "midgard-wj-warm-v1" ||
      meta.cacheKey !== cacheKey
    )
      return undefined;
    const genesis = JSON.parse(readFileSync(genesisPath, "utf8")) as {
      systemStart: string;
      slotLength: number;
      securityParam: number;
      activeSlotsCoeff: number;
    };
    const horizon = evaluateWarmSnapshotHorizon(genesis, meta.tipSlot);
    if (!horizon.usable) return undefined;
    return { dir, meta };
  } catch {
    return undefined;
  }
};

export const sampleDockerMemBytes = (projects: readonly string[]): number => {
  if (projects.length === 0) return 0;
  const res = spawnSync(
    "docker",
    ["stats", "--no-stream", "--format", "{{.Name}}\t{{.MemUsage}}"],
    { encoding: "utf8", timeout: 10_000 },
  );
  if (res.status !== 0) return 0;
  const parseMem = (text: string): number => {
    const match = /^([\d.]+)\s*([KMGT]?i?B)/iu.exec(text.trim());
    if (!match) return 0;
    const value = Number(match[1]);
    const unit = match[2]!.toLowerCase();
    const mult = unit.startsWith("g")
      ? 1024 ** 3
      : unit.startsWith("m")
        ? 1024 ** 2
        : unit.startsWith("k")
          ? 1024
          : 1;
    return value * mult;
  };
  let total = 0;
  for (const line of res.stdout.split("\n")) {
    const [name, usage] = line.split("\t");
    if (!name || !usage) continue;
    if (!projects.some((project) => name.startsWith(`${project}-`))) continue;
    total += parseMem(usage.split("/")[0] ?? "");
  }
  return total;
};

type ShardFamilyResult = {
  readonly shard: number;
  readonly family: string;
  readonly status: string;
};

/** Reads per-family `result.json` outcomes using `artifacts.ts` directory names. */
export const collectShardFamilyResults = (
  outcomes: readonly {
    readonly shard: PlannedShard;
    readonly code: number;
  }[],
): ShardFamilyResult[] => {
  const results: ShardFamilyResult[] = [];
  for (const outcome of outcomes) {
    for (const item of outcome.shard.items) {
      const resultPath = shardFamilyResultPath(
        outcome.shard.shardDir,
        item.name,
      );
      let status = outcome.code === 0 ? "missing" : "failed";
      if (existsSync(resultPath)) {
        try {
          const parsed = JSON.parse(readFileSync(resultPath, "utf8")) as {
            status?: string;
          };
          status = parsed.status ?? status;
        } catch {
          status = "corrupt";
        }
      }
      results.push({
        shard: outcome.shard.index,
        family: item.name,
        status,
      });
    }
  }
  return results;
};

/** Own the process groups through close, including the shell's Compose command. */
export const createShardProcesses = (toolsRoot: string) => {
  const activeChildren = new Set<ChildProcess>();
  const controller = new AbortController();
  const { signal } = controller;
  const stop = (reason: unknown) => {
    if (signal.aborted) return;
    controller.abort(reason);
    for (const child of activeChildren) {
      if (child.pid === undefined) continue;
      try {
        process.kill(-child.pid, "SIGTERM");
      } catch (error) {
        if ((error as NodeJS.ErrnoException).code !== "ESRCH")
          console.error(error);
      }
    }
  };

  const run = (
    command: string,
    args: readonly string[],
    env?: NodeJS.ProcessEnv,
    prefix?: string,
  ) => {
    signal.throwIfAborted();
    const child = spawn(command, args, {
      cwd: toolsRoot,
      env,
      detached: true,
      stdio: prefix === undefined ? "inherit" : ["ignore", "pipe", "pipe"],
    });
    activeChildren.add(child);
    if (prefix !== undefined) {
      for (const [input, output] of [
        [child.stdout, process.stdout],
        [child.stderr, process.stderr],
      ] as const)
        createInterface({ input: input! }).on("line", (line) =>
          output.write(`${prefix}${line}\n`),
        );
    }
    return new Promise<number>((resolve) => {
      child.once("error", (error) =>
        console.error(`${prefix ?? ""}${error.message}`),
      );
      // Node emits close after either exit or a spawn error.
      child.once("close", (code) => {
        activeChildren.delete(child);
        resolve(code ?? 1);
      });
    });
  };

  const runChecked = async (
    command: string,
    args: readonly string[],
    options: { env?: NodeJS.ProcessEnv; label: string },
  ) => {
    const code = await run(command, args, options.env);
    signal.throwIfAborted();
    if (code !== 0)
      throw new Error(`${options.label} exited with code ${code}`);
  };

  const boot = async (
    shards: readonly PlannedShard[],
    prepare: (shard: PlannedShard) => void,
  ) => {
    const queue = [...shards];
    const worker = async () => {
      try {
        while (!signal.aborted && queue.length > 0) {
          const shard = queue.shift()!;
          prepare(shard);
          await runChecked(
            "sh",
            ["devnet/isolated-chain/scripts/up.sh", shard.shardDir],
            { label: `shard s${shard.index} up.sh` },
          );
        }
      } catch (error) {
        stop(error);
      }
    };
    await Promise.all(
      Array.from({ length: Math.min(4, queue.length) }, worker),
    );
    signal.throwIfAborted();
  };

  const runShard = async (shard: PlannedShard, blueprintPath: string) => {
    const startedAt = Date.now();
    const code = await run(
      process.execPath,
      [
        "devnet/watcher-journeys/run-journey-source.mjs",
        "devnet/watcher-journeys/run-all-journeys.main.ts",
      ],
      buildShardProcessEnv({ shard, blueprintPath }),
      `[s${shard.index}] `,
    );
    return { shard, code, durationMs: Date.now() - startedAt };
  };
  return { stop, runChecked, boot, runShard };
};
