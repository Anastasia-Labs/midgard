import { type ChildProcess, spawn, spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, rmSync } from "node:fs";
import { freemem } from "node:os";
import { join } from "node:path";

import { evaluateWarmSnapshotHorizon } from "../../src/devnet-stack/warm-cache.js";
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

export const queryWorktreeIdentity = (repoRoot: string, toolsRoot: string) => {
  const script = join(repoRoot, "scripts/lib/worktree-identity.mjs");
  const query = (cmd: string) => {
    const result = spawnSync(
      process.execPath,
      [script, cmd, "--root", toolsRoot],
      { encoding: "utf8" },
    );
    if (result.status !== 0)
      throw new Error(`worktree-identity ${cmd} failed: ${result.stderr}`);
    return result.stdout.trim();
  };
  const isMain = query("isMainCheckout") === "true";
  return {
    worktreeHash: isMain ? undefined : query("hash"),
    portOffset: Number(query("portOffset")),
  };
};

const sha256File = (path: string): string =>
  createHash("sha256").update(readFileSync(path)).digest("hex");

export const computeTemplateCacheKey = (input: {
  readonly toolsRoot: string;
  readonly isolatedScripts: string;
  readonly blueprintPath: string;
  readonly transportBinaryPath: string;
}): string => {
  const commonSh = readFileSync(
    join(input.isolatedScripts, "common.sh"),
    "utf8",
  )
    .split("\n")
    .filter((line) => /^ISOLATED_CHAIN_[A-Z_]+_IMAGE=/u.test(line))
    .sort()
    .join("\n");
  const payload = {
    schemaVersion: "midgard-wj-warm-v1",
    blueprintSha256: sha256File(input.blueprintPath),
    deploymentRecord: existsSync(`${input.blueprintPath}.deployment.json`)
      ? readFileSync(`${input.blueprintPath}.deployment.json`, "utf8")
      : "",
    preprodConfigSha256: sha256File(
      join(input.toolsRoot, "devnet/preprod/configuration.json"),
    ),
    fundingPolicySha256: sha256File(
      join(input.toolsRoot, "devnet/preprod/funding-policy.json"),
    ),
    transportBinarySha256: sha256File(input.transportBinaryPath),
    images: commonSh,
    postgresTuning: SHARDED_POSTGRES_TUNING,
  };
  return createHash("sha256")
    .update(JSON.stringify(payload))
    .digest("hex")
    .slice(0, 24);
};

export const runCheckedSync = (
  command: string,
  args: readonly string[],
  options: { cwd?: string; env?: NodeJS.ProcessEnv; label: string },
) => {
  const result = spawnSync(command, args, {
    cwd: options.cwd,
    env: options.env ?? process.env,
    stdio: "inherit",
  });
  if (result.status !== 0)
    throw new Error(`${options.label} exited with code ${result.status}`);
};

export const cloneWatcherTemplate = (
  sourceDir: string,
  targetDir: string,
  postgresImage: string,
): void => {
  mkdirSync(targetDir, { recursive: true, mode: 0o700 });
  for (const name of [
    "config",
    "genesis",
    "deploymentInfo",
    "secrets",
    "work",
    "run.env",
    "compose.host-paths.json",
  ]) {
    const src = join(sourceDir, name);
    if (existsSync(src)) {
      const res = spawnSync(
        "cp",
        ["--reflink=auto", "-a", src, join(targetDir, name)],
        { encoding: "utf8" },
      );
      if (res.status !== 0)
        throw new Error(`clone ${name} failed: ${res.stderr}`);
    }
  }
  rmSync(join(targetDir, "work/journeys"), { recursive: true, force: true });
  const dockerCopy = spawnSync(
    "docker",
    [
      "run",
      "--rm",
      "--volume",
      `${sourceDir}:/src:ro`,
      "--volume",
      `${targetDir}:/dst`,
      "--entrypoint",
      "sh",
      postgresImage,
      "-ec",
      [
        "mkdir -p /dst/cardano/ipc /dst/cardano/db /dst/kupo /dst/postgres",
        "cp -a /src/cardano/db/. /dst/cardano/db/",
        "cp -a /src/kupo/. /dst/kupo/",
        "cp -a /src/postgres/. /dst/postgres/",
        "chmod 0777 /dst/postgres",
      ].join(" && "),
    ],
    { encoding: "utf8" },
  );
  if (dockerCopy.status !== 0)
    throw new Error(`clone container state failed: ${dockerCopy.stderr}`);
};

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

export type ShardFamilyResult = {
  readonly shard: number;
  readonly family: string;
  readonly status: string;
  readonly durationMs: number | null;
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
      let durationMs: number | null = null;
      if (existsSync(resultPath)) {
        try {
          const parsed = JSON.parse(readFileSync(resultPath, "utf8")) as {
            status?: string;
            durationMs?: number;
          };
          status = parsed.status ?? status;
          durationMs =
            typeof parsed.durationMs === "number" ? parsed.durationMs : null;
        } catch {
          status = "corrupt";
        }
      }
      results.push({
        shard: outcome.shard.index,
        family: item.name,
        status,
        durationMs,
      });
    }
  }
  return results;
};

export const runShardProcess = (input: {
  readonly shard: PlannedShard;
  readonly toolsRoot: string;
  readonly blueprintPath: string;
  readonly activeChildren: Set<ChildProcess>;
}): Promise<{
  readonly shard: PlannedShard;
  readonly code: number;
  readonly durationMs: number;
}> =>
  new Promise((resolvePromise) => {
    const { shard, toolsRoot, blueprintPath, activeChildren } = input;
    const startedAt = Date.now();
    const child = spawn(
      process.execPath,
      [
        "devnet/watcher-journeys/run-journey-source.mjs",
        "devnet/watcher-journeys/run-all-journeys.main.ts",
      ],
      {
        cwd: toolsRoot,
        env: buildShardProcessEnv({ shard, blueprintPath }),
        stdio: ["ignore", "pipe", "pipe"],
      },
    );
    activeChildren.add(child);
    const prefix = `[s${shard.index}] `;
    const pipeLines = (
      stream: NodeJS.ReadableStream | null,
      target: NodeJS.WriteStream,
    ) => {
      if (!stream) return;
      let buf = "";
      stream.on("data", (chunk: Buffer) => {
        buf += chunk.toString("utf8");
        const lines = buf.split("\n");
        buf = lines.pop() ?? "";
        for (const line of lines) target.write(`${prefix}${line}\n`);
      });
      stream.on("end", () => {
        if (buf.length > 0) target.write(`${prefix}${buf}\n`);
      });
    };
    pipeLines(child.stdout, process.stdout);
    pipeLines(child.stderr, process.stderr);
    child.once("exit", (code) => {
      activeChildren.delete(child);
      resolvePromise({
        shard,
        code: code ?? 1,
        durationMs: Date.now() - startedAt,
      });
    });
  });
