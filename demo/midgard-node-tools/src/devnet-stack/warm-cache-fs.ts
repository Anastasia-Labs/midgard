import { spawnSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { basename, join } from "node:path";

import { parse as parseDotenv } from "dotenv";

import { writeDurableJson } from "./durable.js";
import type { Layout } from "./layout.js";

export const slugForRunDir = (runDir: string): string => {
  const slug = basename(runDir)
    .toLowerCase()
    .replace(/[^a-z0-9_]/gu, "_")
    .replace(/^_+|_+$/gu, "")
    .replace(/__+/gu, "_");
  if (slug.length === 0)
    throw new Error(`run directory ${runDir} has no safe slug characters`);
  return slug;
};

export const queryWorktreeIdentity = ({
  repoRoot,
  toolsRoot,
}: Pick<Layout, "repoRoot" | "toolsRoot">) => {
  const result = spawnSync(
    process.execPath,
    [
      join(repoRoot, "scripts/lib/worktree-identity.mjs"),
      "--json",
      "--root",
      toolsRoot,
    ],
    { encoding: "utf8" },
  );
  if (result.status !== 0)
    throw new Error(`worktree-identity failed: ${result.stderr}`);
  const { isMainCheckout, hash, portOffset } = JSON.parse(result.stdout) as {
    isMainCheckout: boolean;
    hash: string;
    portOffset: number;
  };
  return { worktreeHash: isMainCheckout ? undefined : hash, portOffset };
};

export const deriveWorktreeIdentity = (
  layout: Pick<Layout, "repoRoot" | "toolsRoot" | "runDir">,
) => {
  const slug = slugForRunDir(layout.runDir);
  const { worktreeHash, portOffset } = queryWorktreeIdentity(layout);
  return {
    runId: slug,
    runDir: layout.runDir,
    composeProject:
      worktreeHash === undefined
        ? `midgard_isolated_chain_${slug}`
        : `midgard_isolated_chain_${worktreeHash}_${slug}`,
    ogmiosPort: 2337 + portOffset,
    kupoPort: 2442 + portOffset,
    postgresPort: 5544 + portOffset,
  };
};

/** Rewrites run-specific keys in `run.env` while preserving DB credentials and tuning. */
export const rewriteRunEnvText = (
  templateRunEnvText: string,
  target: {
    readonly runId: string;
    readonly runDir: string;
    readonly composeProject: string;
    readonly ogmiosPort: number;
    readonly kupoPort: number;
    readonly postgresPort: number;
    readonly postgresTuning?: Readonly<Record<string, string>>;
  },
): string => {
  const parsed = parseDotenv(templateRunEnvText);
  const updated: Record<string, string> = {
    ...parsed,
    ...target.postgresTuning,
    MIDGARD_ISOLATED_CHAIN_RUN_ID: target.runId,
    MIDGARD_ISOLATED_CHAIN_RUN_DIR: target.runDir,
    MIDGARD_ISOLATED_CHAIN_COMPOSE_PROJECT: target.composeProject,
    MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT: String(target.ogmiosPort),
    MIDGARD_ISOLATED_CHAIN_KUPO_PORT: String(target.kupoPort),
    MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT: String(target.postgresPort),
  };
  return `${Object.entries(updated)
    .map(([key, value]) => `${key}=${value}`)
    .join("\n")}\n`;
};

const replacePathPrefix = (
  value: unknown,
  fromPrefix: string,
  toPrefix: string,
): unknown => {
  if (typeof value === "string") {
    return value === fromPrefix || value.startsWith(`${fromPrefix}/`)
      ? `${toPrefix}${value.slice(fromPrefix.length)}`
      : value;
  }
  if (Array.isArray(value))
    return value.map((item) => replacePathPrefix(item, fromPrefix, toPrefix));
  if (value !== null && typeof value === "object") {
    return Object.fromEntries(
      Object.entries(value).map(([key, entry]) => [
        key,
        replacePathPrefix(entry, fromPrefix, toPrefix),
      ]),
    );
  }
  return value;
};

/** Rewrites absolute template run-dir paths in a cloned `stack/journal.json`. */
export const rewriteJournalPaths = (
  journalPath: string,
  templateRunDir: string,
  targetRunDir: string,
): void => {
  if (!existsSync(journalPath)) return;
  const parsed = JSON.parse(readFileSync(journalPath, "utf8")) as unknown;
  const rewritten = replacePathPrefix(parsed, templateRunDir, targetRunDir);
  writeDurableJson(journalPath, rewritten, 0o600);
};

const runChecked = (
  command: string,
  args: readonly string[],
  label: string,
) => {
  const result = spawnSync(command, args, { encoding: "utf8" });
  if (result.status !== 0)
    throw new Error(`${label} failed: ${result.stderr || result.stdout}`);
};

/**
 * Removes a directory whose `postgres`/`cardano/db`/`kupo` bind mounts may be
 * owned by container UIDs (e.g. Postgres UID 70, root) before deleting on host.
 */
export const removeDirectoryWithDockerState = (
  directory: string,
  postgresImage: string,
): void => {
  if (!existsSync(directory)) return;
  spawnSync(
    "docker",
    [
      "run",
      "--rm",
      "--volume",
      `${directory}:/target`,
      "--entrypoint",
      "sh",
      postgresImage,
      "-ec",
      "rm -rf /target/postgres /target/cardano/db /target/cardano/ipc /target/kupo",
    ],
    { encoding: "utf8" },
  );
  rmSync(directory, { recursive: true, force: true });
};

/**
 * Clones a stopped isolated-chain + devnet-stack directory cleanly: host-owned
 * config/genesis/deployment/stack files copy via `cp --reflink=auto -a`, and
 * container-owned `cardano/db`, `kupo`, `postgres` copy inside one pinned
 * helper container so UID-70 Postgres ownership & 0700 permissions stay intact.
 */
export const cloneDevnetTree = (
  sourceDir: string,
  targetDir: string,
  postgresImage: string,
  kind: "stack" | "watcher" = "stack",
): void => {
  const copy = (subdir: string, names: string[]) => {
    const target = join(targetDir, subdir);
    mkdirSync(target, { recursive: true, mode: 0o700 });
    const sources = names
      .map((name) => join(sourceDir, subdir, name))
      .filter(existsSync);
    if (sources.length > 0)
      runChecked(
        "cp",
        ["--reflink=auto", "-a", ...sources, target],
        "clone devnet files",
      );
  };
  copy("", [
    "config",
    "genesis",
    "deploymentInfo",
    "secrets",
    "work",
    "run.env",
    ...(kind === "watcher" ? ["compose.host-paths.json"] : []),
  ]);
  if (kind === "watcher") {
    rmSync(join(targetDir, "work/journeys"), { recursive: true, force: true });
  } else {
    copy("stack", [
      "identities.json",
      "further-nodes.json",
      "da-backend.json",
      "journal.json",
      "artifacts",
      "work",
    ]);
    rmSync(join(targetDir, "config/host-config.json"), { force: true });
  }
  runChecked(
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
    "clone container state",
  );
};

export const writeRewrittenRunEnv = (
  runEnvPath: string,
  target: Parameters<typeof rewriteRunEnvText>[1],
): void => {
  const rewritten = rewriteRunEnvText(readFileSync(runEnvPath, "utf8"), target);
  writeFileSync(runEnvPath, rewritten, { mode: 0o600 });
};
