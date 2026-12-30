import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import {
  chmodSync,
  existsSync,
  lstatSync,
  mkdirSync,
  readFileSync,
  realpathSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { homedir } from "node:os";
import { basename, dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { blueprintSourceFiles } from "../../demo/scripts/lib/blueprint-stamp.mjs";
import { sourceInput, withIdentityScope } from "../contrib/files.mjs";

const REPO_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "../..");

export class UsageError extends Error {}

export const DEVNET_STACK_SCRIPT =
  "demo/midgard-node-tools/dist/devnet-stack.js";
export const WORKTREE_SYNC_MANIFEST = ".verify-pr-sync.json";
export const WORKTREE_SYNC_SCHEMA = "midgard-verify-pr-sync/v1";

const MAX_CARDANO_SOCKET_BYTES = 100;
const CARDANO_SOCKET_SUFFIX = "cardano/ipc/node.socket";

const LOCAL_DEVNET_GENERATED = new Set([
  "demo/midgard-core/src/generated-deployment-profiles.ts",
  "onchain/plutarch/src/Midgard/Env/Profiles.hs",
]);

const isUnderTmp = (dir) => dir === "/tmp" || dir.startsWith("/tmp/");

const socketFitsSunPath = (runDir) =>
  Buffer.byteLength(join(runDir, CARDANO_SOCKET_SUFFIX), "utf8") <=
  MAX_CARDANO_SOCKET_BYTES;

/**
 * Resolves symlinks on the deepest existing ancestor of `target` so distinct-path
 * and `/tmp` checks cannot be bypassed by symlink aliases or uncreated leaves.
 */
export const canonicalPath = (target) => {
  const abs = resolve(target);
  const tail = [];
  let current = abs;
  while (!existsSync(current)) {
    const parent = dirname(current);
    if (parent === current) return abs;
    tail.push(basename(current));
    current = parent;
  }
  const real = realpathSync(current);
  return tail.length === 0 ? real : join(real, ...tail.reverse());
};

/**
 * Picks a short, durable run directory outside `/tmp` (respecting the watcher's
 * non-`/tmp` guard and Linux's 100-byte Cardano Unix socket path cap).
 */
export const resolveDevnetRunDir = (
  root,
  { pid = process.pid, homeDir = homedir() } = {},
) => {
  const candidates = [
    resolve(root, "artifacts", `vpr-${String(pid)}`),
    resolve(homeDir, ".cache", `vpr-${String(pid)}`),
  ];
  for (const dir of candidates) {
    if (
      !isUnderTmp(dir) &&
      !isUnderTmp(canonicalPath(dir)) &&
      socketFitsSunPath(dir)
    ) {
      return dir;
    }
  }
  throw new Error(
    `cannot derive a non-/tmp devnet run dir within ${String(MAX_CARDANO_SOCKET_BYTES)}-byte socket cap`,
  );
};

/**
 * Picks a cached detached git worktree path outside `/tmp` and distinct from
 * the caller's physical checkout so `devnet-stack up` (`deployment:build
 * local-devnet-testing`) never mutates the caller's `preprod-testing` tree.
 */
export const resolveDevnetWorktreeDir = (
  root,
  { override, homeDir = homedir() } = {},
) => {
  const resolvedRoot = canonicalPath(root);
  const candidate =
    override !== undefined
      ? resolve(override)
      : resolve(
          homeDir,
          ".cache",
          `vpr-wt-${createHash("sha256").update(resolvedRoot).digest("hex").slice(0, 8)}`,
        );
  const canonicalCandidate = canonicalPath(candidate);
  if (isUnderTmp(candidate) || isUnderTmp(canonicalCandidate)) {
    throw new UsageError(
      `--devnet-worktree must not be under /tmp (got '${candidate}')`,
    );
  }
  if (canonicalCandidate === resolvedRoot) {
    throw new UsageError(
      `--devnet-worktree must be distinct from the caller checkout ('${resolvedRoot}')`,
    );
  }
  return candidate;
};

/**
 * Classifies paths excluded from worktree synchronization by delegating
 * project output ownership to `scripts/contrib/files.mjs:sourceInput` (which
 * keeps `demo/vendor/*.tgz` as source while excluding `demo/midgard-validation/vendor`,
 * `dist`, `target`, `dist-newstyle`, and `node_modules`).
 */
export const isExcludedWorktreeSyncPath = (relPath, root = REPO_ROOT) => {
  const normalized = relPath.replaceAll("\\", "/").replace(/^\.\//u, "");
  if (
    normalized === "" ||
    normalized === WORKTREE_SYNC_MANIFEST ||
    normalized === "onchain/plutarch/plutus.json" ||
    normalized === "onchain/plutarch/plutus.json.deployment.json" ||
    normalized.startsWith("onchain/plutarch/build/") ||
    normalized === "artifacts" ||
    normalized.startsWith("artifacts/") ||
    normalized.split("/").includes(".probe-dist")
  ) {
    return true;
  }
  return withIdentityScope(() => !sourceInput(root, normalized));
};

export const cleanGitEnv = (env = process.env) => {
  const next = { ...env };
  for (const key of Object.keys(next)) {
    if (key.startsWith("GIT_")) delete next[key];
  }
  return next;
};

const runGit = (cwd, args, env) => {
  const res = spawnSync("git", args, {
    cwd,
    env: cleanGitEnv(env),
    encoding: "utf8",
    maxBuffer: 64 * 1024 * 1024,
  });
  if (res.error) throw res.error;
  if (res.status !== 0) {
    throw new Error(
      `git ${args.join(" ")} failed in ${cwd}: ${(res.stderr || res.stdout).trim()}`,
    );
  }
  return res.stdout;
};

const listRegisteredWorktrees = (resolvedRoot, env) => {
  const raw = runGit(resolvedRoot, ["worktree", "list", "--porcelain"], env);
  const stanzas = raw.trim().split(/\n\n+/u).filter(Boolean);
  return stanzas.map((stanza, index) => {
    const lines = stanza.split("\n");
    const wtLine = lines.find((line) => line.startsWith("worktree "));
    const path = wtLine ? wtLine.slice("worktree ".length) : "";
    return {
      path,
      canonical: path ? canonicalPath(path) : "",
      detached: lines.includes("detached"),
      isMain: index === 0,
    };
  });
};

const readValidSyncManifest = (worktreeDir) => {
  const manifestPath = join(worktreeDir, WORKTREE_SYNC_MANIFEST);
  if (!existsSync(manifestPath)) return null;
  try {
    if (!lstatSync(manifestPath).isFile()) return null;
    const parsed = JSON.parse(readFileSync(manifestPath, "utf8"));
    if (
      !parsed ||
      typeof parsed !== "object" ||
      typeof parsed.headSha !== "string" ||
      !/^[0-9a-f]{40}$/u.test(parsed.headSha) ||
      !Array.isArray(parsed.syncedFiles) ||
      !Array.isArray(parsed.deletedFiles) ||
      (parsed.owner !== undefined && parsed.owner !== "verify-pr")
    ) {
      return null;
    }
    return parsed;
  } catch {
    return null;
  }
};

/**
 * Extracts unique touched paths from `git status --porcelain=v1 -z`.
 * Distinguishes rename (`R`: touches both new and old paths) from copy (`C`:
 * touches only the new copy path, never deleting the original source).
 */
export const parseGitStatusPorcelainZ = (output) => {
  const touched = new Set();
  const entries = output.split("\0");
  for (let i = 0; i < entries.length; i += 1) {
    const entry = entries[i];
    if (!entry) continue;
    const x = entry[0];
    const y = entry[1];
    const path = entry.slice(3);
    const isRename = x === "R" || y === "R";
    const isCopy = x === "C" || y === "C";
    if (isRename || isCopy) {
      // `-z` format for rename/copy: `XY <new>\0<old>\0`.
      const oldPath = entries[++i];
      if (isRename && oldPath) touched.add(oldPath);
      if (path) touched.add(path);
      continue;
    }
    if (path) touched.add(path);
  }
  return [...touched];
};

const copyFileIfChanged = (src, dst) => {
  const srcBuf = readFileSync(src);
  const srcMode = statSync(src).mode & 0o777;
  if (existsSync(dst)) {
    const dstBuf = readFileSync(dst);
    const dstMode = statSync(dst).mode & 0o777;
    if (srcBuf.equals(dstBuf) && srcMode === dstMode) return false;
  }
  mkdirSync(dirname(dst), { recursive: true });
  writeFileSync(dst, srcBuf);
  chmodSync(dst, srcMode);
  return true;
};

/**
 * Creates or updates a cached detached git worktree synced from `root` (`HEAD`
 * + uncommitted tracked/untracked source edits, excluding build outputs and
 * `plutus.json*`), leaving `root` untouched on `preprod-testing`.
 *
 * Refuses any pre-existing directory unless it is already a registered detached
 * worktree of this repository carrying a valid `.verify-pr-sync.json` manifest.
 */
export const syncDevnetWorktree = ({
  root,
  worktreeDir,
  env = process.env,
}) => {
  const resolvedRoot = realpathSync(root);
  const canonicalWt = canonicalPath(worktreeDir);
  if (canonicalWt === resolvedRoot) {
    throw new Error(
      `refusing to sync devnet worktree onto caller checkout '${resolvedRoot}'`,
    );
  }
  const headSha = runGit(resolvedRoot, ["rev-parse", "HEAD"], env).trim();

  let created = false;
  let previous = { headSha: null, syncedFiles: [], deletedFiles: [] };
  if (existsSync(worktreeDir)) {
    const registered = listRegisteredWorktrees(resolvedRoot, env).find(
      (entry) => entry.canonical === canonicalWt,
    );
    const manifest = readValidSyncManifest(worktreeDir);
    if (!registered || registered.isMain || !registered.detached || !manifest) {
      throw new Error(
        `refusing to reuse '${worktreeDir}': existing directory is not a detached verify-pr-owned worktree of '${resolvedRoot}'`,
      );
    }
    previous = manifest;
  } else {
    mkdirSync(dirname(worktreeDir), { recursive: true });
    runGit(
      resolvedRoot,
      ["worktree", "add", "--detach", worktreeDir, headSha],
      env,
    );
    created = true;
  }

  const statusOut = runGit(
    resolvedRoot,
    ["status", "--porcelain=v1", "-z", "--untracked-files=all"],
    env,
  );
  const touched = withIdentityScope(() =>
    parseGitStatusPorcelainZ(statusOut).filter(
      (p) => !isExcludedWorktreeSyncPath(p, resolvedRoot),
    ),
  );
  const activeModified = [];
  const activeDeleted = [];
  for (const rel of touched.sort()) {
    const src = join(resolvedRoot, rel);
    if (existsSync(src)) {
      if (statSync(src).isFile()) activeModified.push(rel);
    } else {
      activeDeleted.push(rel);
    }
  }
  const activeSet = new Set([...activeModified, ...activeDeleted]);

  const wtHead = runGit(worktreeDir, ["rev-parse", "HEAD"], env).trim();
  if (!created) {
    if (wtHead !== headSha) {
      for (const oldPath of previous.syncedFiles ?? []) {
        if (!LOCAL_DEVNET_GENERATED.has(oldPath)) {
          rmSync(join(worktreeDir, oldPath), { force: true });
        }
      }
      runGit(worktreeDir, ["checkout", "--detach", "--force", headSha], env);
    } else {
      // Restore files that were dirty in the previous sync but are now clean
      // in the caller checkout, without clobbering `local-devnet-testing`
      // generated profile files unless the caller had edited them previously.
      for (const oldPath of new Set([
        ...(previous.syncedFiles ?? []),
        ...(previous.deletedFiles ?? []),
      ])) {
        if (activeSet.has(oldPath)) continue;
        const tracked = spawnSync(
          "git",
          ["cat-file", "-e", `${headSha}:${oldPath}`],
          { cwd: worktreeDir, env: cleanGitEnv(env), stdio: "ignore" },
        );
        if (tracked.status === 0) {
          runGit(worktreeDir, ["checkout", headSha, "--", oldPath], env);
        } else {
          rmSync(join(worktreeDir, oldPath), { force: true });
        }
      }
    }
  }

  // Apply deletions before copies so recreated paths and replacements converge.
  for (const rel of activeDeleted) {
    rmSync(join(worktreeDir, rel), { force: true });
  }
  let copiedCount = 0;
  for (const rel of activeModified) {
    const src = join(resolvedRoot, rel);
    if (!existsSync(src) || statSync(src).isDirectory()) continue;
    if (copyFileIfChanged(src, join(worktreeDir, rel))) copiedCount += 1;
  }

  writeFileSync(
    join(worktreeDir, WORKTREE_SYNC_MANIFEST),
    `${JSON.stringify(
      {
        schema: WORKTREE_SYNC_SCHEMA,
        owner: "verify-pr",
        sourceRoot: resolvedRoot,
        headSha,
        syncedFiles: activeModified,
        deletedFiles: activeDeleted,
      },
      null,
      2,
    )}\n`,
  );

  return {
    created,
    headSha,
    worktreeDir,
    copiedCount,
    syncedFiles: activeModified.length,
    deletedFiles: activeDeleted.length,
  };
};

export const removeRunDirWithDockerFallback = (
  dir,
  {
    rmFn = (target, opts) => rmSync(target, opts),
    spawnSyncFn = spawnSync,
    hasDockerFn = () => {
      const res = spawnSync("docker", ["--version"], { stdio: "ignore" });
      return res.error === undefined && res.status === 0;
    },
  } = {},
) => {
  try {
    rmFn(dir, { recursive: true, force: true });
    return { removed: true, usedDockerFallback: false };
  } catch (error) {
    const code = error?.code;
    if (
      (code !== "EACCES" && code !== "EPERM" && code !== "ENOTEMPTY") ||
      !hasDockerFn()
    ) {
      throw error;
    }
    const resolvedDir = resolve(dir);
    const cleanup = spawnSyncFn(
      "docker",
      [
        "run",
        "--rm",
        "-v",
        `${resolvedDir}:/cleanup`,
        "alpine",
        "sh",
        "-c",
        "rm -rf /cleanup/* /cleanup/.[!.]* /cleanup/..?*",
      ],
      { encoding: "utf8", stdio: ["ignore", "pipe", "pipe"] },
    );
    if (cleanup.error || cleanup.status !== 0) {
      throw error;
    }
    rmFn(dir, { recursive: true, force: true });
    return { removed: true, usedDockerFallback: true };
  }
};

export const resolveFreshMidgardExportBin = (root, env = process.env) => {
  if (env.MIDGARD_EXPORT_BIN?.trim()) return undefined;
  const projectDir = resolve(root, "onchain/plutarch");
  if (!existsSync(join(projectDir, "dist-newstyle"))) return undefined;
  const locate = spawnSync("cabal", ["list-bin", "exe:midgard-export"], {
    cwd: projectDir,
    env,
    encoding: "utf8",
    stdio: ["ignore", "pipe", "pipe"],
  });
  if (locate.error !== undefined || locate.status !== 0) return undefined;
  const binary = locate.stdout.trim().split("\n").pop()?.trim() ?? "";
  if (!binary || !existsSync(binary)) return undefined;
  try {
    const binMtimeMs = statSync(binary).mtimeMs;
    for (const { path } of blueprintSourceFiles(root)) {
      if (statSync(path).mtimeMs > binMtimeMs) return undefined;
    }
    return binary;
  } catch {
    return undefined;
  }
};
