import { spawnSync } from "node:child_process";
import {
  accessSync,
  constants,
  existsSync,
  readFileSync,
  realpathSync,
  statSync,
} from "node:fs";
import { delimiter, dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const shimDir = fileURLToPath(new URL("../bin", import.meta.url));
const shimBin = resolve(shimDir, "pnpm");
const shimScript = fileURLToPath(new URL("../pnpm.mjs", import.meta.url));

export const pinnedPnpmEnvironment = (env) => ({
  ...env,
  PATH: `${shimDir}${delimiter}${env.PATH ?? ""}`,
});

const safeRealpath = (path) => {
  try {
    return realpathSync(path);
  } catch {
    return resolve(path);
  }
};

const isExecutableFile = (path) => {
  try {
    accessSync(path, constants.X_OK);
    return statSync(path).isFile();
  } catch {
    return false;
  }
};

const pathEntries = (env = process.env) =>
  (env.PATH ?? "").split(delimiter).filter(Boolean);

const expectedPinnedPnpmVersion = (cwd) => {
  let current = resolve(cwd);
  for (;;) {
    const manifest = resolve(current, "package.json");
    if (existsSync(manifest)) {
      try {
        const pkg = JSON.parse(readFileSync(manifest, "utf8"));
        const match = /^pnpm@([^+]+)/u.exec(pkg.packageManager ?? "");
        if (match) return match[1];
      } catch {
        // Ignore malformed manifests while walking upward.
      }
    }
    const parent = dirname(current);
    if (parent === current) return undefined;
    current = parent;
  }
};

const hasCorepack = (env = process.env) =>
  pathEntries(env).some((dir) => isExecutableFile(resolve(dir, "corepack")));

const findMatchingDirectPnpm = (cwd, env = process.env) => {
  const expected = expectedPinnedPnpmVersion(cwd);
  if (!expected) return undefined;
  const selfPaths = new Set([safeRealpath(shimBin), safeRealpath(shimScript)]);
  const seen = new Set();
  for (const dir of pathEntries(env)) {
    const candidate = resolve(dir, "pnpm");
    if (!isExecutableFile(candidate)) continue;
    const real = safeRealpath(candidate);
    if (selfPaths.has(real) || seen.has(real)) continue;
    seen.add(real);
    const probe = spawnSync(candidate, ["--version"], {
      cwd,
      env: { ...env, MIDGARD_PNPM_NO_SHIM: "1" },
      encoding: "utf8",
      timeout: 5_000,
    });
    if (
      probe.error === undefined &&
      probe.status === 0 &&
      probe.stdout.trim().split("\n").at(-1) === expected
    ) {
      return candidate;
    }
  }
  return undefined;
};

// Corepack selects the immutable packageManager pin from this working
// directory. A pnpm 10 docs process must not run the pnpm 11 demo recipes.
// When corepack is absent (e.g. Nix/Homebrew shells with pnpm installed
// directly), resolve an external `pnpm` binary by absolute path only when its
// exact version matches the pin (never re-invoking scripts/bin/pnpm).
export const pinnedPnpm = (cwd, args, env = process.env) => {
  const direct = !hasCorepack(env)
    ? findMatchingDirectPnpm(cwd, env)
    : undefined;
  return {
    argv: direct ? [direct, ...args] : ["corepack", "pnpm", ...args],
    cwd,
  };
};
// A recipe run in a checkout nobody installed fails deep inside its first
// import (ERR_MODULE_NOT_FOUND). Name the cause and the one command that
// fixes it instead.
export const requireInstalled = (root) => {
  if (!existsSync(resolve(root, "demo/node_modules")))
    throw new Error(
      `demo/node_modules is missing in ${root}: the workspace was never installed. ` +
        "Run `node scripts/contrib.mjs worktree setup` there (install, blueprint, prerequisite builds), then retry",
    );
};
export const pinnedPnpmVersion = (cwd) => {
  const step = pinnedPnpm(cwd, ["--version"]);
  const result = spawnSync(step.argv[0], step.argv.slice(1), {
    cwd: step.cwd,
    encoding: "utf8",
    timeout: 10_000,
  });
  if (result.error)
    return {
      error: result.error.message,
      missing: result.error.code === "ENOENT",
    };
  if (result.status !== 0)
    return {
      error: `${step.argv.join(" ")} exited ${result.status}: ${result.stderr.trim()}`,
    };
  return { version: result.stdout.trim().split("\n").at(-1) };
};
