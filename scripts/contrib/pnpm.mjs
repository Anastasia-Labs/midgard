import { spawnSync } from "node:child_process";
import { existsSync, readFileSync } from "node:fs";
import { delimiter, dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

export const pinnedPnpmEnvironment = (env) => ({
  ...env,
  PATH: `${fileURLToPath(new URL("../bin", import.meta.url))}${delimiter}${env.PATH ?? ""}`,
});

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

let corepackAvailable;
const hasCorepack = () => {
  if (corepackAvailable === undefined) {
    const probe = spawnSync("corepack", ["--version"], {
      encoding: "utf8",
      timeout: 5_000,
    });
    corepackAvailable = probe.error?.code !== "ENOENT";
  }
  return corepackAvailable;
};

const matchingDirectPnpm = (cwd) => {
  const expected = expectedPinnedPnpmVersion(cwd);
  if (!expected) return false;
  const probe = spawnSync("pnpm", ["--version"], {
    cwd,
    encoding: "utf8",
    timeout: 5_000,
  });
  return (
    probe.error === undefined &&
    probe.status === 0 &&
    probe.stdout.trim().split("\n").at(-1) === expected
  );
};

// Corepack selects the immutable packageManager pin from this working
// directory. A pnpm 10 docs process must not run the pnpm 11 demo recipes.
// When corepack is absent (e.g. Nix/Homebrew shells with pnpm installed
// directly), allow direct `pnpm` only when its exact version matches the pin.
export const pinnedPnpm = (cwd, args) => ({
  argv:
    !hasCorepack() && matchingDirectPnpm(cwd)
      ? ["pnpm", ...args]
      : ["corepack", "pnpm", ...args],
  cwd,
});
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
      error: `corepack pnpm --version exited ${result.status}: ${result.stderr.trim()}`,
    };
  return { version: result.stdout.trim().split("\n").at(-1) };
};
