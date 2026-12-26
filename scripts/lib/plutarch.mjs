#!/usr/bin/env node

// Resolves the Plutarch blueprint exporter (`midgard-export`) for this checkout.
//
// In CI or test fixtures where a prebuilt exporter is supplied, set
// `MIDGARD_EXPORT_BIN` to its executable path. Otherwise, this module runs an
// incremental `cabal build exe:midgard-export` in `onchain/plutarch` so every
// blueprint build reflects the current Haskell sources, then locates the
// executable via `cabal list-bin exe:midgard-export`.
//
// CLI: `node scripts/lib/plutarch.mjs` prints the `midgard-export` binary path.

import { spawnSync } from "node:child_process";
import { existsSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const defaultRepoRoot = resolve(
  dirname(fileURLToPath(import.meta.url)),
  "../..",
);

/**
 * Lightweight availability check (does not trigger a build): returns the
 * configured `MIDGARD_EXPORT_BIN` or checks that `cabal` is runnable on PATH.
 */
export const plutarchCompilerCheck = ({ env = process.env } = {}) => {
  const override = env.MIDGARD_EXPORT_BIN?.trim();
  if (override) {
    const binary = resolve(override);
    if (!existsSync(binary)) {
      throw new Error(`MIDGARD_EXPORT_BIN does not exist: ${binary}`);
    }
    return {
      available: true,
      binary,
      detail: `midgard-export (${binary})`,
    };
  }
  const probe = spawnSync("cabal", ["--version"], {
    encoding: "utf8",
    stdio: ["ignore", "pipe", "pipe"],
  });
  if (probe.error !== undefined || probe.status !== 0) {
    throw new Error(
      `cabal is not available (${(probe.error?.message ?? probe.stderr ?? `exit ${String(probe.status)}`).trim()})`,
    );
  }
  const firstLine = (probe.stdout ?? "").trim().split("\n")[0] ?? "cabal";
  return { available: true, binary: "cabal", detail: firstLine };
};

/**
 * Ensures `midgard-export` is built for `root` (unless `MIDGARD_EXPORT_BIN` is
 * set) and returns its executable path.
 */
export const plutarchExporterBinary = ({
  root = defaultRepoRoot,
  env = process.env,
} = {}) => {
  const override = env.MIDGARD_EXPORT_BIN?.trim();
  if (override) {
    const binary = resolve(override);
    if (!existsSync(binary)) {
      throw new Error(`MIDGARD_EXPORT_BIN does not exist: ${binary}`);
    }
    return binary;
  }
  const projectDir = resolve(root, "onchain/plutarch");
  const build = spawnSync("cabal", ["build", "exe:midgard-export"], {
    cwd: projectDir,
    env,
    stdio: "inherit",
  });
  if (build.error !== undefined || build.status !== 0) {
    throw new Error(
      `cabal build exe:midgard-export failed in ${projectDir}: ${build.error?.message ?? `exit ${String(build.status)}`}`,
    );
  }
  const locate = spawnSync("cabal", ["list-bin", "exe:midgard-export"], {
    cwd: projectDir,
    env,
    encoding: "utf8",
    stdio: ["ignore", "pipe", "pipe"],
  });
  if (locate.error !== undefined || locate.status !== 0) {
    throw new Error(
      `cabal list-bin exe:midgard-export failed: ${(locate.error?.message ?? locate.stderr).trim()}`,
    );
  }
  const binary = locate.stdout.trim().split("\n").pop()?.trim() ?? "";
  if (!binary || !existsSync(binary)) {
    throw new Error(
      `cabal list-bin exe:midgard-export did not return an existing executable: ${binary}`,
    );
  }
  return binary;
};

if (
  process.argv[1] !== undefined &&
  resolve(process.argv[1]) === fileURLToPath(import.meta.url)
) {
  try {
    process.stdout.write(`${plutarchExporterBinary()}\n`);
  } catch (error) {
    process.stderr.write(`${error.message}\n`);
    process.exit(1);
  }
}
