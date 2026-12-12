import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  chmodSync,
  mkdirSync,
  mkdtempSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { resolve } from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";

import { buildPackage } from "./build.mjs";
import { pinnedPnpm, pinnedPnpmEnvironment } from "./pnpm.mjs";

const shimScript = fileURLToPath(new URL("../pnpm.mjs", import.meta.url));

test("a build in a checkout without demo/node_modules names the missing install and worktree setup", async (t) => {
  const root = mkdtempSync(resolve(tmpdir(), "contrib-pnpm-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  mkdirSync(resolve(root, "demo/app"), { recursive: true });
  writeFileSync(
    resolve(root, "demo/app/package.json"),
    JSON.stringify({
      name: "app",
      midgardTasks: {
        build: {
          steps: [{ command: ["tsup", "src/index.ts"] }],
          outputs: ["dist"],
        },
      },
      scripts: { "build:contrib-raw": "tsup src/index.ts" },
      devDependencies: { tsup: "8.0.0" },
    }),
  );
  await assert.rejects(
    buildPackage(root, "app"),
    /demo\/node_modules is missing .*contrib\.mjs worktree setup/u,
  );
});

test("pinnedPnpm never recurses into scripts/bin/pnpm when corepack is absent", (t) => {
  const root = mkdtempSync(resolve(tmpdir(), "contrib-pnpm-shim-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  writeFileSync(
    resolve(root, "package.json"),
    JSON.stringify({ packageManager: "pnpm@11.0.0-rc.0" }),
  );
  const cleanDir = resolve(root, "bin-empty");
  mkdirSync(cleanDir);
  const isolatedEnv = pinnedPnpmEnvironment({ PATH: cleanDir });

  assert.deepEqual(pinnedPnpm(root, ["--version"], isolatedEnv), {
    argv: ["corepack", "pnpm", "--version"],
    cwd: root,
  });

  // Invoking the shim itself without corepack fails fast instead of recursing.
  const shimRun = spawnSync(process.execPath, [shimScript, "--version"], {
    cwd: root,
    env: isolatedEnv,
    encoding: "utf8",
    timeout: 5_000,
  });
  assert.notEqual(shimRun.status, 0);
  assert.equal(shimRun.signal, null);
  assert.match(shimRun.stderr, /ENOENT/u);

  // When an external pnpm matching packageManager exists after scripts/bin,
  // pinnedPnpm selects that absolute binary instead of bare "pnpm".
  const extBin = resolve(root, "ext-bin");
  mkdirSync(extBin);
  const fakePnpm = resolve(extBin, "pnpm");
  writeFileSync(fakePnpm, "#!/bin/sh\necho 11.0.0-rc.0\n");
  chmodSync(fakePnpm, 0o755);
  const fallbackEnv = pinnedPnpmEnvironment({ PATH: extBin });
  assert.deepEqual(pinnedPnpm(root, ["run", "build"], fallbackEnv), {
    argv: [fakePnpm, "run", "build"],
    cwd: root,
  });
});

test("a bare pnpm inside a recipe run through the shim resolves to the shim", (t) => {
  const root = mkdtempSync(resolve(tmpdir(), "contrib-pnpm-nested-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  // Stands in for corepack running a package script: it reports which pnpm
  // that script's bare `pnpm` would find.
  const corepack = resolve(root, "corepack");
  writeFileSync(corepack, "#!/bin/sh\ncommand -v pnpm\n");
  chmodSync(corepack, 0o755);
  const run = spawnSync(process.execPath, [shimScript, "run", "build"], {
    cwd: root,
    env: { PATH: root },
    encoding: "utf8",
    timeout: 5_000,
  });
  assert.equal(run.status, 0, run.stderr);
  assert.equal(
    run.stdout.trim(),
    fileURLToPath(new URL("../bin/pnpm", import.meta.url)),
  );
});
