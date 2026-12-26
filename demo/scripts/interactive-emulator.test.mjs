import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  chmod,
  cp,
  mkdir,
  mkdtemp,
  readdir,
  readFile,
  rm,
  symlink,
  writeFile,
} from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { fileURLToPath, pathToFileURL } from "node:url";

import { deploymentProfileInputs } from "../../scripts/preflight/derive.mjs";

const root = fileURLToPath(new URL("../../", import.meta.url));

/**
 * Set `name` in process.env for the rest of the test (undefined deletes it).
 */
const withEnv = (t, name, value) => {
  const previous = process.env[name];
  t.after(() => {
    if (previous === undefined) delete process.env[name];
    else process.env[name] = previous;
  });
  if (value === undefined) delete process.env[name];
  else process.env[name] = value;
};

const makeFixture = async (t) => {
  const fixture = await mkdtemp(join(tmpdir(), "midgard-interactive-setup-"));
  t.after(() => rm(fixture, { recursive: true, force: true }));
  // A minimal isolated producer tree with a stub midgard-export executable
  // that writes a minimal CIP-57 blueprint for the requested profile without
  // compiling the full Haskell package or mutating the working checkout.
  for (const path of [
    "config/deployments",
    "demo/package.json",
    "demo/midgard-test-support/interactive-emulator.js",
    "demo/midgard-test-support/build-lock.js",
    // The profile generator and every file it names, derived.
    ...deploymentProfileInputs(root),
  ]) {
    const target = join(fixture, path);
    await mkdir(dirname(target), { recursive: true });
    await cp(join(root, path), target, { recursive: true });
  }
  await symlink(
    join(root, "demo/node_modules"),
    join(fixture, "demo/node_modules"),
    "dir",
  );
  for (const directory of [
    "demo/midgard-core/src",
    "onchain/plutarch/src/Midgard/Env",
    "onchain/plutarch/app",
    "onchain/plutarch/build/interactive-emulator",
  ])
    await mkdir(join(fixture, directory), { recursive: true });
  await writeFile(
    join(fixture, "onchain/plutarch/midgard-plutarch.cabal"),
    "cabal-version: 3.0\nname: midgard-plutarch\n",
  );
  await writeFile(
    join(fixture, "onchain/plutarch/cabal.project"),
    "packages: .\n",
  );
  await writeFile(
    join(fixture, "onchain/plutarch/blueprint-schema.json"),
    JSON.stringify({ validators: [], definitions: {} }),
  );
  await writeFile(
    join(fixture, "onchain/plutarch/app/Main.hs"),
    "module Main where\nmain :: IO ()\nmain = pure ()\n",
  );
  const exporter = join(fixture, "stub-midgard-export.mjs");
  await writeFile(
    exporter,
    `#!/usr/bin/env node
import { mkdirSync, writeFileSync } from "node:fs";
import { dirname } from "node:path";
const args = process.argv.slice(2);
const out = args.at(-1);
mkdirSync(dirname(out), { recursive: true });
writeFileSync(
  out,
  JSON.stringify({
    preamble: { title: "stub", version: "0.0.0", plutusVersion: "v3" },
    validators: [{ title: "always.always.spend", compiledCode: "00", hash: "00".repeat(28) }],
  }) + "\\n",
);
`,
  );
  await chmod(exporter, 0o755);
  withEnv(t, "MIDGARD_EXPORT_BIN", exporter);

  const load = (path) => import(pathToFileURL(join(fixture, path)).href);
  const profiles = await load("demo/scripts/deployment-profiles.mjs");
  const stamp = await load("demo/scripts/lib/blueprint-stamp.mjs");
  const setup = await load("demo/midgard-test-support/interactive-emulator.js");
  await profiles.generateProfiles("preprod-testing", false);
  const profile = profiles.readProfiles()[setup.interactiveEmulatorProfile];
  const blueprint = setup.interactiveEmulatorBlueprint;
  const record = async () =>
    writeFile(
      stamp.buildRecordPath(blueprint),
      JSON.stringify({
        profile,
        profileDigest: profiles.profileDigest(profile),
        blueprintHash: stamp.blueprintHash(blueprint),
        sourceHash: stamp.blueprintSourceHash(fixture),
      }),
    );
  return { fixture, profiles, stamp, setup, blueprint, record };
};

/** Whether `path` holds a blueprint the exporter wrote. */
const isBuilt = async (path) => {
  try {
    return JSON.parse(await readFile(path, "utf8")).validators.length > 0;
  } catch {
    return false;
  }
};

for (const generated of [
  "demo/midgard-core/src/generated-deployment-profiles.ts",
  "onchain/plutarch/src/Midgard/Env/Profiles.hs",
]) {
  test(`interactive setup refuses stale ${generated} despite a fresh cache stamp`, async (t) => {
    const { fixture, stamp, setup, blueprint, record } = await makeFixture(t);
    // Only stamp admission is under test; these bytes are never evaluated.
    await writeFile(blueprint, "cache-admission-test");
    await record();
    await setup.default();
    const target = join(fixture, generated);
    await writeFile(
      target,
      (await readFile(target, "utf8")) + "\n-- stale producer output\n",
    );
    await record();
    assert.equal(
      stamp.checkBlueprintStamp({ blueprintPath: blueprint }).status,
      "fresh",
    );
    await assert.rejects(setup.default(), /Stale generated deployment file/u);
    assert.equal(await readFile(blueprint, "utf8"), "cache-admission-test");
  });
}

test(
  "interactive setup breaks a build lock left by a dead holder",
  { timeout: 60_000 },
  async (t) => {
    const { setup, blueprint } = await makeFixture(t);
    const lock = `${blueprint}.lock`;
    // A reaped child's PID names no running process. Without recovery, setup
    // waits out its ten-minute deadline and this test times out.
    const deadPid = spawnSync(process.execPath, ["-e", ""]).pid;
    await mkdir(lock);
    await writeFile(join(lock, "pid"), `${deadPid}\n`);
    await setup.default();
    assert.equal(await isBuilt(blueprint), true);
    assert.deepEqual(
      (await readdir(dirname(blueprint))).filter((name) =>
        name.startsWith("plutus.json.lock"),
      ),
      [],
    );
  },
);

test(
  "interactive setup waits on a build lock whose holder is running",
  { timeout: 60_000 },
  async (t) => {
    const { setup, blueprint, record } = await makeFixture(t);
    const lock = `${blueprint}.lock`;
    await mkdir(lock);
    await writeFile(join(lock, "pid"), `${process.pid}\n`);
    let settled = false;
    const waiting = setup.default().finally(() => {
      settled = true;
    });
    await delay(1_000);
    assert.equal(settled, false);
    // The holder publishing a fresh build is what releases a waiter.
    await writeFile(blueprint, "cache-admission-test");
    await record();
    await waiting;
    assert.equal(await readFile(join(lock, "pid"), "utf8"), `${process.pid}\n`);
  },
);

test("interactive setup rebuilds a stale blueprint by default", async (t) => {
  const { setup, blueprint, record } = await makeFixture(t);
  withEnv(t, "MIDGARD_REQUIRE_PREBUILT_BLUEPRINTS", undefined);
  await writeFile(blueprint, "cache-admission-test");
  await record();
  await writeFile(blueprint, "edited after its record");
  await setup.default();
  assert.equal(await isBuilt(blueprint), true);
  // Fresh now, so a second setup reuses it untouched.
  const built = await readFile(blueprint, "utf8");
  await setup.default();
  assert.equal(await readFile(blueprint, "utf8"), built);
});

for (const [name, corrupt] of [
  ["missing", async ({ blueprint }) => rm(blueprint)],
  [
    "modified after its record",
    async ({ blueprint }) => writeFile(blueprint, "edited after its record"),
  ],
  [
    "built for another profile",
    async ({ stamp, blueprint }) => {
      const path = stamp.buildRecordPath(blueprint);
      const recorded = JSON.parse(await readFile(path, "utf8"));
      await writeFile(
        path,
        JSON.stringify({ ...recorded, profileDigest: "0".repeat(64) }),
      );
    },
  ],
  [
    "built from other sources",
    async ({ fixture }) =>
      writeFile(
        join(fixture, "onchain/plutarch/cabal.project"),
        "packages: .\n-- changed\n",
      ),
  ],
]) {
  test(`required prebuilt interactive blueprint: ${name} fails instead of rebuilding`, async (t) => {
    const context = await makeFixture(t);
    const { setup, blueprint, record } = context;
    await writeFile(blueprint, "cache-admission-test");
    await record();
    withEnv(t, "MIDGARD_REQUIRE_PREBUILT_BLUEPRINTS", "1");
    await setup.default();
    await corrupt(context);
    await assert.rejects(
      setup.default(),
      /MIDGARD_REQUIRE_PREBUILT_BLUEPRINTS=1 forbids rebuilding the interactive emulator blueprint/u,
    );
    assert.equal(await isBuilt(blueprint), false);
  });
}
