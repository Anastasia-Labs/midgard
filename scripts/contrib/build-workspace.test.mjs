import assert from "node:assert/strict";
import fs, {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { syncBuiltinESMExports } from "node:module";
import { tmpdir } from "node:os";
import { resolve } from "node:path";
import test from "node:test";

import { main } from "../contrib.mjs";
import { buildPackage, buildWorkspace, checkBuild } from "./build.mjs";
import { atomicJson, json } from "./files.mjs";

const workspace = (t) => {
  const root = mkdtempSync(resolve(tmpdir(), "midgard-build-workspace-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  mkdirSync(resolve(root, "demo/node_modules"), { recursive: true });
  return root;
};

const recipe = (root, name, expression, manifest = {}, prerequisites = []) => {
  const directory = resolve(root, "demo", name);
  atomicJson(resolve(directory, "package.json"), {
    name,
    scripts: {
      build: `node ../../scripts/contrib.mjs build --package ${name}`,
    },
    midgardTasks: {
      build: {
        steps: [{ command: ["node", "build.mjs"] }],
        outputs: ["dist"],
        prerequisites,
      },
    },
    ...manifest,
  });
  writeFileSync(
    resolve(directory, "build.mjs"),
    `
    import {mkdirSync, readFileSync, writeFileSync} from "node:fs";
    mkdirSync("dist", {recursive:true});
    writeFileSync("dist/value", ${expression});
  `,
  );
};

const consumers = (t) => {
  const root = workspace(t);
  recipe(root, "shared", 'process.env.MIDGARD_TEST_BUILD_FLAVOR ?? "original"');
  const readShared = 'readFileSync("../shared/dist/value")';
  recipe(root, "browser", readShared, {
    dependencies: { shared: "workspace:*" },
  });
  recipe(
    root,
    "cli",
    readShared,
    { devDependencies: { shared: "workspace:*" } },
    [{ kind: "build", package: "shared" }],
  );
  atomicJson(resolve(root, "demo/source-only/package.json"), {
    name: "source-only",
  });
  return root;
};

const statuses = ({ packages, exitCode }) => {
  assert.equal(exitCode, 0, packages.at(-1)?.path);
  assert.deepEqual(
    packages.map((r) => r.package),
    ["shared", "browser", "cli"],
  );
  return packages.map((r) => r.status);
};

test("a warm workspace hashes shared dist once and writes each package's own skip receipt", async (t) => {
  const root = consumers(t);
  const cold = await buildWorkspace(root);
  assert.deepEqual(statuses(cold), ["passed", "passed", "passed"]);
  const output = resolve(root, "demo/shared/dist/value");
  let reads = 0;
  const original = readFileSync;
  const read = t.mock.method(fs, "readFileSync", (file, ...args) => {
    if (file === output) reads++;
    return original(file, ...args);
  });
  syncBuiltinESMExports();
  t.after(() => {
    read.mock.restore();
    syncBuiltinESMExports();
  });
  const warm = await buildWorkspace(root);
  assert.deepEqual(statuses(warm), ["fresh", "fresh", "fresh"]);
  assert.equal(reads, 1);
  for (const [index, receipt] of warm.packages.entries()) {
    const saved = json(receipt.path);
    assert.equal(saved.package, receipt.package);
    assert.equal(saved.builtBy, cold.packages[index].path);
    assert.deepEqual(saved.steps, []);
  }
});

test("consumers see repaired dist bytes and rebuild when only the dependency output changes", async (t) => {
  const root = consumers(t);
  await buildWorkspace(root);
  writeFileSync(resolve(root, "demo/shared/dist/value"), "damaged");
  assert.deepEqual(statuses(await buildWorkspace(root)), [
    "passed",
    "fresh",
    "fresh",
  ]);
  const env = { ...process.env, MIDGARD_TEST_BUILD_FLAVOR: "changed" };
  const changed = await buildWorkspace(root, { env });
  assert.deepEqual(statuses(changed), ["passed", "passed", "passed"]);
  for (const name of ["browser", "cli"]) {
    assert.equal(
      readFileSync(resolve(root, "demo", name, "dist/value"), "utf8"),
      "changed",
    );
    assert.equal(checkBuild(root, name, { env }).status, "fresh");
  }
});

test("forcing the workspace rebuilds each target once while a focused force leaves fresh prerequisites alone", async (t) => {
  const root = consumers(t);
  const cold = await buildWorkspace(root);
  await buildPackage(root, "browser", { force: true });
  assert.equal(checkBuild(root, "shared").stamp.receipt, cold.packages[0].path);
  for (const options of [
    { force: true },
    { env: { ...process.env, MIDGARD_CONTRIB_FORCE_BUILD: "1" } },
  ]) {
    const built = await buildWorkspace(root, options);
    assert.deepEqual(statuses(built), ["passed", "passed", "passed"]);
    assert.equal(
      checkBuild(root, "shared").stamp.receipt,
      built.packages[0].path,
    );
  }
});

test("unbound reads leave a successful build unstamped on every pass", async (t) => {
  const root = workspace(t);
  recipe(
    root,
    "browser",
    `readFileSync(${JSON.stringify(process.execPath)}).subarray(0, 4)`,
  );
  for (let i = 0; i < 2; i++) {
    const { packages, exitCode } = await buildWorkspace(root);
    assert.equal(exitCode, 0);
    assert.equal(packages[0].status, "passed");
    assert.match(
      packages[0].reason,
      /which is outside the checkout and its installed packages/u,
    );
    assert.equal(checkBuild(root, "browser").status, "missing");
  }
});

test("a failed prerequisite stops the workspace before either consumer runs", async (t) => {
  const root = consumers(t);
  writeFileSync(resolve(root, "demo/shared/build.mjs"), "process.exit(9);");
  const result = await buildWorkspace(root);
  assert.equal(result.exitCode, 1);
  assert.deepEqual(
    result.packages.map(({ package: name, status }) => [name, status]),
    [["shared", "failed"]],
  );
  assert.equal(result.packages[0].steps[0].exitCode, 9);
});

test("build --all refuses unguarded scripts and ambiguous targets", async (t) => {
  const root = workspace(t);
  atomicJson(resolve(root, "demo/raw/package.json"), {
    name: "raw",
    scripts: { build: "tsup" },
  });
  await assert.rejects(
    buildWorkspace(root),
    /raw has no guarded build recipe/u,
  );
  const errors = [];
  t.mock.method(console, "error", (message) => errors.push(message));
  for (const args of [["build", "--package", "raw"], ["test"]]) {
    assert.equal(await main([...args, "--all", "--root", root]), 2);
    assert.match(
      errors.at(-1),
      /--all is only valid for build without --package/u,
    );
  }
});
