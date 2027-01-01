import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { test } from "node:test";

import {
  blueprintHash,
  blueprintSourceHash,
  buildRecordPath,
} from "../../scripts/lib/blueprint-stamp.mjs";
import setupBlueprintStamp, {
  blueprintStampDecision,
  ensureBlueprintReady,
  verifyBlueprintStamp,
} from "../blueprint-stamp-setup.js";
import { emulatorProfileBlueprint } from "../interactive-emulator.js";

const PROFILE_NAME = "preprod-emulator-testing";
const PROFILE_DIGEST = "a".repeat(64);
const GENERATED_PROFILES = `export const DEPLOYMENT_PROFILES = { "${PROFILE_NAME}": { name: "${PROFILE_NAME}" } };
export const DEPLOYMENT_PROFILE_DIGESTS = { "${PROFILE_NAME}": "${PROFILE_DIGEST}" };
export const SELECTED_DEPLOYMENT_PROFILE = DEPLOYMENT_PROFILES["${PROFILE_NAME}"];
export const SELECTED_DEPLOYMENT_PROFILE_DIGEST = DEPLOYMENT_PROFILE_DIGESTS["${PROFILE_NAME}"];
`;

// A tree with everything the stamp and `requireBlueprint` read, plus a second
// blueprint outside onchain/plutarch standing in for an explicitly named copy.
const withTree = (t) => {
  const root = mkdtempSync(join(tmpdir(), "midgard-stamp-setup-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  const write = (path, contents) => {
    mkdirSync(dirname(join(root, path)), { recursive: true });
    writeFileSync(join(root, path), contents);
    return join(root, path);
  };
  write("onchain/plutarch/midgard-plutarch.cabal", "name: midgard-plutarch\n");
  write("onchain/plutarch/cabal.project", "packages: .\n");
  write("onchain/plutarch/blueprint-schema.json", '{"validators":[]}\n');
  write(
    "onchain/plutarch/src/Midgard/Probe.hs",
    "module Midgard.Probe where\n",
  );
  write("onchain/plutarch/app/Main.hs", "main :: IO ()\nmain = pure ()\n");
  write(
    "demo/midgard-core/src/generated-deployment-profiles.ts",
    GENERATED_PROFILES,
  );
  const record = (blueprintPath, overrides = {}) =>
    writeFileSync(
      buildRecordPath(blueprintPath),
      JSON.stringify({
        profile: { name: PROFILE_NAME },
        profileDigest: PROFILE_DIGEST,
        blueprintHash: blueprintHash(blueprintPath),
        sourceHash: blueprintSourceHash(root),
        ...overrides,
      }),
    );
  const named = write("build/named/plutus.json", '{"validators":[]}\n');
  return { root, write, record, named };
};

const quiet = () => {};

test("a fresh default blueprint lets the run start", (t) => {
  const { root, write, record } = withTree(t);
  record(write("onchain/plutarch/plutus.json", "{}\n"));
  assert.deepEqual(blueprintStampDecision({ root, env: {} }), {
    action: "run",
  });
});

test("a missing, unrecorded or stale default blueprint requires resolution, saying why", (t) => {
  const { root, write, record } = withTree(t);
  const decide = () => blueprintStampDecision({ root, env: {} });
  assert.equal(decide().action, "require");
  assert.match(decide().reason, /no blueprint at/u);
  write("onchain/plutarch/plutus.json", "{}\n");
  assert.equal(decide().action, "require");
  assert.match(decide().reason, /no build record/u);
  record(join(root, "onchain/plutarch/plutus.json"));
  write("onchain/plutarch/src/Midgard/Probe.hs", "changed\n");
  assert.equal(decide().action, "require");
  assert.match(decide().reason, /sources .* changed/u);
});

test("a named blueprint with a matching record runs, as the interactive emulator's does", (t) => {
  const { root, record, named } = withTree(t);
  record(named);
  const env = { MIDGARD_REAL_BLUEPRINT_PATH: named };
  assert.equal(blueprintStampDecision({ root, env }).action, "run");
});

test("a named blueprint that is mismatched or absent refuses via verifyBlueprintStamp", async (t) => {
  for (const [why, mismatch] of [
    ["has no build record", () => {}],
    [
      "was built from other sources",
      ({ record, named }) => record(named, { sourceHash: "0".repeat(64) }),
    ],
    [
      "was edited after its record",
      ({ record, named }) => {
        record(named);
        writeFileSync(named, '{"validators":[1]}\n');
      },
    ],
  ]) {
    const tree = withTree(t);
    mismatch(tree);
    const env = { MIDGARD_REAL_BLUEPRINT_PATH: tree.named };
    const decision = blueprintStampDecision({ root: tree.root, env });
    assert.equal(decision.action, "refuse", why);
    assert.match(decision.message, /MIDGARD_REAL_BLUEPRINT_PATH=/u, why);
    await assert.rejects(
      verifyBlueprintStamp({ root: tree.root, env, log: quiet }),
      /MIDGARD_REAL_BLUEPRINT_PATH=/u,
      why,
    );
  }
  const { root } = withTree(t);
  const absentEnv = { MIDGARD_REAL_BLUEPRINT_PATH: join(root, "absent.json") };
  assert.equal(
    blueprintStampDecision({ root, env: absentEnv }).action,
    "refuse",
  );
  await assert.rejects(
    verifyBlueprintStamp({ root, env: absentEnv, log: quiet }),
    /no blueprint at/u,
  );
});

test("real requireBlueprint adapter copies a matching fresh blueprint from a sibling checkout", async (t) => {
  const source = withTree(t);
  const expected = '{"validators":[{"title":"probe"}]}\n';
  source.record(source.write("onchain/plutarch/plutus.json", expected));

  const target = withTree(t);
  const logs = [];
  await verifyBlueprintStamp({
    root: target.root,
    env: {},
    requireOptions: { checkouts: [source.root] },
    log: (line) => logs.push(line),
  });
  assert.equal(
    blueprintStampDecision({ root: target.root, env: {} }).action,
    "run",
  );
  assert.equal(
    readFileSync(join(target.root, "onchain/plutarch/plutus.json"), "utf8"),
    expected,
  );
  assert.ok(
    logs.some((line) =>
      line.includes(`copied a fresh blueprint from ${source.root}`),
    ),
  );
});

test("real requireBlueprint adapter refuses with explicit deployment:build instructions when no matching checkout exists", async (t) => {
  const target = withTree(t);
  await assert.rejects(
    verifyBlueprintStamp({
      root: target.root,
      env: {},
      requireOptions: { checkouts: [] },
      log: quiet,
    }),
    new RegExp(`pnpm --dir demo deployment:build ${PROFILE_NAME}`, "u"),
  );
});

test("a lock left by a run that exited is broken, and a live holder is waited on until its deadline", async (t) => {
  const source = withTree(t);
  source.record(source.write("onchain/plutarch/plutus.json", '{"ok":true}\n'));

  const target = withTree(t);
  const lock = join(
    target.root,
    "onchain/plutarch/build/default-blueprint.lock",
  );
  const holdLock = (pid) => {
    rmSync(lock, { recursive: true, force: true });
    mkdirSync(lock, { recursive: true });
    writeFileSync(join(lock, "pid"), `${String(pid)}\n`);
  };
  const options = {
    root: target.root,
    reason: "missing",
    requireOptions: { checkouts: [source.root] },
    log: quiet,
    timeoutMs: 600,
  };
  holdLock(process.pid);
  await assert.rejects(
    ensureBlueprintReady(options),
    new RegExp(`build lock .* held by PID ${String(process.pid)}`, "u"),
  );
  holdLock(spawnSync(process.execPath, ["-e", ""]).pid);
  await ensureBlueprintReady(options);
  assert.equal(
    blueprintStampDecision({ root: target.root, env: {} }).action,
    "run",
  );
});

test("blueprint-stamp setup deduplicates per Vitest instance, revalidates on rerun/restart, and bypasses direct calls", async (t) => {
  const previous = process.env.MIDGARD_REAL_BLUEPRINT_PATH;
  t.after(() => {
    if (previous === undefined) delete process.env.MIDGARD_REAL_BLUEPRINT_PATH;
    else process.env.MIDGARD_REAL_BLUEPRINT_PATH = previous;
  });

  // Use a fresh copy of the real tree's source hash so repositoryRoot validates cleanly.
  const dir = mkdtempSync(join(tmpdir(), "midgard-stamp-once-"));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const named = join(dir, "plutus.json");
  writeFileSync(named, '{"validators":[]}\n');
  writeFileSync(
    buildRecordPath(named),
    JSON.stringify({
      profile: { name: PROFILE_NAME },
      blueprintHash: blueprintHash(named),
      sourceHash: blueprintSourceHash(),
    }),
  );

  process.env.MIDGARD_REAL_BLUEPRINT_PATH = named;
  const rerunHandlers = [];
  const vitestRun1 = {};
  const projectA = {
    vitest: vitestRun1,
    onTestsRerun(handler) {
      rerunHandlers.push(handler);
    },
  };
  const projectB = {
    vitest: vitestRun1,
    onTestsRerun(handler) {
      rerunHandlers.push(handler);
    },
  };
  await setupBlueprintStamp(projectA);

  // Corrupt the named blueprint; a second project in the SAME Vitest run reuses the check.
  writeFileSync(named, '{"validators":[1]}\n');
  await setupBlueprintStamp(projectB);

  // Direct non-Vitest call (no project.vitest) bypasses memoization and catches corruption.
  await assert.rejects(setupBlueprintStamp(), /modified after its build/u);

  // A new Vitest instance (e.g. config restart) does NOT reuse vitestRun1's memoized result.
  await assert.rejects(
    setupBlueprintStamp({ vitest: {} }),
    /modified after its build/u,
  );

  // Watch-mode rerun callback directly re-validates without waiting for setup() to be re-invoked.
  assert.equal(rerunHandlers.length, 1);
  await assert.rejects(rerunHandlers[0](), /modified after its build/u);

  // A distinct blueprint path in the same Vitest run is NOT deduplicated against the first one.
  const other = join(dir, "other.json");
  process.env.MIDGARD_REAL_BLUEPRINT_PATH = other;
  await assert.rejects(setupBlueprintStamp(projectA), /no blueprint at/u);
});

test("emulatorProfileBlueprint setup deduplicates per Vitest instance and bypasses direct calls", async (t) => {
  const previous = process.env.MIDGARD_REQUIRE_PREBUILT_BLUEPRINTS;
  t.after(() => {
    if (previous === undefined)
      delete process.env.MIDGARD_REQUIRE_PREBUILT_BLUEPRINTS;
    else process.env.MIDGARD_REQUIRE_PREBUILT_BLUEPRINTS = previous;
  });

  process.env.MIDGARD_REQUIRE_PREBUILT_BLUEPRINTS = "1";
  const missingA = emulatorProfileBlueprint(
    PROFILE_NAME,
    "nonexistent-profile-dir-a",
  );
  const missingB = emulatorProfileBlueprint(
    PROFILE_NAME,
    "nonexistent-profile-dir-b",
  );
  const rerunHandlers = [];
  const vitestRun1 = {};
  const project = {
    vitest: vitestRun1,
    onTestsRerun(handler) {
      rerunHandlers.push(handler);
    },
  };

  // Same profile/directory in one Vitest run returns the identical in-process promise.
  const first = missingA.setup(project);
  const second = missingA.setup({ vitest: vitestRun1 });
  assert.equal(first, second);
  await assert.rejects(first, /nonexistent profile dir a/u);

  // Direct call (no project) never reuses the cached promise.
  const direct = missingA.setup();
  assert.notEqual(direct, first);
  await assert.rejects(direct, /nonexistent profile dir a/u);

  // A distinct directory validates separately rather than sharing missingA's promise.
  const other = missingB.setup(project);
  assert.notEqual(other, first);
  await assert.rejects(other, /nonexistent profile dir b/u);

  // A fresh Vitest instance (config restart) starts a fresh validation.
  const restarted = missingA.setup({ vitest: {} });
  assert.notEqual(restarted, first);
  await assert.rejects(restarted, /nonexistent profile dir a/u);

  // Watch-mode rerun callback re-runs validation immediately.
  assert.equal(rerunHandlers.length, 2);
  await assert.rejects(rerunHandlers[0](), /nonexistent profile dir a/u);
});
