import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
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
  rebuildBlueprint,
} from "../blueprint-stamp-setup.js";
import { emulatorProfileBlueprint } from "../interactive-emulator.js";

// A tree with everything the stamp reads, plus a second blueprint outside
// onchain/plutarch standing in for an explicitly named artifact.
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
  const record = (blueprintPath, overrides = {}) =>
    writeFileSync(
      buildRecordPath(blueprintPath),
      JSON.stringify({
        profile: { name: "preprod-emulator-testing" },
        blueprintHash: blueprintHash(blueprintPath),
        sourceHash: blueprintSourceHash(root),
        ...overrides,
      }),
    );
  const named = write("build/named/plutus.json", '{"validators":[]}\n');
  return { root, write, record, named };
};

test("a fresh default blueprint lets the run start", (t) => {
  const { root, write, record } = withTree(t);
  record(write("onchain/plutarch/plutus.json", "{}\n"));
  assert.deepEqual(blueprintStampDecision({ root, env: {} }), {
    action: "run",
  });
});

test("a missing, unrecorded or stale default blueprint is rebuilt, saying why", (t) => {
  const { root, write, record } = withTree(t);
  const decide = () => blueprintStampDecision({ root, env: {} });
  assert.equal(decide().action, "rebuild");
  assert.match(decide().reason, /no blueprint at/u);
  write("onchain/plutarch/plutus.json", "{}\n");
  assert.equal(decide().action, "rebuild");
  assert.match(decide().reason, /no build record/u);
  record(join(root, "onchain/plutarch/plutus.json"));
  write("onchain/plutarch/src/Midgard/Probe.hs", "changed\n");
  assert.equal(decide().action, "rebuild");
  assert.match(decide().reason, /sources .* changed/u);
});

test("a named blueprint with a matching record runs, as the interactive emulator's does", (t) => {
  const { root, record, named } = withTree(t);
  record(named);
  const env = { MIDGARD_REAL_BLUEPRINT_PATH: named };
  assert.equal(blueprintStampDecision({ root, env }).action, "run");
});

test("a named blueprint that is mismatched refuses instead of warning", (t) => {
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
  }
});

test("a named blueprint that does not exist refuses", (t) => {
  const { root } = withTree(t);
  const env = { MIDGARD_REAL_BLUEPRINT_PATH: join(root, "absent.json") };
  assert.equal(blueprintStampDecision({ root, env }).action, "refuse");
});

/** A stand-in for `deployment:build`: writes a fresh blueprint and record. */
const builder = ({ write, record }, { leaveStale = false } = {}) => {
  const calls = [];
  const deploymentBuild = async (root, profile) => {
    calls.push(profile);
    const blueprint = write("onchain/plutarch/plutus.json", '{"built":true}\n');
    record(blueprint);
    if (leaveStale) write("onchain/plutarch/plutus.json", '{"edited":true}\n');
    return { exitCode: 0, logPath: join(root, "build.log") };
  };
  return { calls, deploymentBuild };
};

/** An `ensure` that always builds, after `gate` (if any) resolves. */
const buildingEnsure =
  (deploymentBuild, gate = Promise.resolve()) =>
  async (root, { build }) => {
    await gate;
    const built = await build(deploymentBuild, root, "probe-profile", {});
    return { action: "built", profile: "probe-profile", ...built };
  };

const quiet = () => {};
const staleTree = (t) => {
  const tree = withTree(t);
  tree.record(tree.write("onchain/plutarch/plutus.json", "{}\n"));
  tree.write("onchain/plutarch/src/Midgard/Probe.hs", "changed\n");
  return tree;
};

test("concurrent runs against a stale blueprint build it once; the others wait and read it", async (t) => {
  const tree = staleTree(t);
  const { calls, deploymentBuild } = builder(tree);
  let release;
  const gate = new Promise((resolve) => (release = resolve));
  const ensure = buildingEnsure(deploymentBuild, gate);
  const options = {
    root: tree.root,
    reason: "stale",
    ensure,
    compiler: () => "midgard-export",
    log: quiet,
  };
  const runs = [rebuildBlueprint(options), rebuildBlueprint(options)];
  release();
  await Promise.all(runs);
  assert.deepEqual(calls, ["probe-profile"]);
  assert.equal(
    blueprintStampDecision({ root: tree.root, env: {} }).action,
    "run",
  );
});

test("a build without the pinned compiler is refused with the reason, and the next run can still build", async (t) => {
  const tree = staleTree(t);
  const { calls, deploymentBuild } = builder(tree);
  const options = {
    root: tree.root,
    reason: "the sources changed",
    ensure: buildingEnsure(deploymentBuild),
    log: quiet,
  };
  await assert.rejects(
    rebuildBlueprint({
      ...options,
      compiler: () => {
        throw new Error("nix: command not found");
      },
    }),
    /the sources changed\nIt cannot be rebuilt: the pinned compiler is unavailable \(nix: command not found\)/u,
  );
  assert.deepEqual(calls, []);
  await rebuildBlueprint({ ...options, compiler: () => "midgard-export" });
  assert.deepEqual(calls, ["probe-profile"]);
});

test("a blueprint copied from another checkout needs no compiler", async (t) => {
  const tree = staleTree(t);
  const { deploymentBuild } = builder(tree);
  await rebuildBlueprint({
    root: tree.root,
    reason: "stale",
    ensure: async (root) => {
      await deploymentBuild(root, "copied");
      return { action: "copied", from: "/other/checkout" };
    },
    compiler: () => {
      throw new Error("no compiler");
    },
    log: quiet,
  });
  assert.equal(
    blueprintStampDecision({ root: tree.root, env: {} }).action,
    "run",
  );
});

test("a rebuild that leaves the blueprint stale fails the run", async (t) => {
  const tree = staleTree(t);
  const { deploymentBuild } = builder(tree, { leaveStale: true });
  await assert.rejects(
    rebuildBlueprint({
      root: tree.root,
      reason: "stale",
      ensure: buildingEnsure(deploymentBuild),
      compiler: () => "midgard-export",
      log: quiet,
    }),
    /the rebuild left a stale blueprint/u,
  );
});

test("a lock left by a run that exited is broken, and a live holder is waited on until its deadline", async (t) => {
  const tree = staleTree(t);
  const lock = join(tree.root, "onchain/plutarch/build/default-blueprint.lock");
  const holdLock = (pid) => {
    rmSync(lock, { recursive: true, force: true });
    mkdirSync(lock, { recursive: true });
    writeFileSync(join(lock, "pid"), `${String(pid)}\n`);
  };
  const { calls, deploymentBuild } = builder(tree);
  const options = {
    root: tree.root,
    reason: "stale",
    ensure: buildingEnsure(deploymentBuild),
    compiler: () => "midgard-export",
    log: quiet,
    timeoutMs: 600,
  };
  holdLock(process.pid);
  await assert.rejects(
    rebuildBlueprint(options),
    new RegExp(`build lock .* held by PID ${String(process.pid)}`, "u"),
  );
  assert.deepEqual(calls, []);
  holdLock(spawnSync(process.execPath, ["-e", ""]).pid);
  await rebuildBlueprint(options);
  assert.deepEqual(calls, ["probe-profile"]);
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
      profile: { name: "preprod-emulator-testing" },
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
    "preprod-emulator-testing",
    "nonexistent-profile-dir-a",
  );
  const missingB = emulatorProfileBlueprint(
    "preprod-emulator-testing",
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
