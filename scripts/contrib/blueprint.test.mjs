import assert from "node:assert/strict";
import {
  mkdirSync,
  mkdtempSync,
  rmSync,
  utimesSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { test } from "node:test";

import {
  blueprintHash,
  blueprintSourceHash,
  buildRecordPath,
} from "../../demo/scripts/lib/blueprint-stamp.mjs";
import {
  blueprintReadiness,
  ensureBlueprint,
  syncCandidates,
} from "./blueprint.mjs";

const digests = {
  "preprod-testing": "a".repeat(64),
  "local-devnet-testing": "b".repeat(64),
};

// A checkout with everything the stamp and the profile selection read.
const checkout = (t, { validator = "validator probe { }\n" } = {}) => {
  const root = mkdtempSync(join(tmpdir(), "midgard-ensure-blueprint-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  const write = (path, contents) => {
    mkdirSync(dirname(join(root, path)), { recursive: true });
    writeFileSync(join(root, path), contents);
  };
  write("onchain/plutarch/midgard-plutarch.cabal", "name: midgard-plutarch\n");
  write("onchain/plutarch/cabal.project", "packages: .\n");
  write("onchain/plutarch/blueprint-schema.json", "{}\n");
  write("onchain/plutarch/src/Midgard/Probe.hs", validator);
  write("onchain/plutarch/app/Main.hs", "module Main where\n");
  write("onchain/plutarch/flake.lock", "{}\n");
  write(
    "demo/midgard-core/src/generated-deployment-profiles.ts",
    `export const DEPLOYMENT_PROFILE_DIGESTS = {\n` +
      Object.entries(digests)
        .map(([name, digest]) => `  "${name}": "${digest}",\n`)
        .join("") +
      `} as const;\n` +
      `export const SELECTED_DEPLOYMENT_PROFILE = DEPLOYMENT_PROFILES["preprod-testing"];\n`,
  );
  return root;
};

// What `deployment-profiles.mjs build` leaves: a blueprint and its record.
const build = (root, profile = "preprod-testing", contents = "{}\n") => {
  const blueprint = join(root, "onchain/plutarch/plutus.json");
  writeFileSync(blueprint, contents);
  writeFileSync(
    buildRecordPath(blueprint),
    JSON.stringify({
      profile: { name: profile },
      profileDigest: digests[profile],
      blueprintHash: blueprintHash(blueprint),
      sourceHash: blueprintSourceHash(root),
    }),
  );
  return blueprint;
};

const refuseBuild = () => {
  throw new Error("must not build");
};

test("a ready blueprint is left alone", async (t) => {
  const here = checkout(t);
  build(here);
  const result = await ensureBlueprint(here, {
    checkouts: [],
    sync: () => assert.fail("must not copy"),
    build: refuseBuild,
  });
  assert.deepEqual(result, { action: "none" });
});

test("a blueprint for another profile is not ready, though its stamp is fresh", (t) => {
  const here = checkout(t);
  build(here, "local-devnet-testing");
  const readiness = blueprintReadiness(here);
  assert.equal(readiness.ready, false);
  assert.match(readiness.reason, /local-devnet-testing/u);
});

test("a stale blueprint is copied from a checkout whose build matches this tree", async (t) => {
  const here = checkout(t);
  const source = checkout(t);
  build(source);
  const result = await ensureBlueprint(here, {
    checkouts: [source],
    build: refuseBuild,
  });
  assert.equal(result.action, "copied");
  assert.equal(result.from, source);
  assert.equal(blueprintReadiness(here).ready, true);
});

test("candidates exclude other sources and profiles; the main checkout comes first", (t) => {
  const here = checkout(t);
  const main = checkout(t);
  const older = checkout(t);
  const newer = checkout(t);
  const otherSources = checkout(t, { validator: "validator other { }\n" });
  const otherProfile = checkout(t);
  build(main);
  utimesSync(buildRecordPath(build(older)), 1, 1);
  build(newer);
  build(otherSources);
  build(otherProfile, "local-devnet-testing");
  assert.deepEqual(
    syncCandidates(here, [
      main,
      here,
      otherSources,
      older,
      otherProfile,
      newer,
    ]),
    [main, newer, older],
  );
});

test("when no copy is accepted it builds, and reports the refused copy", async (t) => {
  const here = checkout(t);
  const tampered = checkout(t);
  writeFileSync(build(tampered), '{"edited":"after its record"}\n');
  const result = await ensureBlueprint(here, {
    checkouts: [tampered],
    build: async (root, profile) => {
      assert.equal(profile, "preprod-testing");
      build(root);
      return { exitCode: 0, logPath: "/dev/null" };
    },
  });
  assert.equal(result.action, "built");
  assert.equal(result.refused.length, 1);
  assert.match(result.refused[0].detail, /modified after its build record/u);
  assert.equal(blueprintReadiness(here).ready, true);
});

test("a build that fails, or leaves the blueprint unready, is an error", async (t) => {
  for (const outcome of [
    async () => ({ exitCode: 1, logPath: "/tmp/log" }),
    async (root) => {
      build(root, "local-devnet-testing");
      return { exitCode: 0, logPath: "/tmp/log" };
    },
  ]) {
    const here = checkout(t);
    await assert.rejects(
      ensureBlueprint(here, { checkouts: [], build: outcome }),
      /deployment:build preprod-testing did not leave a ready blueprint/u,
    );
  }
});
