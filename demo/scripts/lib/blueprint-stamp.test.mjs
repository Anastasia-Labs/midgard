import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  mkdirSync,
  mkdtempSync,
  rmSync,
  unlinkSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

import {
  blueprintHash,
  blueprintSourceHash,
  buildRecordPath,
  checkBlueprintStamp,
} from "./blueprint-stamp.mjs";

const stampPath = resolve(
  dirname(fileURLToPath(import.meta.url)),
  "blueprint-stamp.mjs",
);

// A minimal tree with everything the stamp reads: the Plutarch project inputs,
// a blueprint, and a build record written the way `deployment-profiles.mjs
// build` writes it.
const withTree = (run) => {
  const root = mkdtempSync(join(tmpdir(), "midgard-blueprint-stamp-"));
  try {
    const write = (path, contents) => {
      mkdirSync(dirname(join(root, path)), { recursive: true });
      writeFileSync(join(root, path), contents);
    };
    write(
      "onchain/plutarch/midgard-plutarch.cabal",
      "name: midgard-plutarch\n",
    );
    write("onchain/plutarch/cabal.project", "packages: .\n");
    write("onchain/plutarch/blueprint-schema.json", '{"validators":[]}\n');
    write("onchain/plutarch/flake.lock", '{"nodes":{}}\n');
    write(
      "onchain/plutarch/src/Midgard/Probe.hs",
      "module Midgard.Probe where\n",
    );
    write("onchain/plutarch/app/Main.hs", "module Main where\n");
    write("onchain/plutarch/plutus.json", '{"validators":[]}\n');
    const blueprintPath = join(root, "onchain/plutarch/plutus.json");
    const writeRecord = (overrides = {}) =>
      writeFileSync(
        buildRecordPath(blueprintPath),
        JSON.stringify({
          profile: { name: "preprod-testing" },
          blueprintHash: blueprintHash(blueprintPath),
          sourceHash: blueprintSourceHash(root),
          ...overrides,
        }),
      );
    writeRecord();
    run({ root, blueprintPath, write, writeRecord });
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
};

test("a blueprint built from the current sources is fresh", () => {
  withTree(({ root }) => {
    assert.equal(checkBlueprintStamp({ root }).status, "fresh");
  });
});

test("any change to a compiler input makes the blueprint stale", () => {
  for (const path of [
    "onchain/plutarch/src/Midgard/Probe.hs",
    "onchain/plutarch/app/Main.hs",
    "onchain/plutarch/midgard-plutarch.cabal",
    "onchain/plutarch/cabal.project",
    "onchain/plutarch/blueprint-schema.json",
    "onchain/plutarch/src/Midgard/Added.hs",
    "onchain/plutarch/flake.lock",
  ]) {
    withTree(({ root, write }) => {
      write(path, "changed\n");
      const verdict = checkBlueprintStamp({ root });
      assert.equal(verdict.status, "stale", path);
      assert.match(verdict.detail, /sources .* changed/u);
      assert.equal(
        verdict.fix,
        "pnpm --dir demo deployment:build preprod-testing",
      );
    });
  }
});

test("a change outside the compiler inputs leaves it fresh", () => {
  withTree(({ root, write }) => {
    write("onchain/plutarch/tests/Test.hs", "module Main where\n");
    write("onchain/plutarch/dist-newstyle/cache", "cache\n");
    write("onchain/plutarch/build/interactive/plutus.json", "{}\n");
    assert.equal(checkBlueprintStamp({ root }).status, "fresh");
  });
});

test("a blueprint edited after its record, or an unstamped record, is stale", () => {
  withTree(({ root, write }) => {
    write("onchain/plutarch/plutus.json", '{"validators":[{}]}\n');
    assert.match(checkBlueprintStamp({ root }).detail, /modified after/u);
  });
  withTree(({ root, writeRecord }) => {
    writeRecord({ sourceHash: undefined });
    const verdict = checkBlueprintStamp({ root });
    assert.equal(verdict.status, "stale");
    assert.match(verdict.detail, /predates source stamping/u);
  });
});

test("no record, or no blueprint, is missing; only the latter is absent", () => {
  withTree(({ root, blueprintPath }) => {
    unlinkSync(buildRecordPath(blueprintPath));
    const verdict = checkBlueprintStamp({ root });
    assert.equal(verdict.status, "missing");
    assert.equal(verdict.blueprintAbsent, undefined);
    unlinkSync(blueprintPath);
    assert.equal(checkBlueprintStamp({ root }).blueprintAbsent, true);
  });
});

test("an unreadable record cannot be judged rather than passing", () => {
  withTree(({ root, blueprintPath }) => {
    writeFileSync(buildRecordPath(blueprintPath), "not json");
    assert.equal(checkBlueprintStamp({ root }).status, "unknown");
  });
});

test("the CLI exits 1 on a stale blueprint and names the rebuild command", () => {
  withTree(({ blueprintPath, write }) => {
    write("onchain/plutarch/src/Midgard/Probe.hs", "changed\n");
    // The CLI judges against its own repository's sources, so point it
    // at a blueprint whose record cannot match them.
    const result = spawnSync(process.execPath, [stampPath, blueprintPath], {
      encoding: "utf8",
    });
    assert.equal(result.status, 1);
    assert.match(result.stderr, /blueprint stale/u);
    assert.match(
      result.stderr,
      /Rebuild it: pnpm --dir demo deployment:build/u,
    );
  });
});
