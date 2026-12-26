// The shared fixture for the affected-channels tests: a scratch directory
// removed after the run, the CLI runner, and a miniature Git repository with
// one golden channel.
import { spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { after } from "node:test";
import assert from "node:assert/strict";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const script = join(here, "affected-channels.mjs");
export const realTable = join(here, "channels.json");
export const skillRoot = resolve(here, "..");
export const repositoryRoot = resolve(here, "../../../..");

export const scratch = mkdtempSync(join(tmpdir(), "affected-channels-test-"));
after(() => rmSync(scratch, { recursive: true, force: true }));

export const invoke = (args, cwd = scratch) => {
  // The ceiling keeps git from finding a repository above the scratch
  // directory, so "not a repository" stays true wherever tmpdir lives.
  const result = spawnSync(process.execPath, [script, ...args], {
    cwd,
    encoding: "utf8",
    env: { ...process.env, GIT_CEILING_DIRECTORIES: scratch },
  });
  return { code: result.status, out: result.stdout, err: result.stderr };
};

export const git = (root, ...args) => {
  const result = spawnSync(
    "git",
    [
      "-c",
      "user.name=fixture",
      "-c",
      "user.email=fixture@example.invalid",
      "-c",
      "commit.gpgsign=false",
      "-c",
      "core.hooksPath=/dev/null",
      ...args,
    ],
    { cwd: root, encoding: "utf8" },
  );
  assert.equal(result.status, 0, `git ${args.join(" ")}: ${result.stderr}`);
  return result.stdout;
};

export const write = (root, file, content) => {
  mkdirSync(dirname(join(root, file)), { recursive: true });
  writeFileSync(join(root, file), content);
};

// A miniature repository with one golden channel: a generator in a workspace
// package that emits a JSON fixture read by a downstream doc channel.
export const fixtureTable = {
  inputSets: { "@shared": ["demo/shared.mjs"] },
  channels: [
    {
      id: "x-golden",
      kind: "golden",
      summary: "fixture channel",
      generators: ["demo/pkg-a/scripts/generate-x.mjs"],
      packageScripts: [
        "demo/pkg-a:fixtures:x:sync",
        "demo/pkg-a:fixtures:x:check",
      ],
      producers: ["demo/pkg-a"],
      inputs: ["@shared"],
      outputs: ["demo/pkg-a/tests/fixtures/x.generated.json"],
      sync: { run: "pnpm --dir demo/pkg-a run fixtures:x:sync" },
      check: { run: "pnpm --dir demo/pkg-a run fixtures:x:check" },
      ci: {
        workflow: ".github/workflows/ci.yml",
        step: "Check x golden vectors",
      },
    },
    {
      id: "y-doc",
      kind: "doc",
      summary: "reads the x fixture",
      generators: ["demo/pkg-b/scripts/sync-y.mjs"],
      packageScripts: ["demo/pkg-b:docs:y:sync"],
      inputs: ["demo/pkg-a/tests/fixtures/x.generated.json"],
      outputs: ["docs/y.md"],
      sync: { run: "pnpm --dir demo/pkg-b run docs:y:sync" },
      check: { none: "no check mode" },
      ci: { none: "not in CI" },
    },
  ],
  ignored: [],
};

export const makeRepository = (
  name,
  { table = fixtureTable, init = true } = {},
) => {
  const root = join(scratch, name);
  write(
    root,
    "demo/pkg-a/package.json",
    JSON.stringify({
      name: "@x/a",
      scripts: {
        "fixtures:x:sync": "node scripts/generate-x.mjs",
        "fixtures:x:check": "node scripts/generate-x.mjs --check",
      },
    }),
  );
  write(root, "demo/pkg-a/src/index.ts", "export const x = 1;\n");
  write(
    root,
    "demo/pkg-a/scripts/generate-x.mjs",
    'const out = "demo/pkg-a/tests/fixtures/x.generated.json";\n',
  );
  write(root, "demo/pkg-a/tests/fixtures/x.generated.json", "{}\n");
  write(
    root,
    "demo/pkg-b/package.json",
    JSON.stringify({
      name: "@x/b",
      dependencies: { "@x/a": "workspace:*" },
      scripts: { "docs:y:sync": "node scripts/sync-y.mjs" },
    }),
  );
  write(root, "demo/pkg-b/scripts/sync-y.mjs", "// writes docs/y.md\n");
  write(root, "demo/shared.mjs", "export {};\n");
  write(root, "docs/y.md", "# y\n");
  write(root, "onchain/plutarch/src/Unrelated.hs", "module Unrelated where\n");
  write(root, "README.md", "# fixture\n");
  write(
    root,
    ".github/workflows/ci.yml",
    "name: CI\njobs:\n  a:\n    steps:\n      - name: Check x golden vectors\n        run: pnpm --dir demo/pkg-a run fixtures:x:check\n      - name: Other\n        run: echo\n",
  );
  write(root, "table.json", JSON.stringify(table, null, 2));
  if (init) {
    git(root, "init", "-q", "-b", "main");
    git(root, "add", "-A");
    git(root, "commit", "-q", "-m", "fixture");
  }
  return root;
};

export const withRoot = (root, ...args) => [
  "--root",
  root,
  "--table",
  join(root, "table.json"),
  ...args,
];
