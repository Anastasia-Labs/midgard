import assert from "node:assert/strict";
import { mkdirSync, mkdtempSync, readFileSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import test from "node:test";

import { globToRegExp } from "../preflight/derive.mjs";
import { buildRegistry } from "../preflight/registry.mjs";
import {
  currentInputs,
  INPUT_GLOBS,
  main,
  PIN_FILE,
  PINS,
  readPins,
  staleInputs,
} from "./nix-hashes.mjs";

const REPO = resolve(fileURLToPath(import.meta.url), "../../..");
const OLD = "sha256-WUkwaU7dSkmF6joQ/RDdgf6CI2OYOc1R+WLFEuHfV1I=";
const NEW = "sha256-i29sh2/9cQPntum5jO87ATYArQw/4jn0mGBWcVUGyXA=";
const GO = "demo/l1-node-transport/native";

const scene = () => {
  const root = mkdtempSync(resolve(tmpdir(), "nix-hashes-"));
  const put = (path, text) => {
    mkdirSync(dirname(resolve(root, path)), { recursive: true });
    writeFileSync(resolve(root, path), text);
  };
  put("demo/pnpm-lock.yaml", "lockfileVersion: '9.0'\n");
  put("demo/pnpm-workspace.yaml", "packages: ['*']\n");
  put("demo/flake.nix", "{ }\n");
  put("demo/flake.lock", "{}\n");
  put("demo/nix/workspace.nix", "{ }\n");
  put("demo/nix/pnpm-store-side-effect-times.mjs", "\n");
  put("demo/patches/left-pad@1.0.0.patch", "diff\n");
  put("demo/patches/README.md", "notes\n");
  put(`${GO}/go.mod`, "module transport\n");
  put(`${GO}/go.sum`, "\n");
  put(`${GO}/cmd/main.go`, 'package main\nimport "os"\n');
  put(`${GO}/README.md`, "notes\n");
  put("demo/toolchain.json", JSON.stringify({ node: "24.22.3", go: "1.26.5" }));
  put(
    "demo/package.json",
    JSON.stringify({ packageManager: "pnpm@11.18.0", scripts: { lint: "x" } }),
  );
  put(
    PIN_FILE,
    JSON.stringify(
      Object.fromEntries(
        Object.keys(PINS).map((name) => [
          name,
          { hash: OLD, inputs: currentInputs(root, name) },
        ]),
      ),
    ),
  );
  return { root, put };
};

const io = () => {
  const lines = { out: [], err: [] };
  return {
    lines,
    out: (line) => lines.out.push(line),
    err: (line) => lines.err.push(line),
  };
};

// Answers as Nix does for a fetch whose pinned hash is `OLD`.
const nix =
  ({ built, got }) =>
  (calls) =>
  (command, args) => {
    calls.push(args);
    if (args[0] === "eval") return { status: 0, stdout: "/nix/store/x-deps" };
    if (args[0] === "path-info") return { status: built ? 0 : 1, stdout: "" };
    return got === OLD
      ? { status: 0, stderr: "" }
      : {
          status: 1,
          stderr: `error: hash mismatch in fixed-output derivation '/nix/store/x.drv':\n         specified: ${OLD}\n            got:    ${got}\n`,
        };
  };

test("the committed hashes were taken from the committed tree", () => {
  assert.deepEqual(staleInputs(REPO), {});
});

test("each thing a fetch depends on makes its hash stale, by name", () => {
  for (const [stale, change] of [
    [
      { "pnpm-deps": ["demo/pnpm-lock.yaml"] },
      (put) => put("demo/pnpm-lock.yaml", "changed\n"),
    ],
    [
      { "pnpm-deps": ["demo/patches/added@2.0.0.patch"] },
      (put) => put("demo/patches/added@2.0.0.patch", "new\n"),
    ],
    [
      { "pnpm-deps": ["node"] },
      (put) =>
        put(
          "demo/toolchain.json",
          JSON.stringify({ node: "26.0.0", go: "1.26.5" }),
        ),
    ],
    [
      { "pnpm-deps": ["pnpm"] },
      (put) =>
        put("demo/package.json", JSON.stringify({ packageManager: "pnpm@12" })),
    ],
    [{ "go-modules": [`${GO}/go.sum`] }, (put) => put(`${GO}/go.sum`, "h1:\n")],
    // A new import changes what `go mod vendor` keeps, in any import form.
    [
      { "go-modules": ["go imports"] },
      (put) => put(`${GO}/cmd/main.go`, 'package main\nimport "x"\n'),
    ],
    [
      { "go-modules": ["go imports"] },
      (put) => put(`${GO}/cmd/main.go`, 'package main\nimport y "x"\n'),
    ],
    [
      { "go-modules": ["go imports"] },
      (put) =>
        put(
          `${GO}/frame_test.go`,
          'package main\nimport (\n\t"os"\n\tz "x"\n)\n',
        ),
    ],
    [
      { "go-modules": ["go"] },
      (put) =>
        put(
          "demo/toolchain.json",
          JSON.stringify({ node: "24.22.3", go: "1.27.0" }),
        ),
    ],
    [
      {
        "go-modules": ["demo/flake.lock"],
        "pnpm-deps": ["demo/flake.lock"],
      },
      (put) => put("demo/flake.lock", "{ }\n"),
    ],
  ]) {
    const { root, put } = scene();
    assert.deepEqual(staleInputs(root), {});
    change(put);
    assert.deepEqual(staleInputs(root), stale);
  }
});

test("a change no fetch depends on leaves every hash current", () => {
  const { root, put } = scene();
  put(
    "demo/package.json",
    JSON.stringify({ packageManager: "pnpm@11.18.0", scripts: { lint: "y" } }),
  );
  put(
    "demo/toolchain.json",
    JSON.stringify({ node: "24.22.3", go: "1.26.5", rust: "1.95.0" }),
  );
  put("demo/patches/README.md", "other notes\n");
  put(`${GO}/README.md`, "other notes\n");
  put(`${GO}/transport`, "a built binary\n");
  put(
    `${GO}/cmd/main.go`,
    'package main\nimport (\n\t"os"\n)\nfunc main() { os.Exit(0) }\n',
  );
  assert.deepEqual(staleInputs(root), {});
});

test("the check fails on a stale hash and says how to take it again", () => {
  const { root, put } = scene();
  assert.equal(main([], { root, ...io() }), 0);
  put("demo/pnpm-lock.yaml", "changed\n");
  const stale = io();
  assert.equal(main([], { root, ...stale }), 1);
  const message = stale.lines.err.join("\n");
  assert.match(
    message,
    /the pnpm-deps hash was taken before a change to demo\/pnpm-lock\.yaml\./u,
  );
  assert.doesNotMatch(message, /go-modules/u);
  assert.match(message, /nix-hashes\.mjs --write\n/u);
  assert.match(message, /nix-hashes\.mjs --write pnpm-deps --hash sha256-/u);
});

// An output built under the pinned hash satisfies a plain build with no
// fetch, which is how a stale hash builds locally and fails in CI.
test("--write rebuilds an output that is already built and records what Nix got", () => {
  const { root, put } = scene();
  put("demo/pnpm-lock.yaml", "changed\n");
  const calls = [];
  const written = io();
  assert.equal(
    main(["--write"], {
      root,
      run: nix({ built: true, got: NEW })(calls),
      ...written,
    }),
    0,
  );
  assert.deepEqual(calls.at(-1), [
    "build",
    "--no-link",
    ".#mg-node.pnpmDeps",
    "--rebuild",
  ]);
  assert.equal(calls.filter(([verb]) => verb === "build").length, 1);
  assert.equal(readPins(root)["pnpm-deps"].hash, NEW);
  assert.equal(readPins(root)["go-modules"].hash, OLD);
  assert.deepEqual(staleInputs(root), {});
  assert.deepEqual(written.lines.out, [
    `nix-hashes: pnpm-deps ${OLD} -> ${NEW}`,
  ]);
});

test("--write builds an output that is not built yet, and keeps a hash Nix accepts", () => {
  const { root, put } = scene();
  put(`${GO}/go.sum`, "h1:\n");
  const calls = [];
  const written = io();
  assert.equal(
    main(["--write"], {
      root,
      run: nix({ built: false, got: OLD })(calls),
      ...written,
    }),
    0,
  );
  assert.deepEqual(calls.at(-1), [
    "build",
    "--no-link",
    ".#midgard-l1-node-transport.goModules",
  ]);
  assert.equal(readPins(root)["go-modules"].hash, OLD);
  assert.deepEqual(staleInputs(root), {});
  assert.deepEqual(written.lines.out, [
    `nix-hashes: go-modules is unchanged (${OLD}); recorded the current inputs`,
  ]);
});

test("--write takes nothing when no hash is stale, and a named hash when asked", () => {
  const { root } = scene();
  const none = [];
  assert.equal(
    main(["--write"], {
      root,
      run: nix({ built: true, got: NEW })(none),
      ...io(),
    }),
    0,
  );
  assert.deepEqual(none, []);
  const named = [];
  assert.equal(
    main(["--write", "go-modules"], {
      root,
      run: nix({ built: true, got: NEW })(named),
      ...io(),
    }),
    0,
  );
  assert.equal(readPins(root)["go-modules"].hash, NEW);
  assert.equal(readPins(root)["pnpm-deps"].hash, OLD);
});

test("--write reports a Nix failure that is not a hash mismatch and writes nothing", () => {
  const { root, put } = scene();
  put("demo/pnpm-lock.yaml", "changed\n");
  const before = readFileSync(resolve(root, PIN_FILE), "utf8");
  const run = (command, args) =>
    args[0] === "build"
      ? { status: 1, stderr: "error: unable to download 'https://x'\n" }
      : { status: 0, stdout: "/nix/store/x-deps" };
  assert.throws(
    () => main(["--write"], { root, run, ...io() }),
    /could not fetch pnpm-deps:\nerror: unable to download/u,
  );
  assert.equal(readFileSync(resolve(root, PIN_FILE), "utf8"), before);
});

test("--write NAME --hash records a hash from CI without Nix, and refuses anything else", () => {
  const { root, put } = scene();
  put("demo/pnpm-lock.yaml", "changed\n");
  const run = () => assert.fail("nix must not run");
  assert.equal(
    main(["--write", "pnpm-deps", "--hash", NEW], { root, run, ...io() }),
    0,
  );
  assert.equal(readPins(root)["pnpm-deps"].hash, NEW);
  assert.deepEqual(staleInputs(root), {});
  for (const refused of [
    ["--write", "pnpm-deps", "--hash", "i29sh2"],
    ["--write", "--hash", NEW],
    ["--write", "pnpm-deps", "go-modules", "--hash", NEW],
    ["pnpm-deps", "--hash", NEW],
    ["--write", "pnpm-dep"],
    ["--wirte"],
  ]) {
    const refusal = io();
    assert.equal(
      main(refused, { root, run, ...refusal }),
      2,
      refused.join(" "),
    );
    assert.match(refusal.lines.err.join("\n"), /^usage: /u);
  }
});

test("the flake takes both hashes from the pin file, and every input exists", () => {
  const flake = readFileSync(resolve(REPO, "demo/flake.nix"), "utf8");
  assert.match(flake, /readFile \.\/nix\/fixed-output-hashes\.json/u);
  assert.doesNotMatch(flake, /sha256-[A-Za-z0-9+/]{43}=/u);
  for (const name of Object.keys(PINS))
    assert.ok(Object.keys(currentInputs(REPO, name)).length > 3, name);
  assert.ok(INPUT_GLOBS.includes("demo/patches/**"));
  assert.ok(INPUT_GLOBS.includes(`${GO}/**/*.go`));
});

// The gate lists its triggers itself so that it need not load this script.
test("the gate runs the check for every input of every hash, and for the pin file", () => {
  const { triggers } = buildRegistry(REPO).checks.find(
    ({ id }) => id === "nix-hashes",
  );
  const selects = (path) =>
    triggers.some((trigger) => globToRegExp(trigger).test(path));
  for (const name of Object.keys(PINS)) {
    const { files, trees, fields } = PINS[name];
    for (const path of [
      ...files,
      ...trees.map(({ directory }) => `${directory}/x.patch`),
      ...Object.values(fields).map(([path]) => path),
    ])
      assert.ok(selects(path), `${path} must select the check`);
  }
  assert.ok(selects(PIN_FILE));
  assert.ok(selects(`${GO}/mocknode/mocknode.go`));
});
