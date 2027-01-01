import assert from "node:assert/strict";
import {
  readFileSync,
  writeFileSync,
  utimesSync,
  mkdirSync,
  cpSync,
  renameSync,
  rmSync,
} from "node:fs";
import { resolve } from "node:path";
import test from "node:test";

import { checkBuild } from "./build.mjs";
import { probePackageDist } from "../preflight/probes.mjs";
import { tracedBuild, unstampedFix } from "./build-inputs.mjs";
import {
  atomicJson,
  filesUnder,
  inputIdentity,
  outputIdentity,
} from "./files.mjs";
import { enrollBuilds } from "./enroll-builds.mjs";
import { fixture, stampBuild } from "./fixture.test-support.mjs";
import { nativeInputs } from "./native.mjs";

const stamp = (root, options) => stampBuild(root, "example", options);
const verdict = (root, options) => checkBuild(root, "example", options);
const editPackage = (root, name, edit) => {
  const path = resolve(root, `demo/${name}/package.json`);
  const pkg = JSON.parse(readFileSync(path));
  edit(pkg);
  writeFileSync(path, JSON.stringify(pkg));
};
const put = (root, path, text) => {
  mkdirSync(resolve(root, path, ".."), { recursive: true });
  writeFileSync(resolve(root, path), text);
};
const TASK = {
  build: { steps: [{ command: ["tsup", "src/index.ts"] }], outputs: ["dist"] },
};
// A second workspace package with its own dist, which example depends on.
const dependency = (root) => {
  put(
    root,
    "demo/dependency/package.json",
    JSON.stringify({ name: "dependency", midgardTasks: TASK }),
  );
  put(root, "demo/dependency/src/index.ts", "export const y = 1;");
  put(root, "demo/dependency/src/unread.ts", "export const z = 1;");
  put(root, "demo/dependency/dist/index.js", "export const y = 1;");
  editPackage(root, "example", (pkg) => {
    pkg.dependencies = { dependency: "workspace:*" };
  });
  stampBuild(root, "dependency");
};

test("repository receipts ignore generated site and spec outputs while binding new source inputs", (t) => {
  const root = fixture(t);
  writeFileSync(
    resolve(root, ".gitignore"),
    "technical-spec/*.pdf\ndocs-site/.source/\n",
  );
  const before = inputIdentity(root, "@repository").sha256;
  mkdirSync(resolve(root, "technical-spec"));
  writeFileSync(resolve(root, "technical-spec/midgard.pdf"), "compiled spec");
  mkdirSync(resolve(root, "docs-site/.source"), { recursive: true });
  writeFileSync(
    resolve(root, "docs-site/.source/generated.ts"),
    "compiled site",
  );
  assert.equal(inputIdentity(root, "@repository").sha256, before);
  mkdirSync(resolve(root, "scripts"));
  writeFileSync(resolve(root, "scripts/new-source.mjs"), "export const x=1;");
  assert.notEqual(inputIdentity(root, "@repository").sha256, before);
});

test("dist freshness ignores timestamps and binds actual emitted bytes", (t) => {
  const root = fixture(t);
  assert.equal(checkBuild(root, "example").status, "missing");
  stamp(root);
  assert.equal(checkBuild(root, "example").status, "fresh");
  const source = resolve(root, "demo/example/src/index.ts");
  writeFileSync(source, "export const x = 2;");
  utimesSync(source, 1, 1);
  assert.match(
    checkBuild(root, "example").reason,
    /build inputs changed \(demo\/example\/src\/index\.ts\)/u,
  );
  stamp(root);
  writeFileSync(
    resolve(root, "demo/example/dist/index.js"),
    "foreign compiled artifact",
  );
  assert.match(checkBuild(root, "example").reason, /contents changed/u);
});

test("source directories named like outputs remain bound while owned outputs are excluded", (t) => {
  const root = fixture(t);
  for (const name of [
    "build",
    "target",
    "dist",
    "coverage",
    "logs",
    ".tmp",
    ".next",
    "deploymentInfo",
  ]) {
    const source = resolve(root, `demo/example/src/${name}/action.ts`);
    mkdirSync(resolve(source, ".."), { recursive: true });
    writeFileSync(source, "export const x=1;");
    stamp(root);
    const before = inputIdentity(root, "@repository").sha256;
    writeFileSync(source, "export const x=2;");
    assert.equal(checkBuild(root, "example").status, "stale", name);
    assert.notEqual(inputIdentity(root, "@repository").sha256, before, name);
    assert.ok(filesUnder(resolve(root, "demo/example/src")).includes(source));
  }
  mkdirSync(resolve(root, "demo/example/native/target"), { recursive: true });
  writeFileSync(resolve(root, "demo/example/native/Cargo.toml"), "[package]");
  writeFileSync(resolve(root, "demo/example/native/target/generated"), "one");
  mkdirSync(resolve(root, "onchain/plutarch/build"), { recursive: true });
  writeFileSync(resolve(root, "onchain/plutarch/cabal.project"), "packages: .");
  writeFileSync(resolve(root, "onchain/plutarch/build/generated"), "one");
  stamp(root);
  const before = inputIdentity(root, "@repository").sha256;
  for (const path of [
    "demo/example/dist/index.js",
    "demo/example/native/target/generated",
    "onchain/plutarch/build/generated",
  ]) {
    writeFileSync(resolve(root, path), "two");
  }
  assert.equal(inputIdentity(root, "@repository").sha256, before);
  // Emitted bytes are checked independently even though they are not source.
  assert.match(checkBuild(root, "example").reason, /contents changed/u);
});

test("a dist goes stale for what can change it, and for nothing else", (t) => {
  const root = fixture(t);
  dependency(root);
  put(root, "demo/example/tsconfig.json", "{}");
  put(root, "demo/example/tests/ambient.d.ts", "declare const a: 1;");
  put(root, "config/banner.txt", "banner");
  stamp(root, {
    // What the trace of its build would list: a dependency's source that the
    // declaration build read, and a file its config read.
    reads: ["demo/dependency/src/index.ts", "config/banner.txt"],
  });
  assert.equal(verdict(root).status, "fresh");
  for (const path of [
    "demo/example/tests/index.test.ts",
    "demo/example/README.md",
    "demo/dependency/tests/index.test.ts",
    "demo/dependency/src/unread.ts",
    "scripts/contrib/tool.mjs",
    ".github/workflows/ci.yml",
    "onchain/plutarch/src/Validator.hs",
    "onchain/plutarch/plutus.json",
  ]) {
    put(root, path, "edited");
    // The dependency has its own verdict; only example's inputs matter here.
    stampBuild(root, "dependency");
    assert.equal(verdict(root).status, "fresh", path);
  }
  for (const path of [
    "demo/example/src/index.ts",
    "demo/example/src/added.ts",
    "demo/example/tests/added.d.ts",
    "demo/example/package.json",
    "demo/example/tsconfig.json",
    "demo/example/tsconfig.build.json",
    "demo/example/tsup.config.ts",
    "demo/tsup.config.ts",
    "demo/pnpm-lock.yaml",
    "demo/node_modules/.pnpm/lock.yaml",
    "demo/dependency/package.json",
    "demo/dependency/src/index.ts",
    "demo/dependency/src/added.ts",
    "config/banner.txt",
  ]) {
    const absolute = resolve(root, path);
    let original;
    try {
      original = readFileSync(absolute, "utf8");
    } catch {
      // Added by this case.
    }
    put(root, path, `${original ?? "{}"} `);
    stampBuild(root, "dependency");
    assert.match(verdict(root).reason, /build inputs changed/u, path);
    assert.ok(verdict(root).reason.includes(path), path);
    if (original === undefined) rmSync(absolute);
    else writeFileSync(absolute, original);
    stampBuild(root, "dependency");
    assert.equal(verdict(root).status, "fresh", path);
  }
});

test("a dependency's dist must be fresh, but its new bytes alone rebuild nothing", (t) => {
  const root = fixture(t);
  dependency(root);
  stamp(root);
  writeFileSync(
    resolve(root, "demo/dependency/dist/index.js"),
    "export const y = 2;",
  );
  assert.match(verdict(root).reason, /dependency dependency is stale/u);
  stampBuild(root, "dependency");
  assert.equal(verdict(root).status, "fresh");
  // A build that did read that dist is bound to the file it read.
  stamp(root, { reads: ["demo/dependency/dist/index.js"] });
  writeFileSync(
    resolve(root, "demo/dependency/dist/index.js"),
    "export const y = 3;",
  );
  stampBuild(root, "dependency");
  assert.match(verdict(root).reason, /demo\/dependency\/dist\/index\.js/u);
});

test("the sources of a package the bundler inlined are bound like the package's own", (t) => {
  const root = fixture(t);
  dependency(root);
  put(root, "demo/dependency/tsconfig.json", "{}");
  const inlined = { inlined: ["demo/dependency"] };
  for (const path of [
    "demo/dependency/src/unread.ts",
    "demo/dependency/tsconfig.json",
  ]) {
    stamp(root, inlined);
    put(root, path, "edited");
    stampBuild(root, "dependency");
    assert.match(verdict(root).reason, /build inputs changed/u, path);
  }
});

test("copying an identical dist from another checkout is refused", (t) => {
  const first = fixture(t);
  const second = fixture(t);
  stamp(first);
  cpSync(
    resolve(first, "demo/example/dist"),
    resolve(second, "demo/example/dist"),
    { recursive: true },
  );
  assert.match(checkBuild(second, "example").reason, /another.*checkout/u);
});

test("native outputs have separate ownership from compiled JavaScript", (t) => {
  const root = fixture(t);
  const directory = "demo/l1-node-transport/dist";
  renameSync(
    resolve(root, "demo/example"),
    resolve(root, "demo/l1-node-transport"),
  );
  atomicJson(resolve(root, "demo/l1-node-transport/package.json"), {
    name: "@al-ft/l1-node-transport",
  });
  const before = outputIdentity(root, directory).sha256;
  mkdirSync(resolve(root, directory, "native"));
  writeFileSync(
    resolve(root, directory, "native/midgard-l1-node-transport"),
    "Go binary",
  );
  assert.equal(
    outputIdentity(root, directory).sha256,
    before,
    "adding the separately guarded Go binary must not invalidate TypeScript",
  );
  writeFileSync(
    resolve(root, directory, "native/unowned.js"),
    "another output",
  );
  assert.notEqual(
    outputIdentity(root, directory).sha256,
    before,
    "unowned siblings in the native directory remain compiled outputs",
  );
  const withSibling = outputIdentity(root, directory).sha256;
  writeFileSync(resolve(root, directory, "index.js"), "tampered JavaScript");
  assert.notEqual(outputIdentity(root, directory).sha256, withSibling);
  renameSync(
    resolve(root, "demo/l1-node-transport"),
    resolve(root, "demo/example"),
  );
  atomicJson(resolve(root, "demo/example/package.json"), { name: "example" });
  const ordinary = outputIdentity(root, "demo/example/dist").sha256;
  writeFileSync(
    resolve(root, "demo/example/dist/native/midgard-l1-node-transport"),
    "changed",
  );
  assert.notEqual(
    outputIdentity(root, "demo/example/dist").sha256,
    ordinary,
    "a native directory in another package remains a compiled output",
  );
});

test("a native binary is bound to its own sources and recipe", (t) => {
  const root = fixture(t);
  renameSync(
    resolve(root, "demo/example"),
    resolve(root, "demo/midgard-mpf-native"),
  );
  editPackage(root, "midgard-mpf-native", (pkg) => {
    pkg.name = "@al-ft/midgard-mpf-native";
    pkg.scripts["native:build:contrib-raw"] = "cargo build";
  });
  put(root, "demo/midgard-mpf-native/native/Cargo.toml", "[package]");
  const digest = () => nativeInputs(root, "@al-ft/midgard-mpf-native").sha256;
  const before = digest();
  put(root, "demo/midgard-mpf-native/src/index.ts", "edited");
  put(root, "demo/midgard-mpf-native/native/target/release/x", "compiled");
  editPackage(root, "midgard-mpf-native", (pkg) => {
    pkg.exports = {};
  });
  assert.equal(digest(), before);
  put(root, "demo/midgard-mpf-native/native/src/main.rs", "fn main() {}");
  const added = digest();
  assert.notEqual(added, before);
  editPackage(root, "midgard-mpf-native", (pkg) => {
    pkg.scripts["native:build:contrib-raw"] = "cargo build --release";
  });
  assert.notEqual(digest(), added);
});

test("build enrollment is idempotent and refuses unknown wrappers", (t) => {
  const root = fixture(t);
  assert.throws(() => enrollBuilds(root), /unguarded/u);
  assert.equal(enrollBuilds(root, { write: true }).length, 1);
  assert.deepEqual(enrollBuilds(root), []);
});

test("an unstamped dist is never fresh, and says why", (t) => {
  const root = fixture(t);
  // A build that did something no stamp can bind leaves its reasons and the
  // fix where the stamp would be; doctor and preflight show both.
  atomicJson(resolve(root, "demo/example/dist/.contrib-build-v1.json"), {
    schema: "midgard-contrib-build/v2",
    root,
    package: "example",
    unstamped: [
      "TypeScript loaded /x/node_modules/@types/y; types above checkout: /x/node_modules/@types",
    ],
    fix: "move /x/node_modules/@types aside",
  });
  assert.deepEqual(checkBuild(root, "example"), {
    status: "missing",
    reason:
      "example: dist left unstamped: TypeScript loaded /x/node_modules/@types/y; types above checkout: /x/node_modules/@types",
    fix: "move /x/node_modules/@types aside",
  });
  // The advice never replaces the rebuild.
  assert.equal(
    probePackageDist({ root, directory: "demo/example", name: "example" }).fix,
    "move /x/node_modules/@types aside, then pnpm --dir demo --filter example run build",
  );
});

const CLI = "demo/node_modules/tsup/dist/cli-default.js";
// The trace of one tsup run over the example's source.
const trace = (root) => {
  put(root, CLI, "");
  const cli = resolve(root, CLI);
  return [
    ["process", cli, 7],
    ["load", cli, 7],
    ["esbuild", "1", 7],
    ["bundle", resolve(root, "demo/example/src/index.ts"), 7],
  ];
};

test("the variables a build's code names are bound; code that names none it reads is never stamped", (t) => {
  const root = fixture(t);
  put(
    root,
    "config/env.mjs",
    "export const define = { A: process.env.FROM_HELPER };",
  );
  put(
    root,
    "demo/example/tsup.config.ts",
    'import "../../config/env.mjs"; export default { x: process.env["FROM_CONFIG"] };',
  );
  editPackage(root, "example", (pkg) => {
    pkg.midgardTasks.build.steps[0].appendEnvironment = { NODE_OPTIONS: " -x" };
  });
  const records = [
    ...trace(root),
    ["load", resolve(root, "demo/example/tsup.config.ts"), 7],
    ["load", resolve(root, "config/env.mjs"), 7],
  ];
  const { variables, reasons, ...traced } = tracedBuild(
    root,
    "example",
    records,
  );
  assert.deepEqual(reasons, []);
  assert.deepEqual([...variables].sort(), [
    "FROM_CONFIG",
    "FROM_HELPER",
    "NODE_OPTIONS",
  ]);
  const env = { FROM_CONFIG: "one", NODE_OPTIONS: "" };
  stamp(root, { ...traced, variables, env });
  assert.equal(verdict(root, { env }).status, "fresh");
  assert.equal(verdict(root, { env: { ...env, OTHER: "x" } }).status, "fresh");
  for (const changed of [
    { FROM_CONFIG: "two" },
    { FROM_CONFIG: undefined },
    { FROM_HELPER: "set" },
  ])
    assert.match(
      verdict(root, { env: { ...env, ...changed } }).reason,
      /build environment changed/u,
      JSON.stringify(changed),
    );
  for (const code of [
    "export default { env: { ...process.env } };",
    "export default process.env[name];",
    "const { env } = process;",
    "import { env } from 'node:process';",
  ]) {
    put(root, "config/env.mjs", code);
    assert.match(
      tracedBuild(root, "example", records).reasons.join(),
      /config\/env\.mjs reads the environment without naming the variable/u,
      code,
    );
  }
});

test("a recipe step that leaves nothing in the trace is never stamped", (t) => {
  const root = fixture(t);
  const records = trace(root);
  assert.deepEqual(tracedBuild(root, "example", records).reasons, []);
  for (const [step, reason] of [
    [["pnpm", "run", "gen"], /runs pnpm, which the trace cannot check/u],
    [["vite", "build"], /runs vite, which the trace cannot check/u],
    [["node", "--env-file=.env", "gen.mjs"], /runs node on --env-file=\.env/u],
    [["node", "--import=./hook.mjs", "gen.mjs"], /runs node on --import/u],
    [["node", "gen.ts"], /runs node on gen\.ts/u],
    [["tsup", "--publicDir", "assets"], /copies a public directory/u],
  ]) {
    editPackage(root, "example", (pkg) => {
      pkg.midgardTasks.build.steps = [{ command: step }];
    });
    assert.match(
      tracedBuild(root, "example", records).reasons.join(),
      reason,
      step.join(" "),
    );
  }
});

test("a trace names what the build read, or why no stamp can bind it", (t) => {
  const root = fixture(t);
  dependency(root);
  const at = (path) => resolve(root, path);
  const store = at("demo/node_modules/.pnpm/tool@1/node_modules/tool/index.js");
  put(root, "demo/node_modules/.pnpm/tool@1/node_modules/tool/index.js", "");
  put(root, "demo/example/coverage/data.json", "{}");
  put(root, "config/made.js", "");
  const tsup = trace(root);
  const traced = (records, prefix = tsup) =>
    tracedBuild(root, "example", [...prefix, ...records]);
  const reasons = (...args) => traced(...args).reasons.join();
  // Repository files are named, wherever they are. Installed packages, the
  // package's own outputs and what the build wrote first are not.
  assert.deepEqual(
    traced([
      ["read", at("demo/example/package.json"), 7],
      ["read", at("demo/example/dist/index.js"), 7],
      ["read", store, 7],
      ["service", store, 7],
      ["write", at("demo/example/tsup.config.bundled_1.mjs"), 7],
      ["load", at("demo/example/tsup.config.bundled_1.mjs"), 7],
      ["virtual", "tsup:shims", 7],
      ["read", at("demo/example/coverage/data.json"), 7],
      ["bundle", at("demo/dependency/src/index.ts"), 7],
      ["read", at("config/made.js"), 7],
      ["write", at("config/made.js"), 7],
    ]),
    {
      reads: [
        "config/made.js",
        "demo/dependency/src/index.ts",
        "demo/example/coverage/data.json",
        "demo/example/package.json",
        "demo/example/src/index.ts",
      ],
      inlined: ["demo/dependency"],
      variables: new Set(),
      reasons: [],
    },
  );
  assert.deepEqual(
    traced([
      ["write", at("config/made.js"), 7],
      ["read", at("config/made.js"), 7],
    ]).reads,
    ["demo/example/src/index.ts"],
  );
  assert.match(
    reasons([["read", process.execPath, 7]]),
    /which is outside the checkout and its installed packages/u,
  );
  assert.match(
    reasons([["read", at("demo/example/gone.ts"), 7]]),
    /which no longer exists/u,
  );
  assert.match(
    reasons([["untraced", "child process spawn cat /etc/hostname", 7]]),
    /build ran child process spawn cat \/etc\/hostname, which the trace cannot follow/u,
  );
  assert.match(
    reasons([["service", at("demo/dependency/src/index.ts"), 7]]),
    /esbuild binary .* which is not installed/u,
  );
  // Every tsup command of the recipe is a traced process, each one reports
  // what esbuild bundled, and the module hooks saw each process.
  assert.match(
    reasons([], []),
    /build recipe runs tsup 1 time\(s\), but the trace saw 0/u,
  );
  assert.match(
    reasons([], tsup.slice(0, 3)),
    /tsup process 7 reported no esbuild metafile/u,
  );
  assert.match(
    reasons([], [tsup[0], tsup[2], tsup[3]]),
    /process 7 reported no module loads, so the module hooks did not trace it/u,
  );
  editPackage(root, "example", (pkg) => {
    pkg.midgardTasks.build.steps.push({
      command: ["node", "scripts/digest.mjs"],
    });
  });
  put(root, "demo/example/scripts/digest.mjs", "");
  assert.match(
    reasons([]),
    /build recipe runs demo\/example\/scripts\/digest\.mjs, but the trace saw no such process/u,
  );
  assert.equal(
    reasons([
      ["process", at("demo/example/scripts/digest.mjs"), 8],
      ["load", at("demo/example/scripts/digest.mjs"), 8],
    ]),
    "",
  );
  // Every declared output directory is the build's own, not only dist: a
  // later step may read what an earlier one wrote to vendor/.
  editPackage(root, "example", (pkg) => {
    pkg.midgardTasks.build.outputs = ["dist", "vendor"];
  });
  put(root, "demo/example/vendor/index.js", "");
  assert.ok(
    !traced([["read", at("demo/example/vendor/index.js"), 7]]).reads.includes(
      "demo/example/vendor/index.js",
    ),
  );
});

test("a node_modules above the checkout is named, never deleted", (t) => {
  const parent = fixture(t);
  const root = resolve(parent, "checkout");
  mkdirSync(root);
  for (const entry of ["demo", ".git"])
    renameSync(resolve(parent, entry), resolve(root, entry));
  const types = resolve(parent, "node_modules/@types/stray/index.d.ts");
  mkdirSync(resolve(types, ".."), { recursive: true });
  writeFileSync(types, "");
  const cli = resolve(root, "demo/node_modules/tsup/dist/cli-default.js");
  mkdirSync(resolve(cli, ".."), { recursive: true });
  writeFileSync(cli, "");
  const reasons = tracedBuild(root, "example", [
    ["process", cli, 7],
    ["load", cli, 7],
    ["bundle", resolve(root, "demo/example/src/index.ts"), 7],
    ["read", types, 7],
  ]).reasons;
  assert.deepEqual(reasons, [
    `TypeScript loaded ${resolve(parent, "node_modules/@types/stray")}, a type package above the checkout that every build includes and no stamp binds; types above checkout: ${resolve(parent, "node_modules/@types")}`,
  ]);
  // Advice limited to @types, never a command that deletes outside the
  // repository; the probe appends the rebuild step.
  const fix = unstampedFix(reasons);
  assert.equal(
    fix,
    `TypeScript includes every node_modules/@types above the checkout; if nothing else needs ${resolve(parent, "node_modules/@types")}, move it aside`,
  );
  assert.doesNotMatch(fix, /\brm\b/u);
  const other = resolve(parent, "node_modules/stray/index.js");
  mkdirSync(resolve(other, ".."), { recursive: true });
  writeFileSync(other, "");
  const untyped = tracedBuild(root, "example", [
    ["process", cli, 7],
    ["load", cli, 7],
    ["bundle", resolve(root, "demo/example/src/index.ts"), 7],
    ["read", other, 7],
  ]).reasons;
  assert.deepEqual(untyped, [
    `build read ${other} from a node_modules directory above the checkout, which no stamp binds`,
  ]);
  assert.equal(unstampedFix(untyped), undefined);
  assert.equal(
    unstampedFix(["build read x, which no longer exists"]),
    undefined,
  );
});
