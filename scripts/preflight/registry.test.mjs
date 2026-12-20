import assert from "node:assert/strict";
import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, posix, resolve } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

import {
  deploymentProfileInputs,
  globToRegExp,
  matchesAny,
  referencedFiles,
  workflowRunsCheck,
} from "./derive.mjs";
import { goldenChecks } from "./registry.tooling-checks.mjs";
import { loadYaml } from "../ci/lint-workflows.mjs";
import {
  buildRegistry,
  IGNORED_PATHS,
  selectChecks,
  VERIFICATION_ONLY,
} from "./registry.mjs";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const registry = buildRegistry(root);
const byId = new Map(registry.checks.map((check) => [check.id, check]));
const selectedIds = (changed, options) =>
  selectChecks(registry, changed, options).selected.map(
    ({ check }) => check.id,
  );

test("globs: ** spans directories, * and ? stay within one segment", () => {
  assert.ok(globToRegExp("a/**").test("a/b/c.ts"));
  assert.ok(globToRegExp("**/AGENTS.md").test("AGENTS.md"));
  assert.ok(globToRegExp("**/AGENTS.md").test("demo/x/AGENTS.md"));
  assert.ok(globToRegExp("a/**/*.ak").test("a/x.ak"));
  assert.ok(globToRegExp("a/**/*.ak").test("a/b/c/x.ak"));
  assert.ok(!globToRegExp("a/*.ak").test("a/b/x.ak"));
  assert.ok(!globToRegExp("a/?.ak").test("a/xy.ak"));
  assert.ok(globToRegExp("d/**/*.{ts,md}").test("d/p/r.md"));
  assert.ok(!globToRegExp("d/**/*.{ts,md}").test("d/p/r.mjs"));
  // Regex metacharacters in a literal path are literal.
  assert.ok(!globToRegExp("a.b").test("axb"));
  assert.throws(() => globToRegExp("a/{b"), /unterminated brace/u);
});

test("every check can plan a run", () => {
  for (const check of registry.checks) {
    assert.equal(typeof check.plan, "function", check.id);
    assert.ok(check.display.length > 0, check.id);
    assert.ok(
      check.always || check.triggers.length > 0,
      `${check.id} has no triggers`,
    );
  }
});

test("every script a check runs exists", () => {
  const referenced = new Set();
  for (const check of registry.checks) {
    for (const path of check.requiresFiles ?? []) {
      referenced.add(path);
    }
    const steps = check.plan({ matched: [], full: true, advise: () => {} });
    for (const step of steps ?? []) {
      for (const arg of step.argv) {
        if (/\.(mjs|sh)$/u.test(arg) && !arg.includes("*")) {
          referenced.add(
            resolve(root, step.cwd ?? ".", arg).slice(root.length + 1),
          );
        }
      }
    }
  }
  const missing = [...referenced].filter(
    (path) => !existsSync(resolve(root, path)),
  );
  assert.deepEqual(missing, []);
});

test("derived goldens read Aiken sources or the pinned builtin evaluator", () => {
  const goldens = registry.checks.filter((check) =>
    check.id.startsWith("golden:"),
  );
  assert.ok(goldens.length >= 10, `only ${String(goldens.length)} channels`);
  for (const check of goldens) {
    // This oracle evaluates textual UPLC directly; it has no Aiken module.
    if (check.id === "golden:cek-builtin-cardano-v1") {
      for (const path of [
        "demo/flake.lock",
        "demo/midgard-validation/tests/fixtures/cek-builtin-cardano-v1.cases.mjs",
        "demo/midgard-validation/tests/fixtures/cek-builtin-cardano-v1.generated.json",
        "demo/midgard-validation/src/**",
      ]) {
        assert.ok(check.triggers.includes(path), `${check.id}: ${path}`);
      }
      continue;
    }
    // This oracle records Cardano's own decode verdicts from a Haskell probe;
    // it has no Aiken module.
    if (check.id === "golden:script-decode-haskell-v1") {
      for (const path of [
        "demo/midgard-validation/scripts/generate-script-decode-haskell-v1-vectors.mjs",
        "demo/midgard-validation/scripts/haskell/ScriptDecodeProbe.hs",
        "demo/midgard-validation/tests/fixtures/script-decode-haskell-v1.vectors.json",
        "demo/midgard-validation/src/**",
      ]) {
        assert.ok(check.triggers.includes(path), `${check.id}: ${path}`);
      }
      continue;
    }
    // This corpus is transaction bytes the midgard-validation boundary tests
    // build and TypeScript consumers decode; no Aiken module reads it.
    if (check.id === "golden:retained-da-boundary-corpus-v1") {
      for (const path of [
        "demo/midgard-fault-proofs/scripts/generate-retained-da-boundary-corpus-v1.mjs",
        "demo/midgard-fault-proofs/tests/fixtures/retained-da-boundary-corpus-v1.json",
        "demo/midgard-validation/src/**",
      ]) {
        assert.ok(check.triggers.includes(path), `${check.id}: ${path}`);
      }
      continue;
    }
    // This fixture is TypeScript program material that only a vitest suite
    // decodes and executes; no Aiken module reads it.
    if (check.id === "golden:cek-program-large-integer") {
      for (const path of [
        "demo/midgard-validation/scripts/generate-cek-program-large-integer-fixture.mjs",
        "demo/midgard-validation/tests/fixtures/cek-program-large-integer.json",
        "demo/midgard-core/src/**",
        "demo/midgard-validation/src/**",
      ]) {
        assert.ok(check.triggers.includes(path), `${check.id}: ${path}`);
      }
      continue;
    }
    assert.ok(
      check.triggers.some((path) => path.endsWith(".ak")),
      `${check.id} names no .ak file, so an Aiken edit cannot select it`,
    );
  }
  const budgets = byId.get("script-budgets");
  const sources = budgets.triggers.filter((path) => path.endsWith(".ak"));
  assert.ok(sources.length > 0, "script-budgets measures no module");
  for (const path of sources) {
    assert.ok(existsSync(resolve(root, path)), `script-budgets: ${path}`);
  }
});

test("consensus-profile.ts selects the profile-doc check", () => {
  const ids = selectedIds(["demo/midgard-core/src/consensus-profile.ts"]);
  assert.ok(ids.includes("docs:consensus-profile-v1"));
  assert.ok(ids.includes("demo-typecheck"));
  assert.ok(!ids.includes("aiken-fmt"));
});

test("a budgeted test module's edit measures only the budgets that can depend on it", () => {
  const module =
    "onchain/aiken/lib/midgard/native-script-scan-worst-case-wide-v1.test.ak";
  assert.ok(selectedIds([module]).includes("script-budgets"));
  const [only] = byId.get("script-budgets").plan({ matched: [module] });
  assert.deepEqual(only.argv, [
    "node",
    "onchain/aiken/scripts/script-budgets.mjs",
    "check",
    "--module",
    "midgard/native_script_scan_worst_case_wide_v1.test",
  ]);
  const [whole] = byId
    .get("script-budgets")
    .plan({ matched: ["demo/midgard-core/src/script-budgets.json"] });
  assert.deepEqual(whole.argv, [
    "node",
    "onchain/aiken/scripts/script-budgets.mjs",
    "check",
  ]);
});

test("an Aiken library edit selects format, focused tests, blueprint, budgets and goldens", () => {
  const module = "onchain/aiken/lib/midgard/fraud-proofs/native-tx/codec.ak";
  const ids = selectedIds([module]);
  for (const id of ["aiken-fmt", "aiken-focused", "aiken-blueprint"]) {
    assert.ok(ids.includes(id), id);
  }
  assert.ok(ids.includes("script-budgets"));
  // The suites that read the compiled blueprint run whole; nothing builds.
  assert.deepEqual(
    ids.filter((id) => id.startsWith("demo-")),
    ["demo-test", "demo-test-db"],
  );
  const steps = byId
    .get("demo-test-db")
    .plan({ matched: [module], base: "origin/main" });
  assert.ok(
    steps.some(
      ({ argv }) =>
        argv.join(" ") ===
        "node scripts/contrib.mjs test --package mg-sequencer",
    ),
    steps.map(({ argv }) => argv.join(" ")).join("\n"),
  );

  const golden = "onchain/aiken/lib/midgard/cek-core-step-v1-golden.test.ak";
  assert.ok(selectedIds([golden]).includes("golden:cek-core-step-v1"));
});

test("a package change runs the tests related to it, in its package and every package that depends on it", () => {
  const changed = "demo/midgard-core/src/canonical-json.ts";
  const ids = selectedIds([changed]);
  assert.ok(ids.includes("demo-test") && ids.includes("demo-test-db"));
  const steps = ["demo-test", "demo-test-db"].flatMap((id) =>
    byId.get(id).plan({ matched: [changed], full: false, base: "origin/main" }),
  );
  // contrib runs Vitest suites; the plain node --test package runs its
  // script.
  const plain = steps.filter(({ argv }) => argv[0] === "pnpm");
  assert.deepEqual(
    plain.map(({ argv }) => argv.join(" ")),
    plain.length
      ? [
          "pnpm --dir demo --filter @al-ft/midgard-test-support run --if-present test",
        ]
      : [],
  );
  const packages = new Set(
    steps
      .filter(({ argv }) => argv[0] !== "pnpm")
      .map(({ argv }) => {
        assert.deepEqual(argv.slice(0, 4), [
          "node",
          "scripts/contrib.mjs",
          "test",
          "--package",
        ]);
        assert.deepEqual(argv.slice(5), ["--changed", "origin/main"]);
        return argv[4];
      }),
  );
  // Its own package and every package that depends on it, at least.
  for (const name of [
    "@al-ft/midgard-core",
    "@al-ft/midgard-sdk",
    "mg-sequencer",
  ])
    assert.ok(packages.has(name), name);
  // A path outside every package and the contract sources does not select
  // them.
  assert.ok(!selectedIds(["docs/agents/domain.md"]).includes("demo-test"));
});

test("a file with a recorded module-size cap selects the cap's check", () => {
  const caps = JSON.parse(
    readFileSync(resolve(root, "demo/module-size-exceptions.json"), "utf8"),
  );
  const outside = caps.find(({ file }) => file.startsWith("../"));
  assert.ok(outside, "a cap outside demo/");
  for (const path of [
    "demo/module-size-exceptions.json",
    posix.normalize(`demo/${caps[0].file}`),
    // `../<path>` names a repository file outside demo/.
    outside.file.slice("../".length),
  ])
    assert.ok(selectedIds([path]).includes("demo-script-tests"), path);
});

test("workflow, agent-doc and tooling edits select their owners' checks", () => {
  const workflow = selectedIds([".github/workflows/aiken-ci.yml"]);
  assert.ok(workflow.includes("workflow-lint"));
  assert.ok(workflow.includes("workflow-triggers"));
  const docs = selectedIds(["docs/agents/domain.md"]);
  assert.ok(docs.includes("agent-doc-links"));
  assert.ok(docs.includes("agent-enforcement-tags"));
  assert.ok(selectedIds([".githooks/pre-push"]).includes("repo-tooling-tests"));
  const helper = selectedIds(["onchain/aiken/scripts/run-focused-check.mjs"]);
  assert.ok(helper.includes("aiken-script-tests"));
  assert.ok(!helper.includes("repo-tooling-tests"));
});

test("a file a workflow or agent check reads outside its own tree selects that check", () => {
  // lint-workflows lints composite actions as well as workflows.
  assert.ok(
    selectedIds([".github/actions/demo-setup/action.yml"]).includes(
      "workflow-lint",
    ),
  );
  // check-enforcement-tags resolves [eslint] tags against the ESLint configs,
  // [ci] tags against the workflows' step names and [hook] tags against the
  // hooks.
  for (const path of [
    "demo/eslint.config.mjs",
    ".github/workflows/aiken-ci.yml",
    ".githooks/pre-push",
  ])
    assert.ok(selectedIds([path]).includes("agent-enforcement-tags"), path);
});

test("a full-run path selects every check; the tracked blueprint selects nothing", () => {
  for (const path of [
    ...deploymentProfileInputs(root),
    "demo/scripts/package-tasks.mjs",
    "demo/scripts/package-test.mjs",
    "onchain/aiken/aiken.toml",
    "demo/pnpm-lock.yaml",
    "scripts/preflight/derive.mjs",
    // registry.mjs imports it, with the shard runner it imports in turn.
    "onchain/aiken/scripts/guard-focused-selector.mjs",
    "onchain/aiken/scripts/complete-test-shards.mjs",
  ]) {
    assert.ok(matchesAny(path, registry.fullRun), path);
    const selection = selectChecks(registry, [path]);
    assert.equal(selection.full, true);
    assert.equal(selection.selected.length, registry.checks.length);
  }
  const blueprint = selectChecks(registry, IGNORED_PATHS);
  assert.equal(blueprint.full, false);
  assert.deepEqual(blueprint.uncovered, []);
  assert.deepEqual(
    blueprint.selected.map(({ check }) => check.id),
    registry.checks.filter((check) => check.always).map((check) => check.id),
  );
});

test("verification-only edits exercise their tooling without repeating unchanged protocol suites", () => {
  const selection = selectChecks(registry, ["scripts/preflight/run.mjs"]);
  assert.equal(selection.full, false);
  const ids = selection.selected.map(({ check }) => check.id);
  assert.ok(ids.includes("repo-tooling-tests"));
  assert.ok(!ids.includes("demo-test"));
  assert.ok(!ids.includes("tx-preparation:emulator"));
  for (const shared of [
    "scripts/preflight/derive.mjs",
    "scripts/preflight/probes.mjs",
    "scripts/contrib/process.mjs",
  ])
    assert.equal(selectChecks(registry, [shared]).full, true, shared);
  assert.equal(
    selectChecks(registry, ["scripts/preflight/run.mjs"], { full: true })
      .selected.length,
    registry.checks.length,
  );
});

test("verification-only exceptions retain unconditional Repo Tools CI coverage", () => {
  const yaml = loadYaml(root);
  assert.ok(yaml, "install demo root dependencies to verify CI coverage");
  const workflow = yaml.parse(
    readFileSync(resolve(root, ".github/workflows/repo-tools-ci.yml"), "utf8"),
  );
  assert.ok(Object.hasOwn(workflow.on, "pull_request"));
  assert.equal(
    workflow.on.pull_request,
    null,
    "Repo Tools must cover every PR without path/branch filters",
  );
  assert.equal(workflow.jobs["repo-tools"].if, undefined);
  // The step runs repo-tooling-tests by id, so CI runs the registry's own
  // command for it: every scripts/ test.
  assert.ok(
    workflow.jobs["repo-tools"].steps.some((step) =>
      workflowRunsCheck(step.run ?? "", "repo-tooling-tests"),
    ),
  );
  assert.deepEqual(
    byId
      .get("repo-tooling-tests")
      .plan({ full: true })
      .map((s) => s.argv),
    [["node", "--test", "scripts/**/*.test.mjs"]],
  );
  for (const path of VERIFICATION_ONLY)
    assert.ok(
      path === "scripts/preflight.mjs" || path.startsWith("scripts/preflight/"),
      path,
    );
});

test("--full and the kill switch reason force a full run; pre-push keeps only its slice", () => {
  const forced = selectChecks(registry, [], {
    full: true,
    fullReasons: ["MIDGARD_PREFLIGHT_FULL=1"],
  });
  assert.equal(forced.selected.length, registry.checks.length);
  assert.deepEqual(forced.fullReasons, ["MIDGARD_PREFLIGHT_FULL=1"]);
  const prePush = selectChecks(registry, ["demo/pnpm-lock.yaml"], {
    prePush: true,
  });
  assert.ok(prePush.selected.length > 0);
  assert.ok(prePush.selected.every(({ check }) => check.prePush));
});

test("a changed file no trigger names is reported as uncovered", () => {
  const selection = selectChecks(registry, ["some-new-top-level-file.txt"]);
  assert.deepEqual(selection.uncovered, ["some-new-top-level-file.txt"]);
});

test("docs, specification and devnet edits select their required checks", () => {
  for (const [path, expected] of [
    [
      "docs-site/app/layout.tsx",
      ["docs-site-links", "docs-site-build", "docs-site-typecheck"],
    ],
    [
      "docs-site/pnpm-lock.yaml",
      ["docs-site-links", "docs-site-build", "docs-site-typecheck"],
    ],
    [
      "docs/spec/midgard-tx.md",
      ["docs-site-links", "docs-site-build", "docs-site-typecheck"],
    ],
    [
      "demo/lucid-midgard/src/index.ts",
      ["docs-site-build", "docs-site-typecheck"],
    ],
    [
      "demo/midgard-core/src/hex.ts",
      ["docs-site-build", "docs-site-typecheck"],
    ],
    [
      ".github/workflows/docs-site-ci.yml",
      ["docs-site-links", "docs-site-build", "docs-site-typecheck"],
    ],
    [".gitignore", ["docs-site-links"]],
    ["technical-spec/midgard.tex", ["spec-build"]],
    ["Makefile", ["spec-build"]],
    [".github/workflows/latex-ci.yml", ["spec-build"]],
    [
      "demo/midgard-node-tools/devnet/isolated-chain/scripts/generate.sh",
      ["devnet-assets"],
    ],
  ]) {
    const ids = selectedIds([path]);
    for (const id of expected)
      assert.ok(ids.includes(id), `${path} must select ${id}`);
  }
  const unrelated = selectedIds(["demo/mg-challenger/src/index.ts"]);
  for (const id of [
    "docs-site-build",
    "docs-site-typecheck",
    "spec-build",
    "devnet-assets",
  ]) {
    assert.ok(!unrelated.includes(id), `unrelated watcher edit selected ${id}`);
  }
});

test("new validation runs the documented commands with its own prerequisites", () => {
  const expected = [
    [
      "docs-site-links",
      [],
      [["node", "docs-site/scripts/check-docs-links.mjs"]],
    ],
    [
      "docs-site-build",
      ["node-modules", "docs-site-node-modules"],
      [["corepack", "pnpm", "run", "build"]],
    ],
    [
      "docs-site-typecheck",
      ["node-modules", "docs-site-node-modules"],
      [["corepack", "pnpm", "run", "types:check"]],
    ],
    ["spec-build", ["nix"], [["make", "spec"]]],
    [
      "devnet-assets",
      ["node-modules"],
      [
        [
          "node",
          "--test",
          "demo/midgard-node-tools/devnet/isolated-chain/tests/assets.test.mjs",
          "demo/midgard-node-tools/devnet/isolated-chain/tests/lifecycle-scripts.test.mjs",
        ],
      ],
    ],
  ];
  for (const [id, capabilities, commands] of expected) {
    const check = byId.get(id);
    assert.ok(check, `missing ${id}`);
    assert.deepEqual(check.capabilities, capabilities, id);
    assert.deepEqual(
      check.plan({ full: true }).map((step) => step.argv),
      commands,
      id,
    );
    assert.equal(check.warnOnly, false, id);
    assert.equal(check.prePush, id === "docs-site-links", id);
  }
  assert.ok(
    registry.checks.findIndex((check) => check.id === "aiken-blueprint") <
      registry.checks.findIndex((check) => check.id === "devnet-assets"),
  );
  assert.ok(
    registry.checks.findIndex((check) => check.id === "docs-site-build") <
      registry.checks.findIndex((check) => check.id === "docs-site-typecheck"),
  );
});

test("building a blueprint cannot change generated preflight references", () => {
  const root = mkdtempSync(join(tmpdir(), "preflight-blueprint-references-"));
  try {
    mkdirSync(join(root, "onchain/aiken"), { recursive: true });
    writeFileSync(join(root, "tracked.json"), "{}");
    writeFileSync(
      join(root, "generator.mjs"),
      [
        '"tracked.json"',
        ...IGNORED_PATHS.map((path) => JSON.stringify(path)),
      ].join(";"),
    );
    assert.deepEqual(referencedFiles(root, "generator.mjs"), ["tracked.json"]);
    for (const path of IGNORED_PATHS) writeFileSync(join(root, path), "{}");
    assert.deepEqual(referencedFiles(root, "generator.mjs"), ["tracked.json"]);
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
});

test("golden selection follows private imports through typed fixture helpers", () => {
  const root = mkdtempSync(join(tmpdir(), "preflight-private-fixtures-"));
  const directory = "demo/fixture-package";
  const pkg = {
    directory,
    name: "fixture-package",
    workspaceDependencies: [],
    scripts: { "fixtures:example:check": "node scripts/generate.mjs --check" },
  };
  try {
    for (const subdir of ["scripts", "tests/fixtures"]) {
      mkdirSync(join(root, directory, subdir), { recursive: true });
    }
    writeFileSync(
      join(root, directory, "package.json"),
      JSON.stringify({
        imports: { "#fixture-values": "./tests/fixtures/values.ts" },
      }),
    );
    writeFileSync(
      join(root, directory, "scripts/generate.mjs"),
      'import "../tests/fixtures/canonical.ts";',
    );
    writeFileSync(
      join(root, directory, "tests/fixtures/canonical.ts"),
      'export { value } from "#fixture-values";',
    );
    writeFileSync(
      join(root, directory, "tests/fixtures/values.ts"),
      "export const value = 1;",
    );
    const checks = goldenChecks(root, [pkg], "fixtures:example:check");
    for (const path of ["tests/fixtures/values.ts", "package.json"]) {
      const result = selectChecks({ checks, fullRun: [] }, [
        `${directory}/${path}`,
      ]);
      assert.deepEqual(
        result.selected.map(({ check }) => check.id),
        ["golden:example"],
      );
      assert.deepEqual(result.uncovered, []);
    }
    assert.deepEqual(
      selectChecks({ checks, fullRun: [] }, [`${directory}/tests/unrelated.ts`])
        .selected,
      [],
    );
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
});

// `commit-paths` runs no pre-commit hook, so a push is the first gate that
// can lint what it committed.
test("a push of a bounded change lints the TypeScript it touches, in batches", () => {
  const touched =
    "demo/midgard-node-tools/src/commands/stress-wallets/terminal-drain.terminal-drain-stress-wallets.ts";
  const prePush = selectChecks(registry, [touched, "demo/README.md"], {
    prePush: true,
  });
  const selected = prePush.selected.find(
    ({ check }) => check.id === "demo-lint",
  );
  assert.ok(selected, "a touched .ts file must select the lint on a push");
  assert.deepEqual(selected.matched, [touched]);
  const lint = (matched) =>
    selected.check.plan({ matched, full: false, prePush: true });
  assert.deepEqual(lint([touched]), [
    {
      argv: [
        "node_modules/.bin/eslint",
        "--no-warn-ignored",
        "--max-warnings=0",
        touched.slice("demo/".length),
      ],
      cwd: "demo",
    },
  ]);
  // A deleted file has nothing to lint, and neither has a fixture.
  assert.equal(lint(["demo/midgard-node-tools/src/gone.ts"]), null);
  assert.equal(lint(["demo/midgard-core/tests/fixtures/golden.json"]), null);
  assert.equal(lint(Array.from({ length: 151 }, () => touched)).length, 2);
  assert.ok(
    !selectedIds(["demo/README.md"], { prePush: true }).includes("demo-lint"),
  );
});

// A dependency or toolchain change can turn an untouched file red, and so can
// a change to what lint reads for every file. Linting the touched files
// would pass both.
test("a push lints the whole workspace when a file it does not touch can fail", () => {
  const { plan } = registry.checks.find(({ id }) => id === "demo-lint");
  const whole = [{ argv: ["pnpm", "--dir", "demo", "run", "lint"], cwd: "." }];
  const touched = "demo/mg-node/src/cli.ts";
  assert.ok(
    selectedIds(["demo/pnpm-lock.yaml"], { prePush: true }).includes(
      "demo-lint",
    ),
    "a full-run push must select the lint",
  );
  assert.deepEqual(plan({ matched: [], full: true, prePush: true }), whole);
  for (const input of [
    "demo/eslint.config.mjs",
    "demo/scripts/lib/eslint-plugin-midgard/baseline.json",
    "demo/mg-node/tsconfig.json",
  ]) {
    assert.ok(
      selectedIds([input], { prePush: true }).includes("demo-lint"),
      `${input} must select the lint on a push`,
    );
    assert.deepEqual(
      plan({ matched: [touched, input], full: false, prePush: true }),
      whole,
      `${input} reaches every file`,
    );
  }
  // Outside a push the check is the CI step: always the whole workspace.
  assert.deepEqual(plan({ matched: [touched], full: false }), whole);
});

// The rules, their exceptions and their baseline are files the ESLint
// configuration imports. A new import must reach every file as well.
test("a push lints the whole workspace when a file the ESLint configuration imports changes", () => {
  const { plan } = registry.checks.find(({ id }) => id === "demo-lint");
  const imported = [
    ...readFileSync("demo/eslint.config.mjs", "utf8").matchAll(
      /from\s+"\.\/([^"]+)"/gu,
    ),
  ].map(([, path]) => `demo/${path}`);
  assert.ok(imported.includes("demo/module-size-exceptions.json"));
  for (const input of imported) {
    assert.ok(
      selectedIds([input], { prePush: true }).includes("demo-lint"),
      `${input} must select the lint on a push`,
    );
    assert.deepEqual(
      plan({
        matched: ["demo/mg-node/src/cli.ts", input],
        full: false,
        prePush: true,
      }),
      [{ argv: ["pnpm", "--dir", "demo", "run", "lint"], cwd: "." }],
      `${input} reaches every file`,
    );
  }
});

test("workspace lint and its helper tests cover source, rules, and baseline moves", () => {
  const baseline = "demo/scripts/lib/eslint-plugin-midgard/baseline.json";
  for (const path of [
    baseline,
    "demo/eslint.config.mjs",
    "demo/midgard-node-tools/src/commands/stress-wallets/terminal-drain.terminal-drain-stress-wallets.ts",
  ]) {
    assert.ok(
      selectedIds([path]).includes("demo-lint"),
      `${path} must select workspace lint`,
    );
  }
  assert.ok(selectedIds([baseline]).includes("demo-script-tests"));
  assert.deepEqual(selectChecks(registry, [baseline]).uncovered, []);
  assert.ok(!selectedIds(["docs/agents/domain.md"]).includes("demo-lint"));
  for (const [id, commands] of [
    ["demo-lint", [["pnpm", "--dir", "demo", "run", "lint"]]],
    [
      "demo-script-tests",
      [
        [
          "node",
          "--test",
          "demo/scripts/lib/*.test.mjs",
          "demo/scripts/deployment-profiles.test.mjs",
          "demo/scripts/deployment-profiles.retention.test.mjs",
          "demo/scripts/interactive-emulator.test.mjs",
        ],
        ["node", "demo/scripts/check-module-size-exceptions.mjs"],
      ],
    ],
  ]) {
    assert.deepEqual(
      byId
        .get(id)
        .plan({ full: true })
        .map((s) => s.argv),
      commands,
    );
    assert.deepEqual(byId.get(id).capabilities, ["node-modules"]);
    assert.equal(byId.get(id).warnOnly, false);
  }
});
