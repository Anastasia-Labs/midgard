// The pre-push hook: when it runs the checks, what they compare with, and
// which outcomes stop a push.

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
import { dirname, join, resolve } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

// A hook running these tests exports GIT_DIR, which would point the temporary
// repositories below at the one being pushed.
for (const key of Object.keys(process.env))
  if (key.startsWith("GIT_")) delete process.env[key];
Object.assign(process.env, {
  GIT_CONFIG_NOSYSTEM: "1",
  GIT_CONFIG_GLOBAL: "/dev/null",
  GIT_AUTHOR_NAME: "t",
  GIT_AUTHOR_EMAIL: "t@example.invalid",
  GIT_COMMITTER_NAME: "t",
  GIT_COMMITTER_EMAIL: "t@example.invalid",
  MIDGARD_SKIP_HOOKS: "",
  MIDGARD_SKIP_PREFLIGHT: "",
});

const { BLOCKED, planPush, pushedSince, runPush } = await import(
  "./pre-push.mjs"
);

const root = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const hook = join(root, ".githooks/pre-push");
const ZERO = "0".repeat(40);

const repository = (t) => {
  const repo = mkdtempSync(join(tmpdir(), "pre-push-test-"));
  t.after(() => rmSync(repo, { recursive: true, force: true }));
  const git = (...args) => {
    const run = spawnSync("git", args, { cwd: repo, encoding: "utf8" });
    assert.equal(run.status, 0, run.stderr);
    return run.stdout.trim();
  };
  git("init", "--quiet", "--initial-branch", "work");
  const commit = (path, content = path) => {
    mkdirSync(dirname(join(repo, path)), { recursive: true });
    writeFileSync(join(repo, path), content);
    git("add", "-A");
    git("commit", "--quiet", "-m", path);
    return git("rev-parse", "HEAD");
  };
  return { repo, git, commit };
};

// --- the hook ----------------------------------------------------------------

test("only a defect stops the push; a fault in the checks lets it go", (t) => {
  const { repo, commit } = repository(t);
  const head = commit(
    "scripts/pre-push.mjs",
    `import { appendFileSync } from "node:fs";
appendFileSync(process.env.RAN, process.argv.slice(2).join(" "));
process.exit(Number(process.env.STUB_EXIT));`,
  );
  const push = (exit, { sha = head, env = {} } = {}) => {
    const ran = join(repo, "ran.log");
    writeFileSync(ran, "");
    const run = spawnSync("bash", [hook, "origin", "url"], {
      cwd: repo,
      encoding: "utf8",
      env: { ...process.env, STUB_EXIT: String(exit), RAN: ran, ...env },
      input: `refs/heads/b ${sha} refs/heads/b ${ZERO}\n`,
    });
    const args = spawnSync("cat", [ran], { encoding: "utf8" }).stdout;
    return { status: run.status, stderr: run.stderr, args };
  };
  const blocked = push(BLOCKED);
  assert.equal(blocked.status, 1);
  assert.equal(blocked.args, `--remote ${ZERO}`);
  assert.match(blocked.stderr, /MIDGARD_SKIP_HOOKS=1 git push/u);
  assert.equal(push(0).status, 0);
  const crashed = push(1);
  assert.equal(crashed.status, 0);
  assert.match(crashed.stderr, /checks themselves failed \(exit 1\)/u);
  // Another branch, a tag and a deletion are not the checked-out tree.
  for (const sha of ["1".repeat(40), ZERO])
    assert.deepEqual(
      [push(BLOCKED, { sha }).status, push(BLOCKED, { sha }).args],
      [0, ""],
    );
  assert.equal(push(BLOCKED, { env: { MIDGARD_SKIP_HOOKS: "1" } }).args, "");
});

// --- what is compared --------------------------------------------------------

test("a second push is judged on its new commits, and a merge of the base on the branch's own", (t) => {
  const { repo, git, commit } = repository(t);
  const start = commit("start");
  git("update-ref", "refs/remotes/origin/tx-validation", start);
  const first = commit("first");
  commit("second");
  assert.equal(pushedSince(repo, ZERO), start);
  assert.equal(pushedSince(repo, undefined), start);
  assert.equal(pushedSince(repo, first), first);
  // The remote holds a commit this branch no longer has: a forced push.
  git("checkout", "--quiet", "-b", "rewritten", start);
  commit("rewritten");
  assert.equal(pushedSince(repo, first), start);
  // The base moved and was merged in: its commits are not this branch's.
  git("checkout", "--quiet", "-b", "base", start);
  const base = commit("landed-by-others");
  git("update-ref", "refs/remotes/origin/tx-validation", base);
  git("checkout", "--quiet", "work");
  git("merge", "--quiet", "--no-edit", "base");
  assert.equal(pushedSince(repo, first), base);
});

// --- which outcomes stop a push ----------------------------------------------

const passed = { exitCode: 0, output: "" };
const failed = { exitCode: 1, output: "broken" };
const step = (name, extra = {}) => ({
  name,
  argv: ["x"],
  affects: (path) => path.startsWith("src/"),
  defect: ({ output }) => (output === "broken" ? `FAIL ${name}` : undefined),
  ...extra,
});
const push = async (steps, runs, options = {}) => {
  const lines = [];
  const ran = [];
  const code = await runPush(
    root,
    { steps },
    {
      say: (line) => lines.push(line),
      dirty: new Set(),
      install: undefined,
      node: undefined,
      typeChecks: 2,
      run: async (_root, { name }) => {
        ran.push(name);
        const outcomes = runs[name] ?? [passed];
        return outcomes.length > 1 ? outcomes.shift() : outcomes[0];
      },
      ...options,
    },
  );
  return { code, ran, said: lines.join("\n") };
};

test("a defect stops the push, ends the run and is the last thing printed", async () => {
  const { code, ran, said } = await push([step("a"), step("b"), step("c")], {
    b: [failed],
  });
  assert.equal(code, BLOCKED);
  assert.deepEqual(ran, ["a", "b"]);
  assert.ok(said.endsWith("push BLOCKED by b\nFAIL b"), said);
});

test("a failure that says nothing about the push is left to CI", async () => {
  for (const run of [
    { exitCode: 1, output: "connect ECONNREFUSED 127.0.0.1:5433" },
    { exitCode: 1, output: "broken", reason: "deadline exceeded after 180 s" },
    { exitCode: null, output: "", reason: "spawn cabal ENOENT" },
  ]) {
    const { code, said } = await push([step("a"), step("b")], { a: [run] });
    assert.equal(code, 0, run.output);
    assert.match(said, /left to CI: a \(/u);
    assert.match(said, /ok {6}b/u);
  }
});

test("on another Node version than CI's a failure is a warning", async () => {
  const { code, said } = await push(
    [step("a")],
    { a: [failed] },
    { node: "v0.0.1" },
  );
  assert.equal(code, 0);
  assert.match(
    said,
    /warning a: failed, but this is v[\d.]+ and CI uses v0\.0\.1/u,
  );
});

test("a check whose prerequisite is missing does not run", async () => {
  const { code, ran, said } = await push(
    [step("a", { needs: ["install"] }), step("b", { cannot: "no blueprint" })],
    {},
    { install: "demo/node_modules is not installed" },
  );
  assert.deepEqual([code, ran], [0, []]);
  assert.match(said, /left to CI: a \(demo\/node_modules is not installed\)/u);
  assert.match(said, /b \(no blueprint\)/u);
});

test("a test that passes when rerun is reported as flaky; one that fails twice stops the push", async () => {
  const retried = (name) => step(name, { retry: () => step(`${name} again`) });
  const flaky = await push([retried("t")], { t: [failed] });
  assert.equal(flaky.code, 0);
  assert.match(flaky.said, /flaky {3}t: .*\nFAIL t/u);
  const real = await push([retried("t")], {
    t: [failed],
    "t again": [failed],
  });
  assert.equal(real.code, BLOCKED);
  for (const unfinished of [
    { exitCode: null, output: "", reason: "deadline exceeded" },
    { exitCode: 1, output: "resource busy" },
  ]) {
    const { code, said } = await push([retried("t")], {
      t: [failed],
      "t again": [unfinished],
    });
    assert.equal(code, 0);
    assert.doesNotMatch(said, /flaky/u);
    assert.match(said, /left to CI: t failed.*could not finish\nFAIL t/u);
  }
});

test("a pass that uncommitted work could explain says so and is not relied on again", async () => {
  const done = [];
  const { said } = await push(
    [step("a"), step("b", { affects: () => false })],
    {},
    {
      dirty: new Set(["src/never-added.ts"]),
      onPassed: (name) => done.push(name),
    },
  );
  assert.match(said, /ok {6}a .*src\/never-added\.ts not committed/u);
  assert.deepEqual(done, ["1 b"]);
});

test("a check that covered only part of its work says so", async () => {
  const partial = { exitCode: 3, output: "" };
  const tests = await push([step("t", { skips: 3 })], { t: [partial] });
  assert.match(tests.said, /ok {6}t .*some tests skipped themselves/u);
  const other = await push([step("t")], { t: [partial] });
  assert.match(other.said, /left to CI: t \(could not run/u);
  const none = await push([step("t", { nothing: () => true })], {});
  assert.match(none.said, /left to CI: t \(no test relates to the change\)/u);
});

test("a failure the reader could not act on does not stop the push", async () => {
  const { code, said } = await push([step("a", { excuse: "no Nix here" })], {
    a: [failed],
  });
  assert.equal(code, 0);
  assert.match(said, /warning a: failed, but no Nix here.*\nFAIL a/u);
});

test("a rerun gets only the time that is left", async () => {
  let clock = 0;
  const limits = [];
  await push(
    [step("t", { retry: () => step("t again") })],
    {},
    {
      now: () => clock,
      run: async (_root, _step, { timeoutMs }) => {
        limits.push(timeoutMs);
        clock += 100_000;
        return failed;
      },
    },
  );
  assert.deepEqual(limits, [180_000, 80_000]);
});

test("a failure that uncommitted work could explain is reported, not enforced", async () => {
  const dirty = async (path) =>
    push([step("t")], { t: [failed] }, { dirty: new Set([path]) });
  const explained = await dirty("src/other-session.ts");
  assert.equal(explained.code, 0);
  assert.match(
    explained.said,
    /uncommitted changes to src\/other-session\.ts/u,
  );
  assert.equal((await dirty("elsewhere/x.ts")).code, BLOCKED);
});

test("checks stop at the time limit, and a retry repeats nothing that passed", async () => {
  let clock = 0;
  const done = [];
  const options = {
    now: () => clock,
    onPassed: (name) => {
      done.push(name);
      clock += 100_000;
    },
  };
  const steps = [step("a"), step("b"), step("c")];
  const first = await push(steps, {}, options);
  assert.equal(first.code, 0);
  assert.match(first.said, /c \(out of time\)/u);
  clock = 0;
  const second = await push(steps, {}, { ...options, passed: new Set(done) });
  assert.deepEqual(second.ran, ["c"]);
});

test("type checks run beside the tests and one failure stops the rest", async () => {
  let running = 0;
  let most = 0;
  const types = ["a", "b", "c", "d"].map((name) =>
    step(name, { parallel: true }),
  );
  const { code } = await push(
    [...types, step("tests")],
    {},
    {
      run: async (_root, { name }) => {
        most = Math.max(most, (running += 1));
        await new Promise((settle) => setTimeout(settle, 5));
        running -= 1;
        return name === "c" ? failed : passed;
      },
    },
  );
  assert.equal(code, BLOCKED);
  assert.equal(most, 3, "two type checks and the tests");
});

// --- the plan for this repository ---------------------------------------------

test("a change is checked where it reaches, and nowhere else", (t) => {
  const { repo, git } = repository(t);
  const names = (paths) => {
    git("rm", "-rq", "--ignore-unmatch", ".");
    git("commit", "--quiet", "--allow-empty", "-m", "empty");
    for (const [path, content] of Object.entries({
      "demo/pnpm-workspace.yaml":
        "packages:\n  - lib\n  - app\n  - e2e\n  - far\n",
      "demo/lib/package.json": JSON.stringify({
        name: "lib",
        scripts: { typecheck: "tsc --noEmit" },
      }),
      "demo/app/package.json": JSON.stringify({
        name: "app",
        dependencies: { lib: "workspace:*" },
        scripts: { typecheck: "tsc --noEmit" },
      }),
      "demo/e2e/package.json": JSON.stringify({
        name: "e2e",
        devDependencies: { app: "workspace:*" },
        scripts: { typecheck: "tsc --noEmit" },
      }),
      "demo/far/package.json": JSON.stringify({
        name: "far",
        dependencies: { e2e: "workspace:*" },
        scripts: { typecheck: "tsc --noEmit" },
      }),
    })) {
      mkdirSync(dirname(join(repo, path)), { recursive: true });
      writeFileSync(join(repo, path), content);
    }
    git("add", "-A");
    git("commit", "--quiet", "-m", "base");
    git("update-ref", "refs/remotes/origin/tx-validation", "HEAD");
    for (const path of paths) {
      mkdirSync(dirname(join(repo, path)), { recursive: true });
      writeFileSync(join(repo, path), "changed");
    }
    git("add", "-A");
    git("commit", "--quiet", "-m", "change");
    return planPush(repo).steps.map(({ name }) => name);
  };
  assert.deepEqual(names(["docs/a.md", "demo/lib/README.md"]), [
    "formatting of 1 pushed file(s)",
  ]);
  const source = names(["demo/lib/src/a.ts"]);
  assert.ok(source.includes("types of lib"));
  assert.ok(source.includes("types of app"), "a dependent can break");
  assert.ok(source.includes("types of e2e"), "so can tests that use it");
  assert.ok(!source.includes("types of far"), "nobody sees e2e's tests");
  const both = names(["demo/lib/src/a.ts", "demo/e2e/src/a.ts"]).filter(
    (name) => /^types|^tests/u.test(name),
  );
  assert.deepEqual(
    both,
    ["types of lib", "types of e2e", "types of app", "types of far"],
    "edited packages come before their dependents",
  );
  const tests = names(["demo/lib/tests/a.test.ts"]);
  assert.ok(tests.includes("types of lib"));
  assert.ok(!tests.includes("types of app"), "no package sees another's tests");
  assert.ok(!names(["demo/app/src/a.ts"]).includes("types of lib"));
  assert.ok(
    names(["demo/eslint.config.mjs"]).includes("lint of every package"),
  );
  assert.match(source[1], /^lint of 1 /u, "a small push is linted first");
  const many = names(
    Array.from({ length: 151 }, (_, at) => `demo/lib/src/${String(at)}.ts`),
  );
  assert.match(many.at(-1), /^lint of/u, "a large one after its tests");
});

test("the smaller suite of two edited packages runs first", (t) => {
  const { repo, git } = repository(t);
  const write = (path, content) => {
    mkdirSync(dirname(join(repo, path)), { recursive: true });
    writeFileSync(join(repo, path), content);
  };
  write("demo/pnpm-workspace.yaml", "packages:\n  - big\n  - small\n");
  for (const [name, count] of [
    ["big", 3],
    ["small", 1],
  ]) {
    write(
      `demo/${name}/package.json`,
      JSON.stringify({
        name,
        midgardTasks: { test: { command: ["vitest", "run"] } },
      }),
    );
    for (let at = 0; at < count; at += 1)
      write(`demo/${name}/tests/${String(at)}.test.ts`, "");
  }
  git("add", "-A");
  git("commit", "--quiet", "-m", "base");
  git("update-ref", "refs/remotes/origin/tx-validation", "HEAD");
  write("demo/big/src/a.ts", "changed");
  write("demo/small/src/a.ts", "changed");
  git("add", "-A");
  git("commit", "--quiet", "-m", "change");
  assert.deepEqual(
    planPush(repo)
      .steps.map(({ name }) => name)
      .filter((name) => name.startsWith("tests of")),
    [
      "tests of small related to the change",
      "tests of big related to the change",
    ],
  );
});

test("planning a push never touches the blueprint that is here", (t) => {
  const { repo, git } = repository(t);
  const blueprint = join(repo, "onchain/plutarch/plutus.json");
  mkdirSync(dirname(blueprint), { recursive: true });
  writeFileSync(blueprint, "a devnet's build");
  mkdirSync(join(repo, "demo"));
  writeFileSync(join(repo, "demo/pnpm-workspace.yaml"), "packages:\n  - lib\n");
  mkdirSync(join(repo, "demo/lib"));
  writeFileSync(join(repo, "demo/lib/package.json"), '{"name":"lib"}');
  git("commit", "--quiet", "--allow-empty", "-m", "base");
  git("update-ref", "refs/remotes/origin/tx-validation", "HEAD");
  git("add", "demo");
  git("commit", "--quiet", "-m", "change");
  planPush(repo);
  assert.equal(readFileSync(blueprint, "utf8"), "a devnet's build");
});

test("only what a check reads can explain its failure", (t) => {
  const { repo, git } = repository(t);
  mkdirSync(join(repo, "demo"));
  writeFileSync(join(repo, "demo/pnpm-workspace.yaml"), "packages:\n  - lib\n");
  mkdirSync(join(repo, "demo/lib"));
  writeFileSync(join(repo, "demo/lib/package.json"), '{"name":"lib"}');
  git("add", "-A");
  git("commit", "--quiet", "-m", "base");
  git("update-ref", "refs/remotes/origin/tx-validation", "HEAD");
  writeFileSync(join(repo, "demo/lib/a.ts"), "let a");
  git("add", "-A");
  git("commit", "--quiet", "-m", "change");
  const lint = planPush(repo).steps.find(({ name }) => name.startsWith("lint"));
  for (const path of ["demo/lib/a.ts", "demo/eslint.config.mjs"])
    assert.ok(lint.affects(path), path);
  for (const path of ["demo/notes.txt", "demo/AGENTS.md", "demo/lib/b.ts"])
    assert.ok(!lint.affects(path), path);
});
