#!/usr/bin/env node
// What `git push` checks before anything leaves this machine: whether the
// commits being pushed break something they touch. CI remains the full gate.
//
// Rules this file keeps, so that a stop is always worth the reader's time:
//   * It blocks only when a check ran and found a defect in what is pushed: a
//     stale lockfile, a formatting or lint error in a pushed file, a Nix hash
//     left behind, a type error, a Plutarch test that failed, or any other test
//     that failed twice.
//   * A check that cannot run says so in one line and blocks nothing.
//   * Checks read the working tree. Where uncommitted changes could explain a
//     result, it is reported as such: a failure does not block, and a pass is
//     not relied on again.
//   * It changes nothing in the checkout, except that it copies a blueprint in
//     where there is none.
//   * A step stops after STEP_LIMIT_MS and the whole run after TOTAL_LIMIT_MS;
//     what is left is CI's.
//
// Usage: node scripts/pre-push.mjs [--remote SHA] [--list]
//   --remote  what the pushed branch holds now, so that a second push is
//             judged on its new commits only
// Exit 0: push. Exit 10: do not push; the last lines printed say why. Any
// other exit is a fault here, which .githooks/pre-push reports and lets go.

import { spawnSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  readFileSync,
  readdirSync,
  writeFileSync,
} from "node:fs";
import { freemem } from "node:os";
import { delimiter, dirname, join, posix, relative, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { packageTestTask } from "../demo/scripts/package-tasks.mjs";
import { blueprintReadiness, syncCandidates } from "./contrib/blueprint.mjs";
import { runDirectory } from "./contrib/build.mjs";
import { runProcess } from "./contrib/process.mjs";
import {
  matchesAny,
  workspaceDependencyClosure,
  workspaceDependentClosure,
  workspacePackages,
} from "./preflight/derive.mjs";
import { DEFAULT_BASE } from "./preflight/run.mjs";
import { DEMO_SCRIPT_TESTS } from "./preflight/registry.tooling-checks.mjs";
import { INPUT_GLOBS as NIX_HASH_INPUTS } from "./release/nix-hashes.mjs";
import { main as syncBlueprintFrom } from "./sync-blueprint-from.mjs";

export const BLOCKED = 10;
const STEP_LIMIT_MS = 180_000;
const TOTAL_LIMIT_MS = 300_000;
const ESLINT_BATCH = 150;
// The largest package's type check needs about 3 GB.
const TYPES_BYTES = 4 * 1024 ** 3;

const git = (root, ...args) => {
  const run = spawnSync("git", args, {
    cwd: root,
    encoding: "utf8",
    maxBuffer: 256 * 1024 * 1024,
  });
  if (run.status !== 0)
    throw new Error(`git ${args.join(" ")}: ${(run.stderr ?? "").trim()}`);
  return run.stdout;
};
const resolves = (root, ref) =>
  spawnSync("git", ["rev-parse", "--verify", "--quiet", `${ref}^{commit}`], {
    cwd: root,
  }).status === 0;
const list = (output) => output.split("\0").filter(Boolean);

/**
 * The commit the pushed work is compared with: what the remote branch
 * already holds, when the push only adds commits to it, else where the
 * branch left the base. A merge of the base falls in the second case, so the
 * base's own commits are never judged as this branch's.
 */
export const pushedSince = (root, remote) => {
  const forked = git(root, "merge-base", "HEAD", DEFAULT_BASE).trim();
  if (!remote || !resolves(root, remote)) return forked;
  const onlyAdds =
    spawnSync("git", ["merge-base", "--is-ancestor", remote, "HEAD"], {
      cwd: root,
    }).status === 0;
  return onlyAdds &&
    git(root, "merge-base", remote, DEFAULT_BASE).trim() === forked
    ? git(root, "rev-parse", remote).trim()
    : forked;
};

const uncommitted = (root) => {
  const entries = list(
    git(root, "status", "--porcelain=v1", "-z", "--untracked-files=all"),
  );
  const paths = new Set();
  for (let index = 0; index < entries.length; index += 1) {
    paths.add(entries[index].slice(3));
    // A rename or copy is followed by the path it came from.
    if (/[RC]/u.test(entries[index].slice(0, 2))) paths.add(entries[++index]);
  }
  return paths;
};

const tail = (text, lines = 25) =>
  text.trimEnd().split("\n").slice(-lines).join("\n");
const matching = (text, pattern, lines = 25) =>
  text
    .split("\n")
    .filter((line) => pattern.test(line))
    .slice(0, lines)
    .join("\n");

// --- the checks -------------------------------------------------------------
//
// A step has a `name`, the command it runs, `affects(path)` (whether an
// uncommitted change to that path could explain its result) and
// `defect(run)`, which returns the failure to print, or undefined when the
// command failed for a reason that says nothing about the pushed work. Where a
// reader could not act on a failure, `excuse` says why it does not block.

// What the TypeScript checks read besides the packages they name.
const SHARED_INPUTS = [
  "demo/*.{mjs,json,yaml}",
  "demo/.prettierignore",
  "demo/patches/**",
  "demo/scripts/**/*.{mjs,json}",
  "config/deployments/**",
];
const LINT_RULES = [
  "demo/eslint.config.mjs",
  "demo/scripts/lib/eslint-plugin-midgard/**",
];

const lockfileStep = (root, changed) =>
  changed.some((path) =>
    /^demo\/(?:pnpm-lock\.yaml|pnpm-workspace\.yaml|(?:[^/]+\/)?package\.json|patches\/.+)$/u.test(
      path,
    ),
  )
    ? [
        {
          name: "demo/pnpm-lock.yaml matches the manifests",
          argv: [
            "corepack",
            "pnpm",
            "install",
            "--frozen-lockfile",
            "--lockfile-only",
          ],
          cwd: "demo",
          affects: (path) =>
            /^demo\/.*(?:package\.json|pnpm-[\w.-]+\.yaml)$/u.test(path),
          defect: ({ output }) =>
            /ERR_PNPM_OUTDATED_LOCKFILE|frozen-lockfile/u.test(output)
              ? `${tail(output)}\nfix: node scripts/pnpm.mjs --dir demo install, then commit demo/pnpm-lock.yaml`
              : undefined,
        },
      ]
    : [];

const styleSteps = (root, changed) => {
  const files = changed.filter(
    (path) =>
      existsSync(resolve(root, path)) &&
      matchesAny(path, [
        "demo/**/*.{ts,tsx,md,mjs,cjs}",
        "demo/**/package.json",
        "demo/**/tsconfig*.json",
      ]),
  );
  const batches = (paths) =>
    Array.from({ length: Math.ceil(paths.length / ESLINT_BATCH) }, (_, at) =>
      paths.slice(at * ESLINT_BATCH, (at + 1) * ESLINT_BATCH),
    );
  const inDemo = (paths) => paths.map((path) => path.slice("demo/".length));
  const step = (name, argv, paths, fix, finding) => ({
    name,
    argv: [...argv, ...inDemo(paths)],
    cwd: "demo",
    needs: ["install"],
    env: { NODE_OPTIONS: "--max-old-space-size=8192" },
    affects: (path) => paths.includes(path) || matchesAny(path, SHARED_INPUTS),
    // Both tools exit 1 for a finding and 2 when they could not do the job;
    // Prettier also exits 2 for a file that does not parse.
    defect: ({ exitCode, output }) =>
      exitCode === 1 || finding?.test(output)
        ? `${tail(output, 40)}\nfix: ${fix}`
        : undefined,
  });
  return {
    formatting: batches(files).map((paths) =>
      step(
        `formatting of ${String(paths.length)} pushed file(s)`,
        ["node_modules/.bin/prettier", "--check"],
        paths,
        "(cd demo && node_modules/.bin/prettier --write <files>)",
        /SyntaxError|Code style issues/u,
      ),
    ),
    lint: batches(files.filter((path) => /\.tsx?$/u.test(path))).map((paths) =>
      step(
        `lint of ${String(paths.length)} pushed file(s)`,
        ["node_modules/.bin/eslint", "--no-warn-ignored", "--max-warnings=0"],
        paths,
        "(cd demo && node_modules/.bin/eslint --fix <files>)",
      ),
    ),
    rules: changed.some((path) => matchesAny(path, LINT_RULES))
      ? [{ name: "lint of every package", cannot: "the lint rules changed" }]
      : [],
  };
};

const onPath = (program) =>
  (process.env.PATH ?? "")
    .split(delimiter)
    .some((directory) => directory && existsSync(join(directory, program)));

const nixStep = (root, changed) =>
  changed.some((path) => matchesAny(path, NIX_HASH_INPUTS))
    ? [
        {
          name: "Nix dependency hashes are current",
          argv: ["node", "scripts/release/nix-hashes.mjs"],
          affects: (path) => matchesAny(path, NIX_HASH_INPUTS),
          defect: ({ output }) => tail(output),
          excuse: onPath("nix")
            ? undefined
            : "without Nix the new hash comes from CI",
        },
      ]
    : [];

/** The self-tests beside each changed tooling script, and no others. */
const toolingTests = (root, changed) => {
  const directories = new Set();
  const files = new Set();
  for (const path of changed) {
    if (path.startsWith(".githooks/")) {
      directories.add("scripts").add("scripts/agents");
    } else if (path === "scripts/contrib.mjs") {
      directories.add("scripts/contrib");
    } else if (/^(?:scripts|\.agents\/skills\/[^/]+\/scripts)\//u.test(path)) {
      directories.add(posix.dirname(path));
    } else if (/^demo\/scripts\/lib\//u.test(path)) {
      directories.add("demo/scripts/lib");
    } else if (/^demo\/scripts\/[^/]+$/u.test(path)) {
      for (const test of DEMO_SCRIPT_TESTS) files.add(test);
    }
  }
  for (const directory of directories)
    if (existsSync(resolve(root, directory)))
      for (const name of readdirSync(resolve(root, directory)))
        if (name.endsWith(".test.mjs")) files.add(`${directory}/${name}`);
  if (files.size === 0) return [];
  const step = (paths) => ({
    name: `self-tests of the changed tooling (${String(paths.length)} file(s))`,
    argv: ["node", "--test", ...paths],
    needs: ["install"],
    affects: (path) =>
      /^(?:scripts|\.agents|\.githooks|demo\/scripts)\//u.test(path),
    defect: ({ output }) => {
      const at = output.lastIndexOf("failing tests:");
      return at === -1 ? undefined : tail(output.slice(at), 40);
    },
    retry: ({ output }) => {
      const failed = [
        ...new Set(
          [...output.matchAll(/^test at (\S+?):\d+:\d+/gmu)].map(
            ([, path]) => path,
          ),
        ),
      ];
      return step(failed.length ? failed : paths);
    },
  });
  return [step([...files].sort())];
};

const packageSteps = (root, changed, since) => {
  const packages = workspacePackages(root);
  const touched = packages
    .filter((pkg) =>
      changed.some(
        (path) => path.startsWith(`${pkg.directory}/`) && !path.endsWith(".md"),
      ),
    )
    .map((pkg) => pkg.name);
  // Another package cannot see a package's tests, so they reach no dependent.
  const exported = packages
    .filter((pkg) =>
      changed.some(
        (path) =>
          path.startsWith(`${pkg.directory}/`) &&
          !path.endsWith(".md") &&
          !/^(?:tests?|bench|scripts)\//u.test(
            path.slice(pkg.directory.length + 1),
          ),
      ),
    )
    .map((pkg) => pkg.name);
  const dependents = [...workspaceDependentClosure(packages, exported)].filter(
    (name) => !touched.includes(name),
  );
  const describe = (name) => {
    const pkg = packages.find((entry) => entry.name === name);
    const directories = [
      ...workspaceDependencyClosure(packages, [name]),
    ].flatMap(
      (entry) =>
        packages.find((candidate) => candidate.name === entry)?.directory ?? [],
    );
    const affects = (path) =>
      matchesAny(path, SHARED_INPUTS) ||
      path.startsWith("onchain/plutarch/") ||
      directories.some((directory) => path.startsWith(`${directory}/`));
    return { pkg, affects };
  };

  // The package's own `typecheck` commands, kept incremental between pushes.
  const typecheck = (name) => {
    const { pkg, affects } = describe(name);
    return (pkg.scripts.typecheck ?? "")
      .split("&&")
      .map((command) => command.trim().split(/\s+/u))
      .filter(([program]) => program === "tsc")
      .map(([, ...args], index) => ({
        name: [
          "types of",
          name,
          ...args.filter((arg) => arg !== "--noEmit"),
        ].join(" "),
        argv: [
          "node_modules/.bin/tsc",
          ...args,
          "--pretty",
          "false",
          "--incremental",
          "--tsBuildInfoFile",
          `node_modules/.cache/pre-push-${String(index)}.tsbuildinfo`,
        ],
        cwd: pkg.directory,
        needs: ["install"],
        parallel: true,
        affects,
        defect: ({ output }) =>
          matching(output, /\berror TS\d+:/u) || undefined,
      }));
  };

  const tests = (name) => {
    const { pkg, affects } = describe(name);
    const task = packageTestTask(pkg);
    if (task === undefined) return [];
    const readsBlueprint = task.prerequisites?.some(
      ({ kind }) => kind === "blueprint",
    );
    const step = (selection) => {
      const reportPath = resolve(runDirectory(), "result.json");
      const result = () => {
        try {
          return JSON.parse(readFileSync(reportPath, "utf8"));
        } catch {
          return undefined;
        }
      };
      // A test that ran out of time says as much about the machine's load as
      // about the change, so it is CI's to judge.
      const failed = () =>
        (result()?.failures ?? []).filter(
          ({ message }) => !/\btimed out in \d+ ?ms/iu.test(message ?? ""),
        );
      return {
        name: `tests of ${name} related to the change`,
        argv: [
          "node",
          "scripts/contrib.mjs",
          "test",
          "--package",
          name,
          ...selection,
          "--maxWorkers",
          "4",
          "--output",
          reportPath,
        ],
        needs: ["install", ...(readsBlueprint ? ["blueprint"] : [])],
        affects,
        nothing: () => result()?.status === "nothing-related",
        // contrib test exits 3 when tests passed and some skipped themselves.
        skips: 3,
        defect: () =>
          failed()
            .slice(0, 5)
            .map(
              ({ file, test, message }) =>
                `FAIL ${pkg.directory}/${file}${test ? ` > ${test}` : ""}\n     ${message ?? ""}`,
            )
            .join("\n") || undefined,
        retry: () =>
          step(["--file", ...new Set(failed().map(({ file }) => file))]),
      };
    };
    return [step(["--changed", since])];
  };

  return [
    ...touched.flatMap((name) => [...typecheck(name), ...tests(name)]),
    ...dependents.flatMap(typecheck),
    ...dependents.flatMap(tests),
  ];
};

// A first compile of the contracts takes far longer than a push may wait, so
// this runs where they were compiled before.
const plutarchSteps = (root, changed) => {
  if (
    !changed.some((path) => /^onchain\/plutarch\/.*\.(?:hs|cabal)$/u.test(path))
  )
    return [];
  // They run in one process on fixed inputs, so a failure needs no second run.
  const step = {
    name: "Plutarch tests",
    argv: ["cabal", "test", "midgard-tests"],
    cwd: "onchain/plutarch",
    cannot: existsSync(resolve(root, "onchain/plutarch/dist-newstyle"))
      ? undefined
      : "the contracts were never compiled in this checkout",
    affects: (path) => path.startsWith("onchain/plutarch/"),
    // A failed test, or a compiler error in one of our modules.
    defect: ({ output }) =>
      matching(
        output,
        /\bFAIL\b|^(?:src|app|tests)\/\S+\.hs:\d+:\d+: error/u,
      ) || undefined,
  };
  return [step];
};

// --- running them -----------------------------------------------------------

const installProblem = (root) => {
  const installed = resolve(root, "demo/node_modules/.pnpm/lock.yaml");
  if (!existsSync(installed)) return "demo/node_modules is not installed";
  return readFileSync(installed, "utf8") ===
    readFileSync(resolve(root, "demo/pnpm-lock.yaml"), "utf8")
    ? undefined
    : "demo/node_modules was installed from another lockfile (run node scripts/pnpm.mjs --dir demo install)";
};

/** CI's Node version when this is not it. The hook already looked for it. */
const otherNode = (root) => {
  const pinned = `v${readFileSync(resolve(root, "demo/.nvmrc"), "utf8").trim().replace(/^v/u, "")}`;
  return pinned === process.version ? undefined : pinned;
};

/**
 * Why the tests that read the blueprint cannot run. One that is here may be a
 * devnet's, so it is never replaced; where there is none, a ready one is
 * copied from another checkout, and never compiled.
 */
const blueprintProblem = (root) => {
  try {
    if (blueprintReadiness(root).ready) return undefined;
    if (existsSync(resolve(root, "onchain/plutarch/plutus.json")))
      return "onchain/plutarch/plutus.json was not built from these contracts for the tests";
    const quiet = { root, stdout: () => {}, stderr: () => {} };
    return syncCandidates(root).some(
      (from) => syncBlueprintFrom([from], quiet) === 0,
    )
      ? undefined
      : "there is no current blueprint here or in another checkout";
  } catch (error) {
    return `the blueprint could not be checked (${error.message})`;
  }
};

export const planPush = (root, { remote } = {}) => {
  const since = pushedSince(root, remote);
  const changed = list(
    git(root, "diff", "--name-only", "-z", "--no-renames", since, "HEAD"),
  );
  const { formatting, lint, rules } = styleSteps(root, changed);
  // Linting hundreds of files would spend the time the tests need.
  const lintLast = lint.length > 1;
  return {
    since,
    changed,
    steps: [
      ...lockfileStep(root, changed),
      ...formatting,
      ...(lintLast ? [] : lint),
      ...nixStep(root, changed),
      ...toolingTests(root, changed),
      ...packageSteps(root, changed, since),
      ...plutarchSteps(root, changed),
      ...(lintLast ? lint : []),
      ...rules,
    ],
  };
};

const runStep = async (root, step, { signal, timeoutMs }) => {
  const logPath = resolve(runDirectory(), "pre-push.log");
  const run = await runProcess({
    argv: step.argv,
    cwd: resolve(root, step.cwd ?? "."),
    env: { ...process.env, ...step.env },
    signal,
    logPath,
    maxBytes: 64 * 1024 * 1024,
    timeoutMs,
    // Lets a cancelled test run drop its databases before it goes.
    graceMs: 15_000,
  });
  return { ...run, logPath, output: readFileSync(logPath, "utf8") };
};

/**
 * Run the steps in order and stop at the first defect. Neighbouring type
 * checks share the machine as far as its free memory allows; nothing else
 * runs beside another step. Returns the exit code.
 */
export const runPush = async (
  root,
  { steps },
  {
    say = (text) => process.stderr.write(`${text}\n`),
    signal,
    run = runStep,
    dirty = uncommitted(root),
    install = installProblem(root),
    blueprint = () => blueprintProblem(root),
    node = otherNode(root),
    now = () => performance.now(),
    passed = new Set(),
    onPassed = () => {},
    typeChecks = Math.max(1, Math.min(4, Math.floor(freemem() / TYPES_BYTES))),
  } = {},
) => {
  const started = now();
  // Two batches of one check can share a name.
  const keyOf = (step) => `${String(steps.indexOf(step))} ${step.name}`;
  const forCi = new Map();
  const leave = ({ name }, why) =>
    forCi.set(why, [...(forCi.get(why) ?? []), name]);
  const stop = new AbortController();
  const abort = () => stop.abort();
  signal?.addEventListener("abort", abort, { once: true });
  let blocked = false;
  let blueprintAnswer;
  const missing = {
    install: () => install,
    blueprint: () => (blueprintAnswer ??= { problem: blueprint() }).problem,
  };
  const files = (paths) =>
    `${paths[0]}${paths.length > 1 ? ` and ${String(paths.length - 1)} more file(s)` : ""}`;

  const judge = async (step) => {
    if (stop.signal.aborted) return;
    const left = () => TOTAL_LIMIT_MS - (now() - started);
    if (left() <= 0) {
      leave(step, "out of time");
      return;
    }
    let { cannot } = step;
    for (const need of step.needs ?? []) cannot ??= missing[need]();
    if (cannot !== undefined) {
      leave(step, cannot);
      return;
    }
    const attempt = (candidate) =>
      run(root, candidate, {
        signal: stop.signal,
        timeoutMs: Math.max(1, Math.min(STEP_LIMIT_MS, left())),
      });
    const before = now();
    const first = await attempt(step);
    if (stop.signal.aborted) return;
    const seconds = `${String(Math.round((now() - before) / 1000))} s`;
    const skipped = (result) =>
      step.skips !== undefined && result.exitCode === step.skips;
    const uncommittedInputs = [...dirty].filter(step.affects);
    const succeeded = (result) =>
      !result.reason && (result.exitCode === 0 || skipped(result));
    if (succeeded(first)) {
      if (step.nothing?.()) {
        leave(step, "no test relates to the change");
        return;
      }
      if (uncommittedInputs.length === 0) onPassed(keyOf(step));
      say(
        `  ok      ${step.name} (${seconds})${skipped(first) ? ", though some tests skipped themselves" : ""}${uncommittedInputs.length > 0 ? `, with ${files(uncommittedInputs)} not committed and so not pushed` : ""}`,
      );
      return;
    }
    if (first.reason?.startsWith("deadline")) {
      leave(step, `stopped after ${seconds}`);
      return;
    }
    let found = first.reason ? undefined : step.defect(first);
    if (found === undefined) {
      leave(
        step,
        `could not run: ${tail(first.output, 1) || first.reason || `exit ${String(first.exitCode)}`}; log: ${first.logPath}`,
      );
      return;
    }
    if (step.retry) {
      const again = step.retry(first);
      const second = await attempt(again);
      if (stop.signal.aborted) return;
      const repeated = second.reason ? undefined : again.defect(second);
      if (repeated === undefined) {
        say(
          succeeded(second)
            ? `  flaky   ${step.name}: failed once, and not again when rerun\n${found}`
            : `  left to CI: ${step.name} failed, and the rerun that would confirm it could not finish\n${found}`,
        );
        return;
      }
      found = repeated;
    }
    const excuse =
      step.excuse ??
      (node === undefined
        ? uncommittedInputs.length === 0
          ? undefined
          : `it can depend on uncommitted changes to ${files(uncommittedInputs)}`
        : `this is ${process.version} and CI uses ${node}`);
    if (excuse !== undefined) {
      say(
        `  warning ${step.name}: failed, but ${excuse}, so the push goes ahead\n${found}`,
      );
      return;
    }
    blocked = true;
    stop.abort();
    say(`\npush BLOCKED by ${step.name}\n${found}`);
  };

  const queue = steps.filter((step) => !passed.has(keyOf(step)));
  if (queue.length < steps.length)
    say(
      `  ok      ${String(steps.length - queue.length)} step(s) passed before`,
    );
  while (queue.length > 0 && !stop.signal.aborted) {
    if (!queue[0].parallel) {
      await judge(queue.shift());
      continue;
    }
    const end = queue.findIndex(({ parallel }) => !parallel);
    const group = queue.splice(0, end === -1 ? queue.length : end);
    await Promise.all(
      Array.from({ length: typeChecks }, async () => {
        while (group.length > 0) await judge(group.shift());
      }),
    );
  }
  signal?.removeEventListener("abort", abort);
  if (blocked || signal?.aborted) return BLOCKED;
  for (const [why, names] of forCi)
    say(
      `  left to CI: ${names.slice(0, 3).join(", ")}${names.length > 3 ? ` and ${String(names.length - 3)} more` : ""} (${why})`,
    );
  return 0;
};

// --- command line -----------------------------------------------------------

const main = async (argv, root) => {
  const remote = argv.includes("--remote")
    ? argv[argv.indexOf("--remote") + 1]
    : undefined;
  if (!resolves(root, DEFAULT_BASE)) {
    console.error(
      `pre-push: not checked, ${DEFAULT_BASE} is unknown here (git fetch origin)`,
    );
    return 0;
  }
  const plan = planPush(root, { remote });
  if (argv.includes("--list")) {
    for (const step of plan.steps)
      console.log(
        `${step.name}${step.cannot ? ` [left to CI: ${step.cannot}]` : ""}`,
      );
    return 0;
  }
  if (plan.steps.length === 0) {
    console.error("pre-push: nothing here checks this change; left to CI");
    return 0;
  }
  // A retry repeats nothing that already passed on this tree, so a push that
  // was refused by the remote, or cut off by a shell's own time limit, resumes.
  const record = resolve(
    root,
    git(root, "rev-parse", "--git-path", "midgard-pre-push.json").trim(),
  );
  const key = `${git(root, "rev-parse", "HEAD^{tree}").trim()} ${plan.since}`;
  const passed = new Set();
  try {
    const before = JSON.parse(readFileSync(record, "utf8"));
    if (before.key === key) for (const done of before.passed) passed.add(done);
  } catch {
    // No usable record: nothing passed yet.
  }
  console.error(
    `pre-push: checking ${String(plan.changed.length)} changed file(s), for at most ${String(TOTAL_LIMIT_MS / 60_000)} minutes`,
  );
  const controller = new AbortController();
  const abort = () => controller.abort();
  process.on("SIGINT", abort);
  process.on("SIGTERM", abort);
  process.on("SIGHUP", abort);
  return runPush(root, plan, {
    signal: controller.signal,
    passed,
    onPassed: (done) => {
      passed.add(done);
      mkdirSync(dirname(record), { recursive: true });
      writeFileSync(record, JSON.stringify({ key, passed: [...passed] }));
    },
  });
};

if (
  process.argv[1] !== undefined &&
  relative(process.argv[1], fileURLToPath(import.meta.url)) === ""
)
  main(
    process.argv.slice(2),
    resolve(dirname(fileURLToPath(import.meta.url)), ".."),
  ).then(
    (code) => {
      process.exitCode = code;
    },
    (error) => {
      console.error(`pre-push: ${error.message}`);
      process.exitCode = 1;
    },
  );
