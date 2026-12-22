// Which CI jobs run for which change, written down by hand and checked against
// the workflows. A path filter that silently stops matching, a branch filter
// that never fires, or a new job nobody decided about all change a row below
// and fail this test, so "CI passed" keeps meaning "these jobs ran".
//
// The evaluator handles exactly what the workflows use: `on:` as a string,
// list or map; `branches`, `paths` and `paths-ignore` globs (with `!`
// negation); and job `if:`s of `!cancelled()` / `always()`. Anything else
// fails loudly instead of being guessed at — there is no expression evaluator.

import assert from "node:assert/strict";
import { readdirSync, readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { dirname, join, resolve } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

import { matchesFilter } from "./workflow-path-filters.mjs";

const repositoryRoot = resolve(
  dirname(fileURLToPath(import.meta.url)),
  "../..",
);
const workflowsDir = join(repositoryRoot, ".github/workflows");

const loadYaml = () => {
  try {
    return createRequire(join(repositoryRoot, "demo/package.json"))("yaml");
  } catch {
    return undefined;
  }
};
const yaml = loadYaml();
const skip =
  yaml === undefined && process.env.GITHUB_ACTIONS !== "true"
    ? "could not check: yaml absent (run `pnpm --dir demo install`)"
    : false;

const workingBranch = "tx-validation";
const everyWorkflowFile = readdirSync(workflowsDir)
  .filter((name) => /\.ya?ml$/u.test(name))
  .map((name) => `.github/workflows/${name}`);

// Each scenario: the event, and the jobs ("workflow-file:job") that must run.
const scenarios = {
  "push to the working branch": {
    event: "push",
    branch: workingBranch,
    files: ["demo/mg-sequencer/src/index.ts", "onchain/aiken/lib/x.ak"],
    runs: ["public-images:*"],
  },
  // GitHub evaluates no path filter for a tag.
  "push of a release tag": {
    event: "push",
    tag: "v1.0.0",
    files: [],
    runs: ["public-images:*"],
  },
  "push of any other tag": {
    event: "push",
    tag: "milestone-1",
    files: [],
    runs: [],
  },
  "docs-only pull request": {
    event: "pull_request",
    branch: "main",
    files: ["docs/exec-plans/l1-architecture-plan.md"],
    runs: [
      "docs-site-ci:build",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
    ],
  },
  "onchain/** pull request": {
    event: "pull_request",
    branch: "main",
    files: ["onchain/aiken/validators/state_queue.ak"],
    runs: [
      "aiken-ci:deployment-profiles",
      "aiken-ci:guard-self-tests",
      "aiken-ci:aiken",
      "aiken-ci:shard-plan",
      "aiken-ci:aiken-tests",
      "aiken-ci:shard-collector",
      "aiken-ci:gate",
      ...[
        "aiken-fork",
        "blueprint",
        "test-blueprints",
        "compose-render",
        "node-image",
        "golden-channels",
        "lucid-midgard",
        "l1-node-transport",
        "midgard-core",
        "midgard-sdk",
        "midgard-validation",
        "midgard-validation-bench",
        "midgard-fault-proofs-build",
        "midgard-fault-proofs",
        "midgard-watcher-typecheck",
        "midgard-watcher",
        "test-durations",
        "native-mpf",
        "mg-node-and-replica",
        "lint",
        "installed-boundaries",
        "da-committee-node",
        "midgard-l1-follower",
        "midgard-user-cli",
        "l1-fork-simulator",
        "midgard-node-typecheck",
        "midgard-node",
        "midgard-node-tools",
        "gate",
      ].map((job) => `midgard-node-ci:${job}`),
      "onchain-review-surface:review-surface",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
      "public-images:*",
    ],
  },
  "demo/** pull request": {
    event: "pull_request",
    branch: "main",
    files: ["demo/mg-sequencer/src/index.ts"],
    runs: [
      "midgard-node-ci:*",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
      "public-images:*",
    ],
  },
  // The watcher image ships the transport sidecar; watcher CI vets, tests and
  // builds it.
  "node transport pull request": {
    event: "pull_request",
    branch: "main",
    files: ["demo/l1-node-transport/native/session.go"],
    runs: [
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "nix-ci:nix",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
      "public-images:*",
    ],
  },
  "L1 follower pull request": {
    event: "pull_request",
    branch: "main",
    files: ["demo/midgard-l1-follower/src/index.ts"],
    runs: [
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
      "public-images:*",
    ],
  },
  "lifecycle-test-only pull request": {
    event: "pull_request",
    branch: workingBranch,
    files: [
      "demo/midgard-fault-proofs/tests/resolved-output-non-canonical-lifecycle.test.ts",
    ],
    runs: [
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
    ],
  },
  // Node CI runs checks by id, so a change to any module of the by-id runner
  // re-runs it (preflight-runner-filters.test.mjs derives the list).
  // runtime-owner.mjs schedules hosted work, but the runner imports it and
  // runs it while building the registry, so it counts.
  "by-id runner pull request": {
    event: "pull_request",
    branch: workingBranch,
    files: ["scripts/preflight/runtime-owner.mjs"],
    runs: [
      "midgard-node-ci:*",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
    ],
  },
  // A preflight change the runner does not load (a spawned check command, a
  // test) stays off them.
  "preflight pull request outside the by-id runner": {
    event: "pull_request",
    branch: workingBranch,
    files: [
      "scripts/preflight/aiken-fmt-check.mjs",
      "scripts/preflight/run.test.mjs",
    ],
    runs: ["repo-tools-ci:repo-tools", "agent-skills-ci:skills"],
  },
  // Aiken CI holds every script budget to its ceiling, so an edit to the
  // table or its accessor re-runs it.
  "script budget table pull request": {
    event: "pull_request",
    branch: workingBranch,
    files: [
      "demo/midgard-core/src/script-budgets.json",
      "demo/midgard-core/src/script-budgets.ts",
    ],
    runs: [
      "aiken-ci:*",
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "docs-site-ci:build",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
      "public-images:*",
    ],
  },
  "shared package task helper pull request": {
    event: "pull_request",
    branch: workingBranch,
    files: ["demo/scripts/package-tasks.mjs"],
    runs: [
      "aiken-ci:*",
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "nix-ci:nix",
      "docs-site-ci:build",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
      "public-images:*",
    ],
  },
  "shared package task helper push to main": {
    event: "push",
    branch: "main",
    files: ["demo/scripts/package-tasks.mjs"],
    runs: [
      "aiken-ci:*",
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "nix-ci:nix",
      "docs-site-ci:build",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
    ],
  },
  "workspace settings pull request": {
    event: "pull_request",
    branch: "main",
    files: ["demo/pnpm-workspace.yaml"],
    runs: [
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "nix-ci:nix",
      "docs-site-ci:build",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
      "public-images:*",
    ],
  },
  "workspace settings push to main": {
    event: "push",
    branch: "main",
    files: ["demo/pnpm-workspace.yaml"],
    runs: [
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "nix-ci:nix",
      "docs-site-ci:build",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
    ],
  },
  "watcher pull request": {
    event: "pull_request",
    branch: "main",
    files: ["demo/mg-challenger/src/index.ts"],
    runs: [
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
      "public-images:*",
    ],
  },
  "shared contributor runner pull request": {
    event: "pull_request",
    branch: "main",
    files: [
      "scripts/contrib/process.mjs",
      "scripts/pnpm.mjs",
      "scripts/bin/pnpm",
    ],
    runs: [
      // process.mjs is also a module of the by-id runner.
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "docs-site-ci:build",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
    ],
  },
  ".github/workflows/** pull request": {
    event: "pull_request",
    branch: "main",
    files: everyWorkflowFile,
    runs: [
      "aiken-ci:*",
      "docs-site-ci:build",
      "latex-ci:generate_pdf",
      "midgard-node-ci:*",
      "midgard-watcher-ci:watcher",
      "nix-ci:nix",
      "onchain-review-surface:review-surface",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
      "public-images:*",
    ],
  },
  "push to main touching the specification": {
    event: "push",
    branch: "main",
    files: ["technical-spec/midgard.tex"],
    runs: [
      "latex-ci:generate_pdf",
      "pages-deploy:deploy",
      "repo-tools-ci:repo-tools",
      "agent-skills-ci:skills",
    ],
  },
};

const understoodFilters = new Set([
  "branches",
  "tags",
  "paths",
  "paths-ignore",
]);
const triggerFor = (on, event) => {
  if (typeof on === "string") return on === event ? {} : undefined;
  if (Array.isArray(on)) return on.includes(event) ? {} : undefined;
  if (!(event in on)) return undefined;
  const filters = on[event] ?? {};
  for (const key of Object.keys(filters)) {
    if (!understoodFilters.has(key)) {
      throw new Error(`unsupported ${event} filter '${key}'; teach this test`);
    }
  }
  return filters;
};

const workflowRuns = (on, scenario) => {
  const filters = triggerFor(on, scenario.event);
  if (filters === undefined) return false;
  if (scenario.tag !== undefined) {
    // A `branches` filter alone excludes every tag.
    return filters.tags
      ? matchesFilter(filters.tags, scenario.tag)
      : filters.branches === undefined;
  }
  if (filters.branches && !matchesFilter(filters.branches, scenario.branch)) {
    return false;
  }
  if (filters.paths && filters["paths-ignore"]) {
    throw new Error("paths and paths-ignore together are invalid");
  }
  if (filters.paths) {
    return scenario.files.some((file) => matchesFilter(filters.paths, file));
  }
  if (filters["paths-ignore"]) {
    return scenario.files.some(
      (file) => !matchesFilter(filters["paths-ignore"], file),
    );
  }
  return true;
};

const alwaysTrue =
  /^\$\{\{\s*(!\s*cancelled\(\)|always\(\))\s*\}\}$|^(!\s*cancelled\(\)|always\(\))$/u;
const jobRuns = (file, name, job) => {
  if (job.if === undefined) return true;
  if (alwaysTrue.test(String(job.if).trim())) return true;
  throw new Error(
    `${file}:${name} has 'if: ${String(job.if)}', which this test cannot evaluate; teach it`,
  );
};

const loadWorkflows = () =>
  everyWorkflowFile.map((path) => {
    const document = yaml.parse(
      readFileSync(join(repositoryRoot, path), "utf8"),
    );
    const id = path
      .replace(/^\.github\/workflows\//u, "")
      .replace(/\.ya?ml$/u, "");
    return { id, path, on: document.on, jobs: document.jobs ?? {} };
  });

const expand = (workflows, runs) =>
  runs
    .flatMap((entry) => {
      const [id, job] = entry.split(":");
      if (job !== "*") return [entry];
      const workflow = workflows.find((candidate) => candidate.id === id);
      assert.ok(workflow, `no workflow '${id}'`);
      return Object.keys(workflow.jobs).map((name) => `${id}:${name}`);
    })
    .sort();

const running = (workflows, scenario) =>
  workflows
    .filter((workflow) => workflowRuns(workflow.on, scenario))
    .flatMap((workflow) =>
      Object.entries(workflow.jobs)
        .filter(([name, job]) => jobRuns(workflow.path, name, job))
        .map(([name]) => `${workflow.id}:${name}`),
    )
    .sort();

for (const [title, scenario] of Object.entries(scenarios)) {
  test(`jobs that run: ${title}`, { skip }, () => {
    const workflows = loadWorkflows();
    assert.deepEqual(
      running(workflows, scenario),
      expand(workflows, scenario.runs),
    );
  });
}

test(
  "every job of every workflow is decided by some row of the table",
  { skip },
  () => {
    const workflows = loadWorkflows();
    const covered = new Set(
      Object.values(scenarios).flatMap((scenario) =>
        expand(workflows, scenario.runs),
      ),
    );
    const missing = workflows
      .flatMap((workflow) =>
        Object.keys(workflow.jobs).map((name) => `${workflow.id}:${name}`),
      )
      .filter((job) => !covered.has(job));
    assert.deepEqual(
      missing,
      [],
      "jobs no scenario runs; add them to the table",
    );
  },
);

test("the evaluator fails rather than guesses", { skip }, () => {
  assert.throws(
    () =>
      workflowRuns(
        { push: { "branches-ignore": ["v*"] } },
        scenarios["push to the working branch"],
      ),
    /unsupported/u,
  );
  assert.throws(
    () => jobRuns("w.yml", "j", { if: "github.event_name == 'push'" }),
    /cannot evaluate/u,
  );
  assert.equal(
    matchesFilter(["demo/**", "!demo/docs/**"], "demo/docs/a.md"),
    false,
  );
  assert.equal(matchesFilter(["*.md"], "docs/a.md"), false);
  assert.equal(matchesFilter(["**/*.md"], "a.md"), true);
  assert.equal(matchesFilter(["**/*.md"], "docs/spec/a.md"), true);
});
