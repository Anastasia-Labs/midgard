#!/usr/bin/env node

// Decides whether a Node CI run runs the L1 fork simulator suites
// (`pnpm --dir demo -r --if-present run test:fork-sim`). A pull request runs
// them only when it touches one of their inputs; every other event (a push
// to main, a manual dispatch) always runs them.
//
// The inputs are derived, not listed by hand, so a role package that plugs
// its projection into the simulator is covered the moment it declares the
// script:
//   - every workspace package whose package.json defines `test:fork-sim`
//     (only midgard-l1-follower defines it), and every
//     workspace package those depend on, transitively, through a
//     `workspace:` dependency or devDependency;
//   - the follower and the node transport whatever they declare (the
//     simulator drives the follower's store through the transport's frame
//     client and fake sidecar);
//   - what installs and pins them: the workspace manifest, lockfile, Node
//     version, patches and vendored packages, the demo setup action, this
//     workflow, this file, the workspace reader it shares with preflight and
//     the pull-request decision it shares with the traced-refusal check
//     (pull-request-decision.mjs, which says how the diff is read).
//
// Writes `run=true` or `run=false` to $GITHUB_OUTPUT and prints why.
//
// Usage: node scripts/ci/fork-simulator-inputs.mjs

import { spawnSync } from "node:child_process";
import { appendFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import {
  workspaceDependencyClosure,
  workspacePackages,
} from "../preflight/derive.mjs";
import { decide } from "./pull-request-decision.mjs";

export const FORK_SIM_SCRIPT = "test:fork-sim";

// Directory prefixes end in `/`; anything else names one file.
export const fixedInputs = [
  "scripts/ci/fork-simulator-inputs.mjs",
  "scripts/ci/pull-request-decision.mjs",
  "scripts/preflight/derive.mjs",
  ".github/workflows/midgard-node-ci.yml",
  ".github/actions/demo-setup/",
  "demo/midgard-l1-follower/",
  "demo/l1-node-transport/",
  "demo/package.json",
  "demo/pnpm-lock.yaml",
  "demo/pnpm-workspace.yaml",
  "demo/.nvmrc",
  "demo/patches/",
  "demo/vendor/",
];

/**
 * Every input path, from the workspace packages (`workspacePackages` in
 * scripts/preflight/derive.mjs, which refuses a workspace it cannot read
 * literally). A runner's dependency that is not a workspace package throws.
 */
export const forkSimulatorInputs = (packages) => {
  const byName = new Map(packages.map((pkg) => [pkg.name, pkg]));
  const runners = packages
    .filter((pkg) => pkg.scripts[FORK_SIM_SCRIPT] !== undefined)
    .map((pkg) => pkg.name)
    .sort();
  const reached = workspaceDependencyClosure(packages, runners);
  const packageInputs = [...reached].sort().map((name) => {
    const pkg = byName.get(name);
    if (pkg === undefined)
      throw new Error(
        `workspace dependency ${name} is not a workspace package`,
      );
    return `${pkg.directory}/`;
  });
  return {
    runners,
    inputs: [...new Set([...fixedInputs, ...packageInputs])],
  };
};

const repositoryRoot = resolve(
  dirname(fileURLToPath(import.meta.url)),
  "../..",
);

export const repositoryInputs = (root = repositoryRoot) =>
  forkSimulatorInputs(workspacePackages(root));

const isMain =
  process.argv[1] !== undefined &&
  resolve(process.argv[1]) === fileURLToPath(import.meta.url);

if (isMain) {
  if (process.argv.length > 2) {
    console.error("usage: fork-simulator-inputs.mjs");
    process.exit(2);
  }
  const verdict = decide({
    event: process.env.GITHUB_EVENT_NAME,
    subject: "the fork simulator",
    inputs: () => repositoryInputs().inputs,
    git: (args) => {
      const result = spawnSync("git", args, { encoding: "utf8" });
      return { status: result.status, stdout: result.stdout ?? "" };
    },
  });
  console.log(verdict.warn ? `::warning::${verdict.reason}` : verdict.reason);
  for (const path of verdict.matched) console.log(`  ${path}`);
  const output = process.env.GITHUB_OUTPUT;
  if (output !== undefined && output !== "") {
    appendFileSync(output, `run=${String(verdict.run)}\n`);
  } else {
    console.log(`run=${String(verdict.run)}`);
  }
}
