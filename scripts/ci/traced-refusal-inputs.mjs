#!/usr/bin/env node

// Decides whether a Node CI run builds the verbose-traced blueprints and runs
// the traced-refusal check (`pnpm --dir demo/midgard-fault-proofs run
// test:traced-refusals`). The check is slow and only a change to one of its
// inputs can change its outcome, so a pull request runs it only when it
// touches one of them. Every other event (a push to main, a manual
// dispatch) always runs it.
//
// The inputs are everything a pinned refusal's outcome depends on, and they
// are the preflight registry's: tracedRefusalInputs in
// scripts/preflight/registry.traced-refusals.mjs, which local preflight's
// `traced-refusals` check selects on too. That module and the pull-request
// decision (pull-request-decision.mjs, which says how the diff is read) import
// Node built-ins and derive.mjs only, so this step runs before setup installs
// anything.
//
// Writes `run=true` or `run=false` to $GITHUB_OUTPUT and prints why.
//
// Usage: node scripts/ci/traced-refusal-inputs.mjs

import { spawnSync } from "node:child_process";
import { appendFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { tracedRefusalInputs } from "../preflight/registry.traced-refusals.mjs";
import { decide } from "./pull-request-decision.mjs";

const isMain =
  process.argv[1] !== undefined &&
  resolve(process.argv[1]) === fileURLToPath(import.meta.url);

if (isMain) {
  if (process.argv.length > 2) {
    console.error("usage: traced-refusal-inputs.mjs");
    process.exit(2);
  }
  const root = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
  const verdict = decide({
    event: process.env.GITHUB_EVENT_NAME,
    subject: "the traced-refusal check",
    inputs: () => tracedRefusalInputs(root),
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
