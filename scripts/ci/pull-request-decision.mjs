// Whether a Node CI run runs a gated check: a pull request runs it only when
// it touches one of the check's inputs; every other event (a push to main, a
// manual dispatch) always runs it. Shared by fork-simulator-inputs.mjs and
// traced-refusal-inputs.mjs.
//
// On a pull request the checkout is the merge commit, so its first parent is
// the base branch and `HEAD^1..HEAD` is exactly what merging would change. It
// needs `fetch-depth: 2`. When the merge commit, the diff or a package
// manifest cannot be read the check runs: an unreadable input never skips it.
//
// This module imports derive.mjs only, so the traced-refusal decision still
// runs before setup installs anything.

import { isInput } from "../preflight/derive.mjs";

/**
 * The decision for one event: `{ run, reason, matched }`. `git` runs a git
 * command and returns `{ status, stdout }`; `inputs` returns the input list
 * (or throws when a manifest is unreadable); `subject` names the check in the
 * reason.
 */
export const decide = ({ event, git, inputs, subject }) => {
  if (event !== "pull_request") {
    return {
      run: true,
      reason: `event '${String(event)}' is not a pull request; ${subject} always runs`,
      matched: [],
    };
  }
  let list;
  try {
    list = inputs();
  } catch (error) {
    return {
      run: true,
      reason: `could not derive the inputs of ${subject} (${error instanceof Error ? error.message : String(error)}); running it`,
      matched: [],
      warn: true,
    };
  }
  const parents = git(["rev-list", "--parents", "--max-count=1", "HEAD"]);
  const commits = parents.status === 0 ? parents.stdout.trim().split(" ") : [];
  if (commits.length !== 3) {
    return {
      run: true,
      reason: `HEAD is not a readable two-parent merge commit (check out the pull request merge ref with fetch-depth: 2); running ${subject}`,
      matched: [],
      warn: true,
    };
  }
  const diff = git(["diff", "--name-only", "--no-renames", "HEAD^1", "HEAD"]);
  if (diff.status !== 0) {
    return {
      run: true,
      reason: `could not diff HEAD^1..HEAD; running ${subject}`,
      matched: [],
      warn: true,
    };
  }
  const changed = diff.stdout.split("\n").filter((line) => line.length > 0);
  const matched = changed.filter((path) => isInput(list, path));
  return matched.length > 0
    ? {
        run: true,
        reason: `${String(matched.length)} of ${String(changed.length)} changed files are inputs of ${subject}`,
        matched,
      }
    : {
        run: false,
        reason: `none of the ${String(changed.length)} changed files is an input of ${subject}; skipping it`,
        matched,
      };
};
