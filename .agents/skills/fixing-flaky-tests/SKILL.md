---
name: fixing-flaky-tests
description: Find and fix the cause of a Midgard test that fails only sometimes, or only in CI, and prove the fix with enough reruns. Use before raising a timeout, adding a retry or skipping a test, and when someone says a failure is a flake or that one is fixed.
---

# Fixing flaky tests

**A flake is a product bug until shown otherwise.** The same race can happen in
production. Look at the code under test before you look at the test.

You decide what happens to a failing test: fix it, move it to a cheaper level, or
delete it. Report the decision; you do not need approval for it.

## 1. Measure

Write down how many runs failed out of how many, and where. One red run or one green
run is not a rate. CI history and local reruns are in
[references/measuring.md](references/measuring.md).

- Fails on every run since some commit: a regression. Bisect it.
- Fails on every run on one machine only: an environment difference. Find it.
- Passes and fails on the same code: a flake. Continue.

## 2. Reproduce and explain

```sh
node .agents/skills/fixing-flaky-tests/scripts/rerun.mjs --times 20 --k <k> -- <command...>
```

`--k` is the measured rate, one failure in about k runs. Try the single test, then its
file, then CI's settings, then the whole package, then the machine under load; stop at
the first level that fails.

Compare the symptom with
[references/midgard-flake-sources.md](references/midgard-flake-sources.md). You have
the cause when you can say in one sentence which line makes the result depend on
timing, order, load or environment. If you cannot, report "cause not found". Do not
apply a fix you cannot explain.

## 3. Fix, move or delete

- **Fix** the source of the variation: pass in the clock, advance the emulator's time,
  give each worker its own resource, wait for the state the caller is promised.
- **Move** the assertion to a deterministic test of the decision itself
  ([levels](../writing-tests/SKILL.md#choosing-the-level)).
- **Delete** it when it catches no realistic bug, or another test already does.

These hide a flake and do not fix it:

- a retry, or rerunning until it is green. Never accept the best of several runs;
- a longer timeout, unless you measured the real cost and the limit is too close to it;
- a `sleep` before an assertion;
- a skip, a filter, or running the file alone or with one worker;
- a looser assertion, or regenerating the expected value to match.

## 4. Prove it

Run the command that reproduced it **max(3k, 20)** times on the fixed code, all
passing. A flake that fails once in k runs has about a 5% chance of passing 3k runs by
luck. Any failure sends you back to step 2. If that many runs cost too much, narrow
the command, or say how many you ran and what rate that rules out.

## 5. Report

The test, the measured rate, the command that reproduced it, the cause with its
`path:line`, what you did and why it removes the cause, the number of clean reruns,
and what you did not check.
