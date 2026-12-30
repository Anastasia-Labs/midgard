---
name: fixing-flaky-tests
description: Find and fix the cause of a Midgard test that fails only sometimes, or only in CI, and prove the fix with enough reruns. Use before raising a timeout, adding a retry or skipping a test, and when someone says a failure is a flake or that one is fixed.
---

# Fixing flaky tests

**A flake is a product bug until shown otherwise.** The same race can happen in
production, so read the code under test before the test.

1. **Measure.** Count failures out of runs. Failing on every run since a commit is a
   regression; failing only on one machine is an environment difference. The same commit
   failing and then passing in CI is the best evidence of a flake.
2. **Reproduce**, starting from the single test and widening to its file, CI's settings,
   the package, then a loaded machine:

   ```sh
   node .agents/skills/fixing-flaky-tests/scripts/rerun.mjs --times 20 --k <k> -- <command...>
   ```

   `--k` is the measured rate, one failure in about k runs.

3. **Explain** in one sentence which line makes the result depend on timing, order, load
   or environment. Compare it with
   [the usual causes](references/midgard-flake-sources.md). If you cannot, report "cause
   not found" and do not apply a fix you cannot explain.
4. **Fix** the source of the variation, move the assertion to a deterministic test, or
   delete a test that catches no realistic bug.
5. **Prove** it: max(3k, 20) passes in a row of the command that reproduced it. Fewer
   runs rule out less; say what you ran.

A retry, a longer timeout, a sleep, a skip, one worker or a looser assertion hides a
flake. Raise a timeout only when you measured the real cost and the limit is too close.
