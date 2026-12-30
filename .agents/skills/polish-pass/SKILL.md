---
name: polish-pass
description: Clean a finished diff before calling it done. Use when asked to polish, remove slop, or check for redundant checks, defensive code, over-engineered layers or low-value tests; when asked whether work is production grade; and on your own diff before handing it back.
---

# Polish pass

The work is done when nothing more can be removed. Read the whole diff against
`origin/tx-validation`, uncommitted work included, as if someone else wrote it, and
delete:

1. **Redundant checks.** For each guard, assertion, normalisation and fallback, name what
   fails without it. Delete it when the ledger, a validator, a type or an earlier step
   already guarantees the fact. Keep one check where outside data enters.
2. **Machinery without a trigger**: a retry, hold, stored record, status, metric or
   setting that fails [the test](../../../docs/agents/production-l2.md), and
   compatibility with anything that never shipped.
3. **Layers** with one caller, and near-copies of a function that already exists.
4. **Low-value tests**: ones that restate the implementation or that only a compiler or
   library bug could fail. Each behaviour you changed keeps one test.
5. **Comments** that repeat the code, tell its history or argue with a reviewer. No
   ticket or phase labels in names, comments or test titles.
6. **Docs** that repeat the code, `--help` or another page.

Then ask of each file you touched: does it now do more than one job? If so, move the new
job into its own module. Do not split a file only to make it shorter.

In Plutarch, script size and execution cost count: drop a check that another validator
in the same transaction makes, after reading that validator.

If you cannot name what makes a check redundant, keep it and say so. Rerun the tests
that reach the change. Report net lines and what covers each deletion.
