---
name: polish-pass
description: Clean a finished diff before calling it done. Use when asked to polish, remove slop, or check for redundant checks, defensive code, over-engineered layers or low value tests; when asked whether work is production grade; and on your own diff before every hand-back. Covers TypeScript, Plutarch, tests and docs.
---

# Polish pass

The work is done when nothing more can be removed. Read the whole diff
(`git diff origin/tx-validation...HEAD` plus uncommitted work) as if someone
else wrote it, and delete.

1. **Redundant checks.** For every guard, assertion, normalisation and fallback,
   name what fails without it. Delete it when the ledger, a validator, a type,
   the parser at the boundary or an earlier step in the same call path already
   guarantees the fact. Keep exactly one check where outside data enters: user
   input, L1 data, peers, files, the database, the command line.
2. **Machinery without a trigger.** Delete a retry, hold, stored record, status,
   metric, option or alert that has no realistic trigger and no protocol failure
   it alone prevents ([the test](../../../docs/agents/production-l2.md)). Delete
   compatibility with anything that never shipped.
3. **Layers.** Inline a wrapper, factory, interface or options object with one
   caller. Reuse a helper that already exists; search before keeping a new one.
   A second near-copy of a function is a defect.
4. **Low-value tests.** Delete a test that restates the implementation, asserts
   source text, constants or counts, mocks our own modules, or could only fail if
   the compiler or a library broke. Fold several that catch the same bug into one.
   Every behaviour you changed still needs one test that would fail without it.
5. **Files.** Say in one sentence what each touched file is for. If the sentence
   needs "and", the new code belongs elsewhere. Do not split a file only to make
   it shorter.
6. **Comments and names.** Delete comments that repeat the code, tell its history
   or argue with a reviewer. Keep the ones that give a reason the code cannot. No
   ticket, goal or ruling labels in names, comments or test titles. Leave no
   debug output, scratch files or commented-out code.
7. **Docs.** Delete what the code, `--help` or another page already says. Check
   that every command and path that remains exists.

In Plutarch, script size and execution cost count too: drop a check that another
validator in the same transaction already enforces, after reading that validator.

Do not delete a check you cannot trace. If you cannot name what makes it
redundant, keep it and say so.

Afterwards, run the tests that reach what you changed:

```bash
node scripts/contrib.mjs test --package <name> --changed origin/tx-validation
```

Report net lines, what you deleted and what covers each deletion, and anything
you left because you could not prove it redundant. If there was nothing to
delete, say which files you read.
