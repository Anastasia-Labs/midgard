---
name: writing-tests
description: Decide whether a Midgard test should exist, put it at the cheapest level that catches the bug, and make sure it can fail. Use before adding, changing or deleting a test, when fixing a bug, when a test looks low value, and when a green result has to be trusted.
---

# Writing tests

**Test what a caller can observe.** Call the public entry point and check what it
returns, stores, submits or refuses. A test that restates the implementation is
deleted.

That rules out asserting source text, configuration text, a count of our own files
or exports, a constant copied from the code, or a value turned into a string; and
mocking or spying on our own modules. Replace only what is outside the process: the
network, the clock, a remote service. A test that breaks when the code is
reorganised without changing behaviour is testing the wrong thing.

**You own the tests.** When you meet one that is low value, delete it or fold it into
a neighbour, and say so in your report. Do not ask first. "This change needs no new
test" is a good answer when an existing test already fails without the change.

## Before writing one

1. **What realistic bug does it catch that no existing test catches?** Name the
   behaviour and the input that breaks it. "Coverage" is not an answer. If you cannot
   name one, do not write the test.
2. **Can it be a case in an existing test?** Search first, then add a row to a table,
   a vector to a golden file, or a refusal next to its accepted twin. Start a new file
   only when the setup or the subject is different.

## Fixing a bug

Write the test first, run it against the unfixed code and see it fail for the reason
you expect. Then fix, and see it pass. If the fix came first, put the bug back with
[`contrib mutate`](../../../docs/agents/contrib.md#mutation-checks). Do not use
`git checkout` or `git stash` for this in a tree someone else may be using.

## Choosing the level

Each level costs roughly ten times the one above it. When behaviour can be reached
only through a database or a devnet, pull the decision into a pure function and test
that; go down the table only when the bug is in how the parts fit together.

| Level              | Catches                                                         | Where                                                                                   |
| ------------------ | --------------------------------------------------------------- | --------------------------------------------------------------------------------------- |
| 1. Plutarch unit   | one validator or library rule                                   | `onchain/plutarch/tests`                                                                |
| 2. TypeScript unit | codecs, parsers, decisions, pure parts of builders              | the package that owns the logic                                                         |
| 3. Golden vectors  | two implementations encoding the same value differently         | a `fixtures:<name>:check` script                                                        |
| 4. Emulator        | the deployed validator accepting or refusing a real transaction | `*-emulator*.test.ts` in the package that builds it                                     |
| 5. Postgres        | stored state, schema, recovery after a restart                  | `demo/mg-sequencer/tests`                                                               |
| 6. Devnet, Preprod | services working together                                       | [devnet](../running-the-devnet/SKILL.md), [Preprod](../midgard-e2e-acceptance/SKILL.md) |

Commands, prerequisites and what a pass does not prove are in
[references/test-levels.md](references/test-levels.md).

## Contracts are tested in both directions

- One transaction is accepted, and one that differs in a single field is refused. The
  accepted twin shows that nothing else is wrong with the refused one.
- The refusal must come from the script. A builder error, a balancing failure or an
  expired validity range proves nothing. Use `expectOnchainRefusal`
  (`demo/midgard-fault-proofs/tests/support/emulator/expect-onchain-refusal.ts`) or
  match the script failure itself.
- Remove the check under test and see the refusal test go red.
- For a fault proof, the real fault is proven, and the same steps against an honest
  block are refused.
- Do not replace the thing you are testing: an always-succeeds script, a raised limit
  or a branch only tests take proves nothing about the real one.

## Traps that make a green result meaningless

- **Nothing ran.** A tasty `-p` or Vitest `-t` pattern that matches nothing exits 0.
  Read the number of tests that passed. `contrib test` fails in this case.
- **The exit status is not the test's.** `cmd | tail` reports `tail`. Use
  `set -o pipefail`.
- **The expected value comes from the code under test**, or the fixture was built by
  it. Take it from the specification, the other language or a hand calculation.
- **Both sides drift together.** Two implementations compared only with each other can
  both be wrong. Pin the absolute value too.
- **The empty case passes.** `every`, `arrayContaining` and loops over the result all
  succeed on an empty list. Assert the members.
- **A vague failure.** A bare `toThrow()` accepts any error. Match the code or message
  the caller relies on.
- **The fake answers something the real service never sends.** Copy a real response,
  including the fields it leaves out.
- **Inputs production never sends**, or only an empty or one-element input. Use a
  realistic one, and the exact limit plus one over it, computed from the same formula
  as the code.
- **Old build output.** A test that starts a built program reads `dist`, not source.
  `contrib test` rebuilds it; a raw Vitest run may not.
- **It skipped itself** because something was missing. A required test fails instead.

## Time and fees in emulator tests

- Write every time as an offset from `emulator.now()`, and create the Lucid instance
  before advancing the clock. A start before that instance existed is refused as "too
  far in the past".
- Always complete with `localUPLCEval: true`. Otherwise the emulator runs no script at
  all.
- Where a validator checks an exact fee, build without a Lucid change output
  (`demo/midgard-sdk/src/operator-lifecycle/exact-fee.ts`).

A test that fails only sometimes: [fixing-flaky-tests](../fixing-flaky-tests/SKILL.md).

## Reporting

For each test you added or changed: the bug it catches, the command and the number
that ran. For each one you deleted: what covers the behaviour now, or that nothing
needed to.
