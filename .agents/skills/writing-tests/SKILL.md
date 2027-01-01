---
name: writing-tests
description: Decide whether a Midgard test should exist, put it at the cheapest level that catches the bug, and make sure it can fail. Use before adding, changing or deleting a test, when fixing a bug, when a test looks low value, and when a green result has to be trusted.
---

# Writing tests

**Test what a caller can observe.** Never assert source or configuration text, counts
of our own files or exports, or a constant copied from the code. Never mock or spy on
our own modules; replace only the network, the clock or a remote service.

**You own the tests.** Delete a low-value one or fold it into a neighbour without
asking, and say so in the report.

**Before writing one**, name the realistic bug it catches that no existing test does. If
you cannot, do not write it. Prefer a new case in an existing test to a new file.

**For a bug**, see the test fail on the unfixed code first. If the fix came first, put
the bug back with [`contrib mutate`](../../../docs/agents/contrib.md#mutation-checks),
not with `git stash` or `git checkout`.

## The cheapest level that catches it

1. **Plutarch unit** (`onchain/plutarch/tests`): one validator or library rule.
2. **TypeScript unit**, in the package that owns the logic. In `demo/mg-sequencer` every
   run also pays for a database and a native build.
3. **Golden vectors** (`fixtures:<name>:check`): two implementations encoding one value.
4. **Emulator** (`*-emulator*.test.ts`): the real validator accepting or refusing a
   transaction.
5. **Postgres** (`demo/mg-sequencer/tests`): stored state and recovery.
6. **Devnet or Preprod**: only for services working together. A bug found there gets a
   test at a lower level.

If a decision is reachable only through a database or a devnet, move it into a pure
function and test that.

## Contracts: both directions

- Pair each refused transaction with an accepted one that differs in a single field.
- The refusal must come from the script. A builder error or an expired validity range
  proves nothing. Use `expectOnchainRefusal`
  (`demo/midgard-fault-proofs/tests/support/emulator/expect-onchain-refusal.ts`).
- A real fault is proven, and the same steps against an honest block are refused.
- Cover the largest shape the protocol allows.
- Never use an always-succeeds script or a raised limit for the thing under test.

Emulator traps: write times as offsets from `emulator.now()`; create every Lucid
instance before you advance the clock; always complete with `localUPLCEval: true`, or no
script runs; where a validator checks an exact fee, build without a Lucid change output
(`demo/midgard-sdk/src/operator-lifecycle/exact-fee.ts`).

## Green that means nothing

- A tasty `-p` or raw Vitest `-t` pattern that matches nothing exits 0. Read the count.
- `cmd | tail` hides the exit status.
- The expected value came from the code under test, or both implementations drifted
  together.
- `every` and loops succeed on an empty list. A bare `toThrow()` accepts any error.
- The test starts a built program and `dist` is old. `contrib test` rebuilds it.
