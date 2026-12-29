---
name: reviewing-consensus-changes
description: Independent review of consensus-critical Midgard code for defects and for excess. Use before committing a change to onchain/plutarch, a fraud-proof family, the state queue, DA, deposits, withdrawals, watcher adjudication or a canonical codec, and when deciding whether a review finding is real.
---

# Reviewing consensus changes

Look for two things with equal weight: a way for someone else to make the
protocol accept a wrong result or stop moving, and code that should not be there.
Argue from what an input can reach, not from how likely it is; anyone but us may
choose it. A failure only we can cause, whose cost is a fee, is not a finding.

It applies to `onchain/plutarch/src` and `onchain/plutarch/app`; the state queue,
scheduler, operator directory, DA, deposit, withdrawal and reserve code in
`demo/midgard-sdk/src`; `demo/midgard-fault-proofs`; `demo/midgard-core/src/codec`;
and the watcher's `fault-proofs` and `verification` directories in
`demo/mg-challenger/src`.

## 1. Frame it

Take the full diff against `git merge-base HEAD origin/tx-validation`, uncommitted
work included. Pick the invariants files for the parts it touches:

| Part                                  | File                                                                |
| ------------------------------------- | ------------------------------------------------------------------- |
| State queue: commit, merge, removal   | [invariants-state-queue.md](references/invariants-state-queue.md)   |
| Fraud-proof families, thread, SDK     | [invariants-fraud-proofs.md](references/invariants-fraud-proofs.md) |
| Deposits, withdrawals, reserve, slash | [invariants-user-events.md](references/invariants-user-events.md)   |
| DA committee, bond, challenge         | [invariants-da.md](references/invariants-da.md)                     |

What one validator may take from another without re-checking is in
`onchain/plutarch/docs/cross-validator-facts.md`; what the ledger guarantees is in
`onchain/plutarch/docs/ledger-invariants.md`.

## 2. Read it with every lens

Read the final files, not the hunks: a defect usually sits where the changed code
meets code the diff does not show. Go through [every lens](references/lenses.md).

Then give the diff, the base commit, the invariants files and the lenses to a
reader who did not write the change, without the author's reasoning, earlier
findings, or why a fix is believed right.

## 3. Check each finding before acting on it

Follow the trace in the code yourself and confirm it, downgrade it or reject it
with a reason. A wrong finding that gets fixed is a new defect. Find the real
caller, and the earlier check that may already refuse the input.

A finding that asks for more code needs a traced bad outcome. If it is not a bug
fix, the owner decides.

## 4. Fix the whole class

- Search for every other place with the same mistake: sibling families, twin
  code, the other arm. Fix them together.
- Add one regression test at the cheapest level that catches it, and see it fail
  with the bug put back. For TypeScript use
  [`contrib mutate`](../../../docs/agents/contrib.md#mutation-checks); for
  Plutarch, edit a scratch copy. Never use `git stash` or `git checkout` on a tree
  someone else may be using.
- A refusal test must fail at the check it names. Pair it with an accepted
  transaction that differs in one field. In an emulator test, use
  `expectOnchainRefusal`, which rejects a failure that did not come from a script.
- If the change was meant to keep behaviour, prove it: build the blueprint before
  and after and compare with
  `.agents/skills/splitting-oversized-modules/scripts/compare-blueprint-hashes.mjs`.

## 5. Re-review the fixes once, then stop

New code is where new bugs are, and a fix can move a defect instead of closing it.
Have the fixes read once with the same inputs. For each finding, say whether it is
closed, moved (name where) or still open. Fix what remains and finish; do not
start another round unless a fix changed the design.

Run the tests that cover the change and read the counts: a tasty `-p` pattern that
matches nothing exits 0 with no tests run.

## Reporting a finding

```text
<blocker | major | minor>, <confirmed | plausible>
Where:   path:line
Defect:  one sentence
Trace:   who submits what -> each step, path:line -> the wrong outcome
Reach:   why nothing earlier refuses it
Fix:     the smallest change, or the lines to delete
```

- **blocker**: an honest block can be removed or an honest party slashed, a fraud
  cannot be proven, funds can be taken or frozen, or a validator accepts what it
  should refuse.
- **major**: liveness can be lost, a supported transaction cannot fit its limits,
  or a check cannot fail.
- **minor**: a real defect with no consequence for consensus today.

"Plausible" means one link in the trace is unverified; name it. A test-gap finding
names the regression that no existing test would catch.

The report gives the scope, the findings, one line for each lens that was clean,
how each fix was shown to work, what stays open and why, and what was not checked.
