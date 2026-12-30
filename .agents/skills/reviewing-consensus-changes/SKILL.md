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

Follow the trace in the code yourself: find the real caller and the earlier check that
may already refuse the input. Confirm, downgrade or reject with a reason. A wrong
finding that gets fixed is a new defect.

## 4. Fix the whole class

- Search the sibling families, twin code and the other arm for the same mistake.
- Add one regression test at the cheapest level, and see it fail with the bug put back
  ([`contrib mutate`](../../../docs/agents/contrib.md#mutation-checks), or a scratch copy
  for Plutarch).
- A refusal test fails at the check it names, beside an accepted transaction that differs
  in one field.
- If behaviour should not change, compare blueprints with
  `.agents/skills/splitting-oversized-modules/scripts/compare-blueprint-hashes.mjs`.

## 5. Have the fixes read once more, then stop

A fix can move a defect instead of closing it. For each finding, say whether it is
closed, moved or open. Start another round only if a fix changed the design.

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

Name the unverified link of a plausible finding. The report also says how each fix was
shown to work, what stays open, and what was not checked.
