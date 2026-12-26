# Commits are gated by the correction lock, not by the queue head

Status: Accepted by the owner (2026-12-07). The change is implemented in
`9b83d8519` (2026-12-06). This record was written on 2026-12-07 from the code,
after the fact; the commit carried no decision record. It replaces the
head-based append fence, which was introduced in `3e3090aa1` (2026-08-31) and
also had none.

Related:

- [Modular DA backend](modular-da-backend.md): availability challenges and
  timeout removal apply to any node in the state queue, not only the head.
- [State queue invariants](../../../.agents/skills/reviewing-consensus-changes/references/invariants-state-queue.md),
  entry SQ12.
- `technical-spec/3-consensus-protocol/4-state-queue.tex`, "Current
  representation and authorization".

## Context

Until `9b83d8519`, `CommitBlockHeader` took the confirmed-state root and the
queue head (the oldest unmerged block) as reference inputs and refused to
append when the head carried proven fraud or an open availability challenge
(`Challenged`). The stated reason was that a block appended behind such a head
could be built on data nobody can check.

That fence had two costs and one gap:

- **Commits and merges could not share an L1 block.** A merge spends the root
  and the head. Every commit referenced both, so a landed merge invalidated
  every commit in flight. The sequencer serialized the two behind one L1
  control-plane lease.
- **It read only the head.** Since the modular DA decision, a challenge, a
  timeout removal and a fraud marker can sit on any node. Appends behind a
  challenged or fraud-marked block that was not the head were already
  accepted, so the protocol already had to be safe with them.
- **Anyone could freeze commits.** Whoever posted a challenger bond against
  the head stopped every commit until the challenge closed or timed out, up
  to the full response window (48 hours on the public profiles).

Commits already had to reference the `Idle` correction lock before this
change.

The change shipped with the fix for the 10,000-block queue deadlock. The
deadlock fix did not need it. It was made for throughput.

## Decision

`CommitBlockHeader` appends behind the last element of the queue and takes no
root or head reference input. Its redeemer loses the two index fields that
named them. The on-chain conditions for an append are:

- a reference to the correction lock in state `Idle`;
- a valid append behind the last element, with the header bound to it;
- the scheduler's appointed operator, signing, with its bond hold updated;
- the DA verifier's check of the new node's `da_commitment`;
- a new node with no proven fraud and no availability challenge.

Merge is unchanged: it refuses a head that is `Challenged` or carries proven
fraud, requires maturity, and references the `Idle` correction lock.

Off-chain, an honest sequencer skips its commit while any live queue node
carries proven fraud (`decideCommitPipelineAttempt` returns
`proven_fraud_present`, in
`demo/mg-sequencer/src/fibers/block-commitment.should-skip-for-detailed-scheduler-due-work.ts`).
The operator strike facts treat proven fraud or a locked correction lock as
halting appends, and no longer treat a `Challenged` head that way
(`demo/mg-sequencer/src/l1-operator-set/strike-facts.ts`). Both are node
policy. No validator enforces them.

## Why finality and funds stay safe

- **Nothing behind a bad block can merge.** Merge is first-in-first-out and
  refuses a `Challenged` or fraud-marked head, so every block behind one
  waits for it to be published or removed.
- **A removal stops appends as soon as it starts.** The first removal
  transaction spends the correction lock. Commits already built against the
  `Idle` lock become invalid, and rebuilt ones read `Locked` and are refused.
  The lock returns to `Idle` only with the last removal.
- **Commits cannot starve a removal.** A commit spends the last element. A
  removal spends the target and its immediate successor, or the target and
  its predecessor when the target is last. The two collide only while the
  target has at most one block after it, so appends can win that race at most
  twice. Each win costs the appending operator a block that will be removed.
- **Removal takes every block after the target.** A fraud removal slashes the
  operators of those blocks, except under a validation-trace conviction
  (SQ13). An availability-timeout removal does not slash them.
- **The fraud window still closes before maturity.** Profile validation
  requires the challenge window, the maximum validity range and the full
  response window to fit before block maturity on the public and interactive
  emulator profiles (`config/deployments/README.md`). A later block matures
  from its own later commit time.

## Consequences

- **A `Challenged` head no longer freezes block production.** Commits
  continue. If the challenge times out, every block committed behind the
  target in the meantime is removed with it, so the L2 rollback is deeper
  than it would have been under the fence. The removal is one transaction per
  block, and commits and merges wait until it finishes.
- **A fraud-marked block can gain successors until its removal takes the
  lock.** The validator accepts them. An honest sequencer does not produce
  them. A block appended in that window is removed, and its operator slashed
  unless the conviction is a validation-trace one.
- **One protection is gone.** Under the fence, a commit in flight when a
  fraud marker landed on the head failed on its reference input. Now it can
  land, and its operator is slashable as a descendant. This reaches only an
  operator that built on a block it had not validated.
- **Commits and merges land in the same L1 block.** The merge fiber no longer
  takes the L1 control-plane lease.
- **Deployments are not compatible.** The state-queue script hash and the
  commit redeemer changed, so the change needs a fresh deployment.

## Alternatives

- **Keep the fence and keep serializing.** At the production commit interval
  of fifteen minutes, a commit rarely meets a merge. The contention matters
  when blocks fill and commit immediately. This keeps the freeze on a
  `Challenged` head.
- **Extend the fence to every node.** A validator cannot check every queue
  node without reading the whole queue, which is unbounded.

## Not verified

<!-- doc-links:historical -->
- No mutant was run against the lock check in the commit arm. The refusing
  test is `state_queue_commit_rejects_locked_correction_lock`, and the
  accepting control behind a `Challenged` head is
  `state_queue_commit_accepts_node_anchor_behind_challenged_head`
  (`onchain/aiken/validators/state-queue-commit.test.ak`).
- `preprod-testing` and `local-devnet-testing` are exempt from the
  fit-before-maturity rule, as they were before this change.
- The safety argument above was reasoned from the validators.
  `demo/midgard-sdk/tests/state-queue.concurrent-and-lock-emulator.test.ts`
  lands a commit and a merge in one block, appends behind a `Challenged`
  head, and shows a commit refused once a fraud removal has locked the
  correction lock. It does not run an availability-timeout removal over
  blocks appended behind the target, and it does not test the bound on the
  race between commits and the first removal.
