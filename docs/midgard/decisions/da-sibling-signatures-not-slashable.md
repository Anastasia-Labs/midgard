# DA committee: signing sibling headers is not slashable

- **Status:** ACCEPTED. On-chain finding settled. Off-chain rule ruled by the
  owner on 2026-10-07 and applied (see "Off-chain rule").
- **Ticket:** C4 (#792), L1 chain-follower program (#784). C4 gates C1.
- **Question:** Does any on-chain validator or off-chain rule treat two
  content-bound commitments for sibling headers as equivocation or as
  slashable? Siblings here means the same parent but different header hashes,
  signed by the same committee member.

## On-chain finding: no

No validator compares committee signatures across headers. The only path that
takes the committee's bond is an availability timeout on a header that landed
in the state queue.

<!-- doc-links:historical -->
- **The bond has one slash.** `onchain/aiken/validators/da-bond-pool.ak:5`
  states that only an availability timeout slashes the pool. The
  `pool.Slash` branch (`:182`) requires two things. The state-queue mint
  redeemer must be `RemoveUnavailableBlockAfterTimeout`. The correction lock
  must be `Idle` (`:205`). The remaining branches are TopUp, which anyone can
  submit, and Begin/Cancel/CompleteWithdraw, which need the owner quorum.
  None of them reads a committee signature.
<!-- doc-links:historical -->
- **Attestations bind one header.** The pre-commit verifier
  (`onchain/aiken/validators/da-verifier.ak`) verifies inline quorum
  witnesses against the committed header's `attestation_message_v1`
  during `CommitBlockHeader`.
<!-- doc-links:historical -->
- **Challenges target landed, attested headers.** `TimeoutChallenge`
  (`onchain/aiken/lib/midgard/availability-challenge.ak:123`) is keyed by
  header hash. `validate_open_challenge`
  (`lib/midgard/availability-challenge-validation.ak:211`, `:262`) requires a
  state-queue node with the matching `da_commitment` for that header
  (`lib/midgard/state-queue.ak`, `validate_da_challenge_open_transition_v1`).
  A sibling that never landed has no node, so nothing can challenge it.
- **Members have no standing that evidence can remove.** The committee lives
  in the DA params datum. `da-params-governor.ak:848` ignores its redeemer and
  changes the datum only under `owner_quorum_met` (`:897`).
- **Operator slashing never reads committee signatures.** These paths slash
  operators only: `scheduler.ak:892`, `settlement.ak:273-301`, and the
  state-queue `SlashOperatorForBadState` path. In the fraud-proof families,
  `verify_ed25519_signature` checks L2 transaction witnesses, not committee
  signatures.

## Off-chain rule: equivocation is one header (owner ruling 2026-10-07)

**Ruling.** A pair of committee signatures over different header hashes is
not equivocation. Equivocation means one signer, one header hash and two
different availability commitments.

## Current committee implementation

The original evidence codec, peer signature store and retirement pins were
removed with signature gossip. The ruling still applies to signing and
retention.

- [HeldBlocks](../../../demo/da-committee-node/src/store/held-blocks.ts)
  serializes writes. Two headers sharing a parent can both be held and
  signed. A second hold for the same header returns the stored signature
  for an identical commitment and refuses a different commitment.
- [Backfill](../../../demo/da-committee-node/src/member/backfill.ts)
  can replace a conflicting hold once the landed commitment is final.
  Restoring the landed data produces no new signature.
- [Retention](../../../demo/da-committee-node/src/l1/block-retention.ts)
  settles each header independently. A signed sibling stays available
  until it can no longer land. A landed header stays available through
  its retention horizon and while a live queue row still needs it.
  Withholding its bytes through an availability timeout can cost the
  committee its pooled bond.

## Evidence

- [Concurrent and repeated holds](../../../demo/da-committee-node/tests/held-blocks.hold.test.ts)
  exercise signing once, a conflicting commitment, restart and recovery
  without signing.
- [The fork simulation](../../../demo/da-committee-node/tests/l1-follower/fork-sim.sqlite.test.ts)
  signs siblings on different forks and exercises rollbacks and finality.
- [The sibling emulator](../../../demo/mg-sequencer/tests/da-sibling-signature-emulator.test.ts)
  checks that a signature for B fails local verification against A.
  The challenge validator rejects B's commitment on A's landed node.
  A can merge with the bond intact, while withholding A's data through
  the deadline triggers the timeout slash.
