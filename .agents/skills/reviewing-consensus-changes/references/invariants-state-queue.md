# State queue invariants

Scope: `onchain/plutarch/src/Midgard/Validators/StateQueue.hs`,
`onchain/plutarch/src/Midgard/Validators/StateQueueYields/`,
the removal and merge tests in `onchain/plutarch/tests/Validators/StateQueueYields/`,
and the operator-directory arms the removal path calls into.

Each entry gives the rule, where it is enforced, and a status:

- **VERIFIED**: the code site and at least one refusing test were read when
  the entry was written. Re-read the named symbol or test before relying on
  it.
- **PARTIAL**: the code site was read, but a test or part of the rule is
  missing. The missing part is named.

Entries cite files, symbols and test titles, not line numbers.

## SQ1. A node's block time is the commit's inclusive upper bound

Status: VERIFIED.

Rule: a committed node's `block_time` equals the inclusive upper bound of the
commit transaction's validity range, and the header's interval ends no later:

- R1: `block_time` equals the inclusive upper bound, and
  `start_time < end_time <= block_time`;
- R2: a header with L2 transactions has `end_time == block_time`; an
  event-only catch-up block may end earlier;
- R3: `slot_to_posix_time_v1(block_slot) + slot_length - 1 == block_time`,
  under the slot mapping the commit yield is parameterised with, so the
  hashed header names its commit time.

`block_time` is fixed at commit: every arm that continues a node pins it.
Maturity, the attestation timeout and the fraud-record window run from
`block_time`, not `end_time`.

Enforced: `onchain/plutarch/src/Midgard/Validators/StateQueueYields/Commit.hs`
`[plutarch-test: Validators/StateQueueYields/Commit]`. The boundary tests accept
a normal block and an event-only catch-up block, and refuse a backdated or
future `block_time`, an end after `block_time`, a non-advancing interval, an L2
block ending before `block_time`, a `block_slot` that disagrees and a
`block_time` inside a slot.

Easy to miss when an off-chain change edits the commit arm: deleting the
equality leaves every off-chain test green.

## SQ2. The node key is the hash of the serialised header

Status: VERIFIED.

Rule: a state-queue node's key is `blake2b_224` of the serialised header, and
the header is a valid V1 header.

Enforced: once, at commit (`onchain/plutarch/src/Midgard/Validators/StateQueueYields/Commit.hs`),
the only arm that mints a block NFT. Every other
arm that outputs a node keeps its NFT and header (append and remove anchors,
DA Open/Close, the completed-fraud record), so readers take the authenticated
header as it is and do not re-hash it
`[plutarch-test: Validators/StateQueueYields/Commit]` and
`[plutarch-test: Validators/StateQueue]`.
A header that arrives in a redeemer is not authenticated by this, and its
re-hash stays.

Blind spot: a new arm that rewrites a node's header, or mints a block NFT
outside the commit, breaks every reader at once; check that any new
node-output arm keeps the header and NFT.

## SQ3. Appends continue the previous head exactly

Status: VERIFIED.

Rule: an appended header carries the previous head's hash, its UTxO root and a
`start_time` equal to the previous `end_time`. The new header is held to V1
by SQ2, so the genesis protocol sentinel is never copied into an ordinary
header.

Enforced: `onchain/plutarch/src/Midgard/Validators/StateQueueYields/Commit.hs`
`[plutarch-test: Validators/StateQueueYields/Commit]`.

## SQ4. Merge takes only a matured, available, unproven head

Status: PARTIAL (merge refusals for DA status and the correction lock are
tested only off-chain).

Rule: merge consumes only the head that has matured, whose DA status is
unchallenged (`None`) or `Published`, and whose `proven_fraud` marker is `None`.
When the merged header carries withdrawals or forced transaction orders
(`withdrawals_root != empty || forced_transactions_root != empty`), the merge
must supply `Some(MmrAppendWitness)` and advance
`ConfirmedState.{event_blocks_count, mmr_root}` via `mmr_append`; otherwise
(pure-L2 or deposit-only blocks) `mmr_append_witness` must be `None` and both
MMR fields stay unchanged. During the short producer-priority window
`[block_time + block_maturity_duration_v1, block_time + block_maturity_duration_v1 + producer_merge_priority_duration_v1)`,
only the committing block producer (`header.operator_vkey`) may merge the block
(reclaiming its own min-UTxO naturally in transaction change); at or after
`block_time + block_maturity_duration_v1 + producer_merge_priority_duration_v1`,
anyone may merge permissionlessly without a reimbursement output and keep the
consumed block node's ADA as a fee and liveness bounty. When
`header.total_fees > 0`, the merge must also supply `Some(FeeCreditApproach)`
to credit `header.total_fees` to `header.operator_vkey`'s `fee_accounts` node
via `CreditFees` (`CreditExistingFeeAccount`) or `CreateAndCredit`
(`CreateAndCreditFeeAccount`); when `header.total_fees == 0`, `fee_credit`
must be `None`. The correction lock must be Idle.

Enforced: the merge yield in
`onchain/plutarch/src/Midgard/Validators/StateQueueYields/Merge.hs` (unproven
and matured, producer-priority window, DA status, bagged MMR
append/preservation, Idle lock)
`[plutarch-test: Validators/StateQueueYields/Merge]`. Off-chain readiness refusals:
`demo/mg-sequencer/tests/merge-readiness.test.ts`.

Easy to miss: a merge that skips `mmr_append` on a withdrawal/forced-tx block,
or allows an unsigned permissionless merger to snipe the producer's min-ADA
before `producer_merge_priority_duration_v1` elapses, or races a terminal fraud
proof (the completed-fraud marker, SQ8, closes the race).

## SQ5. Every slash names the operator of the block it removes

Status: VERIFIED.

Rule: the operator slashed by `RemoveFraudulentBlockHeader` is the operator of
the block that transaction removes. When the removed node is a descendant,
that is the descendant's own operator, which may differ from the fraud-proved
block's after scheduler rotation; the fraud proof stays bound to the anchor.

Enforced: both removal arms in
`onchain/plutarch/src/Midgard/Validators/StateQueueYields/Remove.hs` decode the
removed node's header and require `removed_header_view.operator_vkey == fraudulent_operator`:
descendant removal and last fraudulent block removal.
`fraudulent_operator` is a redeemer field, and the slashing arms require the
operator-directory redeemer's `slashed_operator` to equal it
(`onchain/plutarch/src/Midgard/Lib/OperatorDirectory.hs`).

Pinned in `onchain/plutarch/tests/Validators/StateQueueYields/RemoveFraudulent.hs`
`[plutarch-test: Validators/StateQueueYields/RemoveFraudulent]`.

Review action: a change to either removal arm or to the slashing path keeps the
operator taken from the removed node's own header.

## SQ6. The prover reward is exact and paid once per bond

Status: VERIFIED.

Rule: the arm that consumes an operator bond pays exactly
`env.fraud_prover_reward` to the prover named in the fraud-proof datum. The
already-slashed arm and the validation-trace descendant exemption pay nothing.

Enforced: the shared `pbountyRoutingIsExactV1`
(`onchain/plutarch/src/Midgard/Lib/OperatorDirectory.hs`, also used by the
duplicate-registration slash) on the bond-consuming arms of
`onchain/plutarch/src/Midgard/Validators/StateQueueYields/Remove.hs`, and
no-reward checks on the already-slashed and exemption arms
`[plutarch-test: Validators/StateQueueYields/RemoveFraudulent]`.

The reward does not require the prover's signature (#643 item 1, open);
`bad_state_reward_routing_does_not_require_the_prover_signature` pins that.

## SQ7. Fraud-proof tokens are permanent

Status: PARTIAL (code and tests verified; no design record states the
rationale).

Rule: a fraud-proof token can never be spent. Proving fraud mints exactly one
proof token and burns exactly one computation-thread token.

Enforced: `onchain/plutarch/src/Midgard/Validators/FraudProof.hs` (spend always fails; mint shape) `[plutarch-test: Validators/FraudProof]`.

## SQ8. The completed-fraud marker is written once and blocks progress

Status: VERIFIED.

Rule: `proven_fraud` is set once, from `None`, in a transaction that either
mints the proof or cites an authenticated proof token for the same header by
reference (`m_fraud_proof_ref_input_index`), and a head carrying it can
neither be appended to nor merged. The by-reference record is pinned in
`[plutarch-test: Validators/StateQueueYields/RemoveFraudulent]` and
by the emulator suite
`demo/midgard-fault-proofs/tests/submit-init-emulator-record-completed-fraud-by-reference.test.ts`.

Enforced: `onchain/plutarch/src/Midgard/Validators/StateQueue.hs` (which
requires `None` before and `Some(proof_asset)` after), the append guard in
`onchain/plutarch/src/Midgard/Validators/StateQueueYields/Commit.hs`, and the
merge guard in `onchain/plutarch/src/Midgard/Validators/StateQueueYields/Merge.hs`
`[plutarch-test: Validators/StateQueueYields/RemoveFraudulent]`.

## SQ9. Cross-validator redeemer lookups use the right purpose

Status: PARTIAL (no test would fail on a wrong purpose).

Rule: a validator reading another script's redeemer looks it up under that
script's actual purpose; `CommitBlockHeader` is a Mint redeemer.

Enforced: `[review]`.

## SQ10. Every state-queue element output carries no reference script

Status: VERIFIED (code and tests re-read at the cited lines as of
2026-09-28).

Rule: every block node and the confirmed-state root is created with
`reference_script == None`, and every arm that continues one pins `None`
again, so by induction no element ever carries a script. It matters because
`validate_completed_fraud_record` requires `None` on the fraud node, before
and after: a node carrying a script made fraud unprovable, and the fraudulent
block would merge.

Enforced: the no-reference-script check on element outputs in
`onchain/plutarch/src/Midgard/Validators/StateQueue.hs` and
`onchain/plutarch/src/Midgard/Validators/StateQueueYields/{Commit,Merge,Remove}.hs`:
creation (`InitV1` genesis root and the commit arm's new node), continuation
(commit anchor, merge root, fraud/unattested/unavailable removals, and DA
Open/Close), and the completed-fraud record all pin `reference_script == None`.
Refused in `[plutarch-test: Validators/StateQueueYields/Commit]`,
`[plutarch-test: Validators/StateQueueYields/Merge]`,
`[plutarch-test: Validators/StateQueueYields/RemoveFraudulent]`,
`[plutarch-test: Validators/StateQueueYields/RemoveUnavailable]`, and
`[plutarch-test: Validators/StateQueue]`.

Review action: a new arm that creates or continues an element must call the
predicate `[review]`.

## SQ11. State-queue node lovelace is unconstrained, and a committed header has a bounded width

Status: VERIFIED.

Rule: state-queue elements (root and block nodes) carry no script-enforced
lovelace floor or anchor-lovelace retention check. Operators commit block nodes
at Cardano's natural ledger min-UTxO, and any later commit link, DA
availability challenge open (`onchain/plutarch/src/Midgard/Validators/StateQueue.hs`
and `onchain/plutarch/src/Midgard/Validators/AvailabilityChallengeYields/Open.hs`),
or completed-fraud record may top up
whatever min-UTxO delta the larger datum requires while preserving the element's
single authenticated NFT and zero foreign native tokens (`linked_list` element
authentication).

Width: header width bounds in
`onchain/plutarch/src/Midgard/Validators/StateQueueYields/Commit.hs`
require a 32-byte `utxos_root` and `min_fee_a`, `min_fee_b`, and `total_fees`
below `2^64`, so an operator cannot bloat
a committed header datum with oversized integers or roots. `block_slot` is bounded
by R3 instead (SQ1): it must name the commit's slot. Tests
`[plutarch-test: Validators/StateQueueYields/Commit]`,
`[plutarch-test: Validators/AvailabilityChallengeYields]`, and
`demo/mg-sequencer/tests/state-queue-node-floor-challenge-emulator.test.ts`:
free node/anchor lovelace on commit, challenger node top-up on Open, and header
width bounds.

Review action: do not re-introduce hardcoded ADA floors on state-queue nodes;
a new header field needs a width bound in the commit arm `[review]`.

## SQ12. Append is gated by correction_lock == Idle (no root/head append fence)

Status: VERIFIED (code and both tests below re-read on 2026-12-07; no mutant
was run against the lock check). Decision:
[commits are gated by the correction lock](../../../../docs/midgard/decisions/state-queue-append-fence-removal.md).

Rule: `CommitBlockHeader` appends behind the current tail without referencing
the confirmed-state root or the queue head, so tail commits and head merges
execute concurrently in the same L1 block. On-chain commit gating is:

- `correction_lock == Idle` (an active fraud or unavailable-head removal sweep
  blocks appends until the sweep completes);
- valid tail anchor, scheduler appointment, active-operator reference input, and
  inline pre-commit DA proof.

A `Challenged` head does not block appends on-chain (if an availability
challenge times out, removal acquires `correction_lock` and prunes descendants
without slashing their operators). Honest sequencers also skip commits off-chain
whenever any live queue node carries `proven_fraud != None` (`hasProvenFraud`) to
avoid appending slashable `SQ5` descendants before removal acquires
`correction_lock`.

Enforced: `onchain/plutarch/src/Midgard/Validators/StateQueueYields/Commit.hs` checks
`correction_lock == Idle` without taking root or head reference inputs. Pinned in
`onchain/plutarch/tests/Validators/StateQueueYields/Commit.hs`
`[plutarch-test: Validators/StateQueueYields/Commit]`.

## SQ13. A validation-trace conviction prunes its descendants without slashing them

Status: PARTIAL (code and tests read at the cited lines; the emulator pairs
below are the refusing transactions; the double-conviction residual is
open).

Rule: when the authenticated fraud-proof token's 4-byte category prefix is
`00000006` (validation-trace dispute), every descendant removed with
`RemoveFraudulentBlocksLink` takes `DescendantOfValidationTraceConviction`.
The arm consumes no bond, burns no directory node and pays no reward. The
exemption is mandatory: under that prefix the link refuses
`SlashActiveOperator` and `SlashRetiredOperator`; `OperatorAlreadySlashed`
stays valid. Every other category refuses the exemption, and
`RemoveLastFraudulentBlock` refuses it under every category, so the convicted
block's own operator is always slashed.

Enforced:

- `onchain/plutarch/src/Midgard/Validators/StateQueueYields/Remove.hs` checks
  slashing approach admission after the header equality. The prefix is read
  only from the asset name of the token under the fraud-proof policy parameter
  (`onchain/plutarch/src/Midgard/Validators/FraudProofCatalogue.hs`).
  The arm itself enforces no fraud-prover reward output, as
  `OperatorAlreadySlashed` does. The check stays although neither arm consumes
  a bond: a directory spend in the same transaction that releases a bond
  (`SlashDuplicateOperator`, which pays its own claimant, or
  `RecoverOperatorBond`) could otherwise fund an output of the reward's exact
  shape to the prover. Because those slashes pay their claimant an exact
  reward-shaped bounty, one whose claimant is the fraud prover cannot share a
  transaction with an exempt or already-slashed removal; the two go through as
  separate transactions
  `[plutarch-test: Validators/StateQueueYields/RemoveFraudulent]`.
- The operator directory's `SlashOperatorForBadState` reads the state-queue
  redeemer's `slashing_approach` and requires its own slash arm
  (`onchain/plutarch/src/Midgard/Lib/OperatorDirectory.hs`), so a directory
  slash is never paired with a removal whose arm slashes nothing.
- Refused `[plutarch-test: Validators/StateQueueYields/RemoveFraudulent]`:
  exemption required for validation-trace descendants, refused for other
  categories and for the convicted block itself, directory slash arm matching,
  and 4-byte prefix extraction.
- Refused in built transactions `[runtime: expectOnchainRefusal]`:
  `demo/midgard-fault-proofs/tests/submit-init-emulator-validation-trace-descendant-exemption.test.ts`,
  each refusal paired with the transaction that verifies from the same
  queue state. Red-checked on scratch builds: removing the admission call
  turns B4 and B2 red, admitting the exemption on the convicted block turns
  B6 red, and removing the directory call turns B5 red. B8 and the
  already-slashed removal add an exact reward-shaped output to an exempt
  prune and to an `OperatorAlreadySlashed` removal; both are refused at
  `no_output_pays_fraud_prover_reward_v1`, and both go red on a scratch
  build without that check in arms 2c and 2d.
- Exemption keyed on the removed header's operator
  `[runtime: expectOnchainRefusal]`:
  `demo/midgard-fault-proofs/tests/submit-init-emulator-validation-trace-rotated-descendants.test.ts`.
  Successors committed by a second operator after the scheduler rotated
  are pruned unslashed with that operator's node and bond intact, slashing
  them is refused, and the convicted block's removal slashes its own
  operator and pays the prover.

Review action: a new `SlashingApproach` arm, or a new directory caller of
`slash_fraudulent_operator_and_get_info`, must say which removals it admits
and which directory it matches `[review]`.

## Miss patterns in this subtree

- A check present in one arm and missing from its sibling (SQ9): each
  arm reads correctly on its own.
- A consensus check deleted inside an unrelated change, such as an off-chain
  PR (SQ1): nobody reviews it as a consensus change.
- "Trust the other validator's redeemer" with no equality on the other side
  (SQ4's redeemer roots): each side assumes the other checks.
- Tests that collect nothing or leave a mutant alive (SQ1): they look green.
- An on-chain invariant tested only off-chain (SQ4).
- A spec sentence that contradicts the enforced code (SQ12).
