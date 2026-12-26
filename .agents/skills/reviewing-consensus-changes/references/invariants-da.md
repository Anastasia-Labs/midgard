# Data-availability invariants: committee, attestation and challenge

Scope: `onchain/plutarch/src/Midgard/Validators/DaParamsGovernor.hs`,
`onchain/plutarch/src/Midgard/Validators/DaVerifier.hs`,
`onchain/plutarch/src/Midgard/Validators/AvailabilityChallenge.hs`,
`onchain/plutarch/src/Midgard/Validators/AvailabilityChallengeYields/`,
`onchain/plutarch/src/Midgard/Lib/Availability.hs`
and the SDK availability builders.

Status and citation conventions are as in
[invariants-state-queue.md](invariants-state-queue.md). This file covers the
governor, the pre-commit DA verifier (`onchain/plutarch/src/Midgard/Validators/DaVerifier.hs`), the pooled
committee bond at commit and at timeout, the commitment binding a challenge
record carries, and the timeout's separation from the operator directories.

## DA1. Governed thresholds never drop below two thirds

Status: VERIFIED.

Rule: for a committee or owner set of size `n >= 1`, the threshold lies in
`[ceil(2n/3), n]`, both at mint and on every continued datum.

Enforced: `governed_threshold_floor` and `valid_datum`
(`onchain/plutarch/src/Midgard/Validators/DaParamsGovernor.hs`) `[plutarch-test: Validators/DaParamsGovernor]`
(`da_params_governor_rejects_empty_owner_set`,
`da_params_governor_mint_rejects_initial_datum_below_floor`,
`da_params_governor_spend_rejects_continued_datum_below_floor`; all
fail).

Review action: a test of a private predicate does not prove the handler
calls it; the tests above drive the real spend and mint handlers.

## DA2. A committee commit proof verifies only under the current governed parameters

Status: VERIFIED.

Rule: `da_verifier.committee.withdraw` reads the authentic governed `DaParams`
reference input and verifies strictly sorted, distinct committee Ed25519
witnesses meeting `da_threshold` over `attestation_message_v1(commitment)` for
the committed header hash and `da_commitment = commitment_hash_v1(commitment)`.

Enforced: `onchain/plutarch/src/Midgard/Validators/DaVerifier.hs`
`[plutarch-test: Validators/DaVerifier]` (positive quorum checks and negative checks
for rotated committee, stale/forged params, duplicate/out-of-order signers, and
insufficient signatures).

## DA3. No stranded multi-tx attestation UTxOs exist

Status: VERIFIED (superseded by pre-commit inline verification).

Rule: pre-commit committee DA verifies inline 65-byte Ed25519 witnesses inside
the `CommitBlockHeader` transaction via `onchain/plutarch/src/Midgard/Validators/DaVerifier.hs`, removing
the multi-tx `DAAT` UTxO lifecycle and stranded-attestation rescue path.

Decision: [modular DA backend decision](../../../../docs/midgard/decisions/modular-da-backend.md).

## DA4. Availability-challenge fees are capped

Status: PARTIAL (the settle and timeout caps are tested; the open and close
caps were read but no refusing test was checked).

Rule: every availability-challenge transition pays a positive fee no larger
than its governed cap. At timeout the cap bounds only the challenger's share
`c = tx.fee - fee_part`; the slashed penalty share is burned on top of it
(DA8).

Enforced: `onchain/plutarch/src/Midgard/Validators/AvailabilityChallengeYields/` (open, settle,
close and timeout: `tx.fee > 0`, `0 <= c <= max_timeout_fee_lovelace`)
`[plutarch-test: Validators/AvailabilityChallengeYields]`
(`settle_rejects_excessive_fee`,
`settle_rejects_batched_second_tranche_fee_charge`,
`timeout_rejects_challenger_fee_one_above_the_cap`,
`..._on_an_empty_pool`, `timeout_rejects_zero_fee_on_an_empty_pool`; all fail).

## DA5. A committee block commits only while the pooled bond backs it

Status: VERIFIED.

Rule: `da_verifier.committee.withdraw` reads the authentic DA bond pool
reference input (payment credential `Script(da_bond_pool_policy_id)`, NFT
quantity 1, inline datum) and requires `Bonded` with
`lovelace_backing >= da_bond_lovelace`, where the backing excludes the pool
floor.

Enforced: `onchain/plutarch/src/Midgard/Validators/DaVerifier.hs`
`[plutarch-test: Validators/DaVerifier]` (accepts exact bond backing; refuses
under-backed, withdrawing, counterfeit, or datum-hashed pools).

Decision: the [DA bond pool decision](../../../../docs/midgard/decisions/da-committee-bond-pool.md)
and [modular DA backend decision](../../../../docs/midgard/decisions/modular-da-backend.md).

## DA6. A node's immutable `da_commitment` binds one commitment, and every challenge step presents its preimage

Status: VERIFIED.

Rule: `CommitBlockHeader` writes the immutable `da_commitment` verified by
`da_verifier` with `availability_challenge: None`. An open decodes the
commitment from its record output and requires `input_block.da_commitment ==
commitment_hash_v1(record.commitment)` and `availability_challenge == None`;
close and the correction lock's timeout path compare the node against both
`da_commitment == commitment_hash_v1(record.commitment)` and
`availability_challenge == Some(Challenged{challenge_asset_name})`.
Only `availability_challenge` may change across challenge transitions: the
node's single node NFT, address, link, header, `block_time`, `da_commitment`,
and fraud marker are carried exactly, and the node output carries no reference
script (SQ10 in [invariants-state-queue.md](invariants-state-queue.md)).
Lovelace on the continued node is unconstrained so a challenger opening against
a min-ADA node can top up whatever extra min-UTxO the larger `Challenged` datum
requires; foreign native tokens are still refused by `get_node_info`.

Enforced: `commitment_hash_v1` (`onchain/plutarch/src/Midgard/Lib/Availability.hs`,
the one copy); the shared node core `da_availability_status_transition`
(`onchain/plutarch/src/Midgard/Validators/StateQueue.hs`: single-NFT value shape and
the reference-script pin); the timeout node match
(`onchain/plutarch/src/Midgard/Validators/AvailabilityChallengeYields/Timeout.hs`)
`[plutarch-test: Validators/AvailabilityChallengeYields]`
(`availability_open_rejects_record_preimage_of_another_attested_hash`,
`close_rejects_node_challenged_under_another_commitment` and
`..._under_another_challenge`,
`timeout_rejects_node_challenged_under_another_commitment` and
`..._under_another_challenge`; all fail). The reference-script pin is
refused through Open
(`availability_open_rejects_state_queue_output_with_reference_script`, control `open_accepts_exact_distinct_inputs_outputs_and_signer`), Close (`close_rejects_state_queue_output_with_reference_script`, control `close_accepts_exact_distinct_terminal_outputs`),
and at the core (`onchain/plutarch/tests/Validators/StateQueue.hs`); all fail.

Decision: the [DA bond pool decision](../../../../docs/midgard/decisions/da-committee-bond-pool.md).

## DA7. A challenge record is authentic only at the availability address holding its token

Status: VERIFIED (code and tests re-read at the cited lines as of
2026-09-28).

Rule: open pins the record output exactly (availability address, no reference
script, `challenge_record_lovelace` plus the one minted DACH, inline datum
equal to the expected record, `opened_at` the inclusive upper bound). Settle,
close and timeout accept a record only through `authenticated_challenge_record`
(address and exact value); the correction lock's Idle acquire reads it from
the one availability-address input holding the DACH. An open lands strictly
before `node.block_time + da_challenge_window_ms_v1`.

Enforced: `onchain/plutarch/src/Midgard/Validators/AvailabilityChallengeYields/` (reader, window,
record datum); `onchain/plutarch/src/Midgard/Validators/CorrectionLock.hs`
Idle acquire `[plutarch-test: Validators/AvailabilityChallengeYields]`
(`availability_open_accepts_last_millisecond_of_challenge_window`,
`availability_open_rejects_upper_bound_at_challenge_window_end`,
`availability_open_rejects_record_at_foreign_script_address`,
`settle_rejects_record_at_foreign_address`,
`close_rejects_record_without_challenge_token`)
`[plutarch-test: Validators/CorrectionLock]`
(`correction_lock_handler_rejects_availability_acquire_with_record_at_foreign_address`, `..._with_record_without_challenge_token`; all fail).

The index-distinctness checks of open (`challenger_input_index` and
`record_output_index` against the state-queue indices), close and timeout
(record against terminal input,
pool input against record and terminal inputs, pool output against challenger
output) are implied by the address, value and token shapes each role must
have, and none can fail alone: with any one removed, every test stays green,
including the `q58_*_aliased_*` tests, whose refusals are overdetermined. They are defence in depth, as in DA5.

Decision: the [DA bond pool decision](../../../../docs/midgard/decisions/da-committee-bond-pool.md).

## DA8. A lost challenge charges the pool, up to one bond, in the timeout transaction

Status: VERIFIED (code and tests re-read at the cited lines as of
2026-09-28).

Rule: `TimeoutChallenge` spends the authentic DA bond pool at
`pool_input_index` (payment credential `Script(da_bond_pool_policy_id)`, NFT
quantity 1, inline datum). The pool input is mandatory even at zero backing,
and a `Withdrawing` pool is slashable. With the clamped backing
`max(0, lovelace - floor)`:

- `taken = min(da_bond, backing)`, `fee_part = min(penalty, taken)`,
  `payout = taken - fee_part`;
- the pool output at `pool_output_index` keeps the input's address and datum
  exactly, carries no reference script, and holds `pool_in - taken` lovelace
  plus the NFT and no other token;
- `tx.fee == fee_part + c` with `0 <= c <= max_timeout_fee_lovelace`, and `c`
  comes out of the challenger's remaining reserve;
- exactly one output pays the challenger, carrying
  `remaining - c + challenge_record_lovelace + payout` (refund and payout
  merged, D3, so a payout below min-UTxO never makes the timeout unbuildable);
- the pool input differs from the record and terminal inputs, and the pool
  output from the challenger output. These index checks are defence in depth
  (DA7): none can fail alone, because the pool input and output must carry the
  pool NFT at the pool script and the challenger output must be an exact
  enterprise ADA output.

The pool's `Slash` arm runs only beside this rule (B4, G4). It requires the
state-queue mint redeemer to be constructor 5
(`RemoveUnavailableBlockAfterTimeout`) and the correction lock to be `Idle`.
At an Idle lock that redeemer forces a DACH burn of -1
(`onchain/plutarch/src/Midgard/Validators/StateQueueYields/Remove.hs`; a `Locked` resume step mints 0), and only `TimeoutChallenge` can make it there. Open mints (never burns) and continues the node to `Challenged` (`onchain/plutarch/src/Midgard/Validators/AvailabilityChallengeYields/Open.hs`), Settle burns only a tranche token, and Close takes exactly
three inputs and two outputs and continues the node to
`Published`. The pool NFT is unique, so Slash and the yield read the
same pool output; TopUp and the three withdraw arms each contradict the
yield's value or datum equality.

Enforced: `validate_timeout_challenge`
(`onchain/plutarch/src/Midgard/Validators/AvailabilityChallengeYields/Timeout.hs`: split, fee, indices
(defence in depth), pool output, challenger output) with the pool reader
(`onchain/plutarch/src/Midgard/Validators/DaBondPool.hs`); the pool `Slash` arm
(`onchain/plutarch/src/Midgard/Validators/DaBondPool.hs`, constructor 5, Idle lock) `[plutarch-test: Validators/AvailabilityChallengeYields]`. Accepted with
exact amounts: `timeout_accepts_full_pool_slash_with_the_penalty_as_the_fee` and `timeout_accepts_*` (above one bond, partial,
below the penalty, empty pool, dust payout, `Withdrawing` keeping
`unlock_at`, `c` at the cap). Refused, all fail:
`timeout_rejects_without_pool_input`,
`..._pool_index_naming_a_non_pool_input`,
`..._counterfeit_pool_without_nft`,
`..._pool_nft_at_another_credential`,
`..._fee_one_lovelace_below_the_penalty_share`,
`..._negative_challenger_fee_on_a_short_pool`,
`..._challenger_fee_one_above_the_cap`,
`..._merged_challenger_output_one_lovelace_short` and `_over`,
`..._second_challenger_output`,
`..._refund_and_payout_split_across_two_outputs`, the
`timeout_rejects_pool_output_*` family (lovelace ±1, no
NFT, extra token, datum changed either way or to another `unlock_at`, stake
credential, reference script), and
`..._pool_output_index_aliased_with_challenger_output`, which the
address and value shapes refuse, not the index check alone (with the three
index-distinctness checks deleted it still fails; no test aliases the pool input with the record
or terminal input). The reader and Slash arm:
`onchain/plutarch/tests/Validators/DaBondPool.hs`
`[plutarch-test: Validators/DaBondPool]`. The whole transaction (pool Slash,
availability mint, timeout yield, state-queue removal, correction lock) runs
in `[plutarch-test: Validators/AvailabilityChallengeYields]`.

Liability is one bond per withholding episode, not one pool. A timeout
slashes only on the first, Idle-lock step (`RemoveUnavailableBlockAfterTimeout`
in `onchain/plutarch/src/Midgard/Validators/StateQueueYields/Remove.hs`); any blocks queued after the withheld one are
pruned in `Locked` resume steps without a slash (`prune_unavailable_block_descendant_v1`
followed by `remove_last_unavailable_block_v1`). Pre-commit DA verification
(`da_verifier.committee.withdraw`) requires a `Bonded` pool with one full bond
of backing (DA5). So no block committed while the pool was full survives a
slash to face a smaller pool, and the pool is never slashed twice for blocks
committed before the first slash. A pool below one bond (`taken = backing <
da_bond`) is reachable only by a late timeout after the owners'
`CompleteWithdraw`. The withdrawal delay puts `unlock_at` at or after the
latest timely timeout (A6 in
[the decision record](../../../../docs/midgard/decisions/da-committee-bond-pool.md)),
so a timely challenger always meets a full bond `[review]`. Review action: a
change that lets `da_verifier.committee` accept a pool with less than one bond,
or lets a `Locked` resume step slash the pool again, breaks this bound.

The one-bond-per-episode bound is the liability rule of the
[DA bond pool decision](../../../../docs/midgard/decisions/da-committee-bond-pool.md).

Blind spot: Slash never reads the availability mint redeemer; against a
Close in its place it relies on Close's input and output counts and its node
transition, so relaxing Close (for example, batching it) reopens a drain
`[review]`.

## DA9. A timeout touches no operator directory

Status: VERIFIED.

Rule: a `TimeoutChallenge` transaction mints and burns nothing under the
registered-, active- or retired-operators policy the hub datum names. A
directory change and a timeout go in separate transactions, as the operator
slashes do among themselves (`potherDirectoryIsUntouchedV1`,
`onchain/plutarch/src/Midgard/Lib/OperatorDirectory.hs`).

Enforced: `validate_timeout_challenge`, one pass over `tx.mint` against the
three hub-datum policies
(`onchain/plutarch/src/Midgard/Validators/AvailabilityChallengeYields/Timeout.hs`)
`[plutarch-test: Validators/AvailabilityChallengeYields]`. Refused, all fail:
`timeout_rejects_registered_operators_mint`,
`..._active_operators_mint` and `..._retired_operators_mint`;
accepted: `timeout_accepts_mint_outside_the_operator_directories`. Each refusal goes green, that is accepted, with its own policy
dropped from the condition. In the emulator,
`demo/mg-sequencer/tests/availability-challenge-timeout-operator-directory.test.ts`
composes a forced retirement into a timeout; the timeout withdrawal refuses
it, and the same two as separate transactions land in one block.
