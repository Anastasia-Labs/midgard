# User-event invariants: deposits, withdrawals, reserve and direct settlement

Scope: `onchain/aiken/validators/reserve.ak`,
`validators/user-events/`, `onchain/aiken/lib/midgard/event-history/`, the
withdrawal and deposit fraud-proof families, the operator-slash economics in
`lib/midgard/operator-directory.ak`, and their SDK builders.

Status and citation conventions are as in
[invariants-state-queue.md](invariants-state-queue.md).

## UE1. Reserve spends require exact conservation via withdraw-zero observer

Status: VERIFIED.

Rule: `validators/reserve.ak` (`reserve.spend`) is a minimal withdraw-zero
guard that delegates every spend of `reserve_addr` to `reserve.withdraw`
(`hub.reserve_observer`), which allows only three paths:
1. `DirectWithdrawal`: requires the `withdrawal_retirement_observer` withdrawal
   script to run in the same tx, sums all datumless/scriptless `reserve_addr`
   inputs and outputs, verifies `reserve_out >= reserve_in - total_deficit`
   (where `total_deficit` is bound directly to the `SettleWithdrawals`
   retirement redeemer), and rejects any non-reserve-shaped input or output
   (datum or reference script present).
2. `ConsolidateReserve`: permissionless compaction (`1 <= M < N`) or over-packed
   split (`1 -> 2` when single input Value CBOR `> 2,400 B` and both outputs
   are strictly smaller), with exact value conservation (`reserve_out >=
   reserve_in`), zero minting/burning, and datumless/scriptless inputs and
   outputs.
3. `ClaimL2Fees`: operator-signed 100% sweep of accrued L2 fees
   (`authorized_fee_lovelace > 0`, zero minting, `out_count <= in_count`,
   `out_ada + authorized_fee_lovelace >= in_ada`, `out_tokens >= in_tokens`),
   bound to an authentic `fee_accounts` input spent with `ClaimFees` (which
   verifies the operator's signature, `authorized_fee_lovelace == old_accrued > 0`,
   and resets `accrued_lovelace -> 0`).

Enforced: `validators/reserve.ak` (`spend`, `withdraw`, `publish`)
`[aiken-test: reserve/]` and
`demo/mg-sequencer/tests/reserve-payout-economic-acceptance-emulator.test.ts`
(5 real Plutus V3 phase-two adversarial mutations rejected on `Withdraw`).

Easy to miss: without requiring `withdrawal_retirement_observer` in
`DirectWithdrawal` and binding the exact `total_deficit`, an attacker could
drain the reserve with a spoofed withdrawal redeemer or extract surplus ADA.

## UE2. Direct withdrawal settlement runs only for finalized withdrawals

Status: VERIFIED.

Rule: `SettleWithdrawals` (`lib/midgard/event-history/retirement.ak`) retires
1..N withdrawal orders across arbitrary sorted multi-segment removals only when
each order's `inclusion_time <= confirmed_end_time` and its event is a member
of a `withdrawals_root` proven against `ConfirmedState.mmr_root` via its
per-block `WithdrawalBlockWitness` (`block_proof`, `phas_root`, `count`):
- `DirectPayout`: requires `event.info.validity == WithdrawalIsValid`, pays
  `l2_value` directly to `(l1_address, l1_datum)` with no reference script,
  computes non-negative `item_deficit = l2_value - original_assets`, and binds
  the summed `total_deficit` to `reserve_observer` (`DirectWithdrawal`) when
  `total_deficit > 0`.
- `RefundInvalid { validity }`: requires `validity != WithdrawalIsValid`,
  patches `WithdrawalInfo.validity` for membership verification against
  that block witness's verified `phas_root`, refunds `original_assets` to
  `(refund_address, refund_datum)`, and adds zero to `total_deficit`.

Enforced: `lib/midgard/event-history/retirement.ak`
`[aiken-test: midgard/event-history/retirement.test/]`
(`settlement_membership_does_not_replace_finality`,
`valid_withdrawal_cannot_use_invalid_refund_path`,
`finalized_valid_withdrawal_direct_payout_binds_exact_deficit`,
`direct_payout_cannot_exceed_withdrawal_target`), plus full emulator suites in
`demo/mg-sequencer/tests/deposit-flow-emulator-merge-payout.test.ts` and
`demo/midgard-user-cli/tests/claim-payout.test.ts`.

## UE3. Batched deposit absorption and direct settlement conserve exact value

Status: VERIFIED.

Rule:
- `AbsorbDeposits` retires 1..N confirmed deposit orders across arbitrary sorted
  multi-segment removals using zero-MPF time finality
  (`inclusion_time <= confirmed_end_time` against `ConfirmedState`), and sends
  the exact sum of all `original_assets` into one consolidated, datumless,
  scriptless reserve UTxO at `reserve_addr` (eliminating reserve UTxO bloat and
  deposit griefing).
- `SettleWithdrawals` pays each valid withdrawal's beneficiary output exact
  `l2_value` in 1 atomic transaction, drawing exact `total_deficit` from
  `reserve_addr` via `reserve_observer` (`DirectWithdrawal`) with all remaining
  reserve value returned to datumless, scriptless `reserve_addr` output(s).

Enforced: `lib/midgard/event-history/retirement.ak` (`AbsorbDeposits`,
`SettleWithdrawals`), `validators/reserve.ak` (`DirectWithdrawal`,
`ConsolidateReserve`, `ClaimL2Fees`), and `validators/fee-accounts.ak`.

Easy to miss: without exact deficit binding and datumless/scriptless checks on
reserve outputs, a single withdrawal could draw unbounded reserve funds or lock
reserve change under an unspendable datum/script.

## UE4. Withdrawal bytes are the Aiken serialisation, map order preserved

Status: VERIFIED.

Rule: the signed withdrawal preimage, the committed leaf and the on-chain
signature check use the body exactly as Aiken's `cbor.serialise` renders it:
definite-length maps in their original order, never re-encoded by Lucid.

Enforced: `withdrawal_signature_is_valid_v1`
(`lib/midgard/fraud-proofs/withdrawal-mistag/step-03.ak`) and its twin
`withdrawalSigningMessageCbor`
(`demo/midgard-sdk/src/withdrawal-signature.ts`) `[review]`.

Blind spot: no golden channel pins the SDK bytes against the
Aiken bytes for withdrawal bodies.

## UE5. The operator owns the validity verdict

Status: VERIFIED.

Rule: a "fabricated" family compares only the content the L1 order fixes
(body and signature); it never convicts a block for the validity tag, which
depends on L2 state the order cannot know.

Enforced: `WithdrawalContentV1`
(`lib/midgard/fraud-proofs/fabricated-withdrawal/step-01.ak`)
`[aiken-test: fraud-proofs/fabricated-withdrawal/step-03/]` and
`[aiken-test: fraud-proofs/fabricated-withdrawal/step-04/]`
(`rejects_validity_only_difference` in each, fail). Decision:
[0007-operator-owned-event-validity.md](../../../../docs/fault-proofs/decisions/0007-operator-owned-event-validity.md).

## UE6. A withdrawal order is funded for its refund and direct-payout exits

Status: VERIFIED.

Rule: an order's locked ADA is non-negative per asset, no more than the
target's ADA, and enough for the refund output at minimum-UTxO; the full
`l2_value` target also meets minimum-UTxO for direct payout to `(l1_address,
l1_datum)`.

Enforced: `withdrawal_is_funded`
(`lib/midgard/event-history/funding.ak`)
`[aiken-test: midgard/event-history/funding.test/]`.

## UE7. Slashing transactions pay exactly the penalty as fee

Status: PARTIAL (the on-chain equality is tested; one SDK builder is not
exact).

Rule: a fraud slash spends a node holding at least `required_bond -
inactivity_slashing_penalty` and pays as the transaction fee exactly what the
node holds beyond the reward, capped at `slashing_penalty`: the full penalty
for a node holding `required_bond` or more, `slashing_penalty -
inactivity_slashing_penalty` for the exact inactivity-reduced tranche. The
reward stays exact, and anything the node holds beyond fee and reward is
unconstrained change, because an operator can add lovelace to its own node,
and a node it padded stays slashable. The fee cap keeps the collateral a
slasher posts independent of the node. The fee is an equality, so an SDK
builder that lets Lucid add a change output overshoots it and the honest
transaction is refused. Node-preserving paths keep `lovelace_change >= 0`;
the tolerant slash makes an equality there redundant.

Enforced: `fraudulent_operator_slash_economics_are_exact_v1`
(`lib/midgard/operator-directory.ak`)
`[aiken-test: midgard/operator-directory/]`
(`fraud_slash_fee_is_the_held_tranche_penalty_up_to_the_full_penalty`); through the whole handler in
`validators/operator-slash-bounty.test.ak` ("Slashed node holding more than
its tranche": active and retired bad-state slashes,
padded nodes accepted at the capped fee and refused one lovelace either side
of it or below the smaller tranche); built transaction in
`demo/midgard-fault-proofs/tests/submit-init-emulator-held-bond-slash.test.ts`
(an operator adds one lovelace at its commit; the bad-state removal slashes
it and the directory anchor keeps the excess); off-chain twin
`fraudSlashFeeLovelace` in
`demo/midgard-fault-proofs/src/remove-fraudulent-block.assert-exact-fraud-slash-lovelace-conservation.ts`.
One operator slash per transaction (`other_directory_is_untouched_v1`, called by the active-operators slash for the registered and retired
policies and by the duplicate-registration slash for the retired policy; the
bundles are refused in `validators/operator-slash-bounty.test.ak`); SDK
exact-fee completion for operator exit in
`demo/midgard-sdk/src/operator-lifecycle/exact-fee.ts` `[review]`.

## Miss patterns in this subtree

- An equality on the fee or value that the honest SDK builder cannot hit
  (UE7).
- Bytes re-encoded by a library on one side of a signature (UE4).
- A family that convicts on a field the operator legitimately decides (UE5).
- Two generations of the same path live at once during a rewrite; review
  both, and state which one is authoritative.
