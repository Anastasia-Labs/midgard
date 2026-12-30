# Deposit, withdrawal, reserve and slash invariants

Modules are under `onchain/plutarch/src/Midgard/`.

- **UE1. Every reserve spend goes through the withdraw-zero observer**, which
  accounts for all reserve inputs and outputs. There are three ways out: a direct
  withdrawal no larger than the deficit the settlement in the same transaction
  proves, a consolidation that conserves value, and an operator's claim of exactly
  its accrued fees. Reserve inputs and outputs carry no datum and no reference
  script. `Validators/Reserve.hs`, `Validators/FeeAccounts.hs`
- **UE2. A withdrawal settles only when a confirmed block includes it.** Its
  inclusion time has passed and its event is proven under `ConfirmedState`. A valid
  one pays exactly `l2_value` to its target; an invalid one is refunded.
  `Validators/UserEvents/HistoryRetirement.hs`
- **UE3. Batches conserve value exactly.** Absorbed deposits go in full to one
  reserve output, less the refunded structural ADA. The summed withdrawal deficit
  equals what the reserve gives up. `Validators/UserEvents/HistoryRetirement.hs`
- **UE4. Withdrawal bytes are the `serialiseData` encoding with map order kept.** The
  signed message, the committed leaf and the on-chain check use the same bytes, never
  a re-encoding. No golden file compares both sides.
  `FaultProof/WithdrawalMistag.hs`, `demo/midgard-sdk/src/withdrawal-signature.ts`
- **UE5. The operator owns the validity tag.** A "fabricated event" proof compares
  only what the L1 order fixes, its body and signature.
  [Decision](../../../../docs/fault-proofs/decisions/0007-operator-owned-event-validity.md),
  `FaultProof/FabricatedEvents.hs`
- **UE6. A withdrawal order is funded for its refund and its payout.** Its locked ADA
  is never more than the target's and covers a minimum-size refund.
  `Lib/EventHistory.hs`
- **UE7. A slash pays an exact fee.** The fee is what the node holds beyond the
  reward, capped at the penalty. An operator may add ADA to its own node and must
  still be slashable. A Lucid-managed change output breaks the equality, so the honest
  transaction is refused. One transaction slashes one operator.
  `Lib/OperatorDirectory.hs`, `demo/midgard-sdk/src/operator-lifecycle/exact-fee.ts`

What has gone wrong here: a fee or value equality the honest builder could not hit,
bytes re-encoded on one side of a signature, and a proof that convicts on something
the operator may decide.
