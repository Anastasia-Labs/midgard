# A rejected execution has no ledger effect

Status: Accepted

Recorded: 2026-09-07. Revised: 2026-10-14, when the ledger delta root left the
validation machine state.

## Decision

A dispute transition never rewrites what the operator claimed. A rejecting
terminal proves that the claimed execution is wrong.

The obligation that a rejected execution changes nothing belongs to the
rejection work witness and to the ledger transition: the rejection derives no
operations and keeps the prior UTxO root. The machine state carries no ledger
delta root, so there is no delta claim to preserve or to empty.

The implementation is in
[ValidationMachine/Shared.hs](../../../onchain/plutarch/src/Midgard/FaultProof/ValidationMachine/Shared.hs).
Current coverage is governed by
[the proof matrix](../../fault-proofs/coverage-matrix.md).
