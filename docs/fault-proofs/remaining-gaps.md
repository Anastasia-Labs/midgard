# Remaining Non-Interactive Fault-Proof Gaps

Status: Active

Last reviewed: 2026-12-23 against the Plutarch, SDK, watcher and node sources
(entry status and evidence pointers).

## Purpose and closure rule

This document tracks concrete protocol statements that remain impossible, only
partially provable, or incompletely routed through the non-interactive
fault-proof system. It is separate from the
[catalogue inventory](catalogue-status.md): a category may exist and be
installed while failing to cover every invalid statement in its advertised
class.

An entry is closed only when all of the following are true:

1. the specification defines the authoritative fact and its lifetime;
2. an L1 validator can authenticate the fact without trusting the challenger,
   operator, or watcher's database;
3. the catalogue, applied validators, off-chain derivation, and watcher route
   implement the proof;
4. tests cover the faulty case, the corresponding honest refusal at the same
   evidence frontier, maximum supported shape, rollback, and the relevant
   challenge-window boundary; and
5. deployment identity and measured transaction-fit evidence have been rebuilt
   where validator or encoding changes require it.

The severities below describe protocol-coverage risk, not implementation effort.

## Summary

| ID      | Severity | Status                          | Gap                                                                               |
| ------- | -------- | ------------------------------- | --------------------------------------------------------------------------------- |
| NIFP-01 | High     | Implemented; acceptance pending | Authenticated withdrawal nonexistence                                             |
| NIFP-02 | High     | Implemented; acceptance pending | Authenticated deposit nonexistence                                                |
| NIFP-03 | Medium   | Partly implemented              | Evidence lifetime: deposit/withdrawal implemented; forced-order evidence open     |
| NIFP-04 | High     | Partly implemented              | Malformed `OperatorVerdictV1` shape closed in `da_hash_preimage/step_01`; fabricated/substituted forced payload L1-to-block equality remains open |
| NIFP-05 | High     | Closed                          | Forbidden `auxiliary_data_hash != blake2b_256(0xf6)` closed in `da_hash_preimage/step_01`                                                         |
| NIFP-06 | Medium   | Partly implemented              | Malformed Plutus program envelopes in a resolved predecessor reference script                                                                     |
| NIFP-07 | Medium   | Implemented; acceptance pending | `mintItemNonCanonical` wrongful forced rejection                                                                                                  |
| NIFP-08 | High     | Closed                          | Malformed raw leaves outside `transactions_root` closed in `da_hash_preimage/step_01` Arm 3 (`MalformedCountedRootLeaf`)                          |
| NIFP-09 | Medium   | Implemented; acceptance pending | The 5,000-byte output-Value limit, owned by the ledger-output fault proofs        |

## NIFP-01 and NIFP-02 — Deposit and withdrawal nonexistence

Every real deposit and withdrawal is admitted into an authenticated sorted
event-history list (`onchain/plutarch/src/Midgard/Lib/EventHistory.hs`, validators
`onchain/plutarch/src/Midgard/Validators/UserEvents/History.hs`, `HistoryData.hs` and
`HistoryRetirement.hs`). The `AbsentWithdrawalIdentity` and
`AbsentDepositIdentity` arms of the fabricated-event step 02 read that list
through `history_ref_input_index` and prove absence with a list gap, so an
arbitrary nonexistent or retired ID is challengeable without the original
output still being unspent.

Acceptance pending: a live deployment, public witness availability under list
churn through every proof stage, the maximum fit under final parameters, and
the recovery matrix.

## NIFP-03 — Event-proof lifetime

Deposit and withdrawal evidence is captured from the history list into the
proof thread, so a challenge can start after the event UTxO is spent; this
part shares the NIFP-01/02 acceptance.

Forced-order evidence remains open. The transition-trace
`OmittedDueForcedTransaction` arm reads the live transaction-order datum
(`onchain/plutarch/src/Midgard/FaultProof/TransitionTrace/Proof.hs`), so it
cannot start once that order is consumed. Off-chain archives support retrieval
but are never L1 authority
([watcher verification boundaries](../midgard/decisions/watcher-verification-boundaries.md)).
Closing it needs on-chain authenticated forced-order history that lasts until
the last dependent block is no longer challengeable.

## NIFP-04 — Fabricated or substituted forced transactions

The malformed `OperatorVerdictV1` shape sub-gap is **closed** in
`da_hash_preimage/step_01` Arm 3 (`MalformedCountedRootLeaf`, `domainTag = 2`
for `forced_transactions_root` in
`onchain/plutarch/src/Midgard/FaultProof/DaHashPreimage.hs`, with matching SDK
adjudication and Arm-3 submission support in
`demo/midgard-sdk/src/fraud-proof/da-hash-preimage.counted-root.ts` and
`demo/midgard-fault-proofs/src/da-hash-preimage/submit-counted-root.ts`), which
convicts any forced leaf whose `verdict` is not canonical `ForcedTxValid` or
`ForcedTxInvalid(reason)` with a valid constructor tag (`0..48`), exact integer
arity, and valid `item_kind` (`0` or `1`) on tag `48`.

The L1-to-block forced payload substitution and fabricated-key gap remains
**open**: there is no `fabricatedForcedTransaction` category. The
transition-trace `validate_forced_transaction_one_step_binding`
(`onchain/plutarch/src/Midgard/FaultProof/TransitionTrace/Proof.hs`) checks
root membership, event key and phase, but not the authentic L1
transaction-order value, so an extra forced leaf under a fabricated key, or
substituted content under an authentic key, lacks an exact L1-to-block proof.
The out-of-window forced arm does build and compare an expected source.

Fix (remaining open part): a dedicated family or transition-trace subclaims
that authenticate the L1 order through forced-order history (NIFP-03), prove
exact equality of the submitted body, witnesses, source commitment, transaction
ID and order ID, keep the operator verdict as a separate claim the execution
dispute may overturn, and prove history nonmembership for a wholly fabricated
key. The submitted source is the validity-free `ForcedInclusionTxV1 { tx_id,
submitted_source, verdict }`
(`onchain/plutarch/src/Midgard/FaultProof/Inclusion.hs`); the equality proof
targets that encoding.

## NIFP-05 — Forbidden auxiliary-data hash (Closed)

Closed in `da_hash_preimage/step_01`
(`onchain/plutarch/src/Midgard/FaultProof/DaHashPreimage.hs`, `pinspectCompact`):
canonical V1 requires `auxiliary_data_hash` to equal `blake2b_256(0xf6)`
(`EMPTY_NULL_ROOT`, matching
`demo/midgard-core/src/consensus-validation.validate-midgard-consensus-tx.ts`).
Any `transactions_root` leaf whose compact body carries a different 32-byte
`auxiliary_data_hash` is adjudicated as `Verdict 2` (`MalformedProofSource`)
both on chain and in the SDK total adjudicator
(`demo/midgard-sdk/src/fraud-proof/da-hash-preimage.ts`), closing the gap
without introducing a separate category.

## NIFP-06 — Plutus program-envelope canonicality

Rejection arm 48 `PlutusScriptUndecodable` and the shared decode record
(`onchain/plutarch/src/Midgard/Lib/ScriptDecode/Record.hs`) let `witnessScriptDecoding`
and `outputReferenceScriptDecoding` prove an undecodable Plutus script in a
transaction witness or an output reference script, in both directions.
`executionSourceScriptDecoding` covers only the native-script arms, so a
malformed Plutus envelope in a resolved predecessor reference script has no
confirmed total route.

## NIFP-07 — Mint noncanonical wrongful rejection

Rejection arm 47 `MintItemMalformed` exists and no machine step emits it.
`mintItemNonCanonical` step 01 hands a forced rejection carrying it to step 04
as an unreachable claim
(`onchain/plutarch/src/Midgard/FaultProof/MintItemNonCanonical.hs`),
which contradicts the rejection. Tests:
`onchain/plutarch/tests/Validators/FaultProofs/MintItemNonCanonical.hs`
and `demo/midgard-fault-proofs/tests/mint-item-non-canonical-forced*.test.ts`.
The branch is sound only while no machine step emits the reason.

## NIFP-08 — Malformed raw leaves outside `transactions_root` (Closed)

Closed in `da_hash_preimage/step_01` Arm 3 (`MalformedCountedRootLeaf` in
`onchain/plutarch/src/Midgard/FaultProof/DaHashPreimage.hs`, with matching SDK
adjudicator/schemas in
`demo/midgard-sdk/src/fraud-proof/da-hash-preimage.counted-root.ts` and submitter
in `demo/midgard-fault-proofs/src/da-hash-preimage/submit-counted-root.ts`).
Arm 3 authenticates raw `(key, val_hash)` membership against any of the 5
non-`transactions_root` counted header tries (`domainTag` 0: `deposits` [16,384 B
cap], 1: `withdrawals` [16,384 B cap], 2: `forced` [1,024 B cap], 3:
`transition_trace` [512 B cap], 4: `event_to_step` [64 B cap]) via direct
`phas` or `mpf_chunked_verify`, and convicts oversized, undecodable,
non-canonical Data CBOR, or schema-malformed leaves with `Verdict 0`
(`MalformedSource`) through three sub-arms: `subArm 0` (ref-input raw chunks),
`subArm 1` (resumable multi-hop streaming Blake2b-256 for arbitrarily large
leaves), and `subArm 2` (ref-input inline Data leaf with zero UPLC CBOR parse).

## NIFP-09 — Output-Value 5,000-byte limit

The ledger-output scan refuses an output Value over
`max_cardano_value_cbor_bytes` (5,000,
`onchain/plutarch/src/Midgard/Lib/LedgerOutput/Commitment.hs`), so
`transactionOutputNonCanonical` and `resolvedOutputNonCanonical` convict it
under their existing arms. The tx-order mint refuses such a forced order;
`demo/midgard-fault-proofs/tests/transaction-output-non-canonical-value-cap-forced.test.ts`
convicts a forced leaf accepting a 5,001-byte Value and refuses to convict its
rejection.

## Explicitly excluded findings

- **Transaction and field-preimage sizes:** ADR 0006 assigns the full canonical
  transaction, each of its nine committed field preimages, and aggregate block
  transaction bytes to fail-closed DA admission.
- **Negative output values and ADA minting:** structurally unrepresentable in
  canonical typed values; malformed encodings are handled at raw/canonicality
  boundaries.
- **Post-state UTxO network ID and minimum Ada:** every output that enters the
  ledger comes from an accepted transaction (a normal `TxIsValid` transaction or
  a `ForcedTxValid` forced leaf), and `networkId` and `minAda` check those
  outputs at the transaction level. Deposits are projected faithfully under
  `transitionTrace`, and genesis is empty.
- **Forced CEK material availability:** the tx-order mint admits only
  native-script forced transactions with no redeemers, so a forced transaction
  executes no program.
- **Deployment and acceptance gaps:** Preprod evidence, transaction fit,
  economics and public-data retrieval are release work in the
  [release acceptance plan](execution-plan.md), not protocol categories.

## Maintenance

Update this document whenever a gap is added, its design is accepted, its source
lands, or acceptance closes it. A source implementation moves an entry to
"Implemented; acceptance pending"; it does not delete the entry. Remove it only
after the closure rule above is satisfied, linking the implementation, tests,
fit evidence and deployment identity in the entry first.
