# Cardano ScriptContext / Plutarch `PTxInfo` Invariants

This document records the invariants that Cardano Plutus V3 scripts in this repository may safely rely on when inspecting Plutarch's `PTxInfo` (read via `onchain/plutarch/src/Midgard/Lib/Context.hs`). For the source-pinned table of ledger invariants (`L1`–`L18`) cited directly by the Plutarch validators, see [`onchain/plutarch/docs/ledger-invariants.md`](../onchain/plutarch/docs/ledger-invariants.md).

It is intentionally strict about scope:

- only Cardano ledger / Plutus V3 runtime guarantees (pinned in [`onchain/plutarch/docs/ledger-invariants.md`](../onchain/plutarch/docs/ledger-invariants.md)) are listed as safe assumptions
- if a property is not listed here, contracts and off-chain code should not treat it as guaranteed without an additional source
- where a rule only applies to `TxOut` values and not to `txInfoMint`, that distinction is called out explicitly

## Scope

1. Plutus V3 `PTxInfo` is not a byte-for-byte copy of the full transaction body. On-chain scripts cannot see bootstrap inputs, bootstrap outputs, or transaction metadata.
2. `txInfoRedeemers` only contains Plutus script witnesses. Pubkey and native-script witnesses do not appear there (`L17`).
3. `txInfoInputs` in script context are ledger-ordered, not builder-ordered. Off-chain code must not assume they follow the order of `.collectFrom(...)` or similar builder calls (`L1`).

## Ordering Invariants

### Inputs

1. `txInfoInputs` is ordered lexicographically by `TxOutRef` (`tx id`, then `output index`) with no duplicates (`L1`).
2. `txInfoReferenceInputs` is ordered the same way and is disjoint from `txInfoInputs` at protocol version 11 (`L2`).
3. The input list order is the reference order used when reasoning about `Spending` purposes.

### Outputs

1. `txInfoOutputs` preserves transaction-body order (`L12`).
2. Output order is not lexicographically re-sorted by the ledger for script context.

### Withdrawals

1. `txInfoWdrl` is ordered by ascending `Credential` with no duplicate credentials (`L8`).
2. For this ordering, script credentials compare lower than verification-key credentials.

### Redeemers

1. `txInfoRedeemers` preserves ledger redeemer-pointer order (purpose tag, then index) with no duplicate purposes (`L10`). Do not derive that order from the constructor order of Plutus V3's `ScriptPurpose` type (where `Minting` is 0 and `Spending` is 1).
2. For the subset used by this repository, the effective purpose ordering is:
   - `Spend`
   - `Mint`
   - `Withdraw` (with `Certifying` between `Mint` and `Withdraw`, and `Voting`, `Proposing` after)
3. Within `Spend`, the `Spending(...)` entries that actually appear in `txInfoRedeemers` are ordered lexicographically by the `TxOutRef` carried by those spend purposes.
4. Within `Mint`, ordering is lexicographic by policy ID / currency symbol.
5. Within `Withdraw`, ordering follows the ledger-ordered withdrawal credential list.
6. `txInfoRedeemers` only contains Plutus script witnesses, so pubkey-spent inputs and native scripts do not create `Spending(...)` entries there (`L17`).
7. Therefore, when reading `txInfoRedeemers` directly, the observable ordering fact is: `Spending` redeemers are sorted by the `TxOutRef` of the spent Plutus-script inputs that have redeemers.

### Redeemers in Midgard L2 contexts

A Midgard L2 script context orders its redeemer map as Cardano does, and the order does not depend on the order of the transaction's redeemer witness list.

1. Cardano keys its redeemers by `PlutusPurpose AsIx`, whose derived order is (tag, index), and `txInfoRedeemers` is `Map.toList` of that map, so the context map is (tag, index) ascending (cardano-ledger `347ff73c`: Conway/Scripts.hs, Alonzo/TxWits.hs, Babbage/TxInfo.hs; plutus `de88d284`: `AssocMap.unsafeFromList` does not re-sort).
2. Midgard's redeemer tags are `Spend` 0, `Mint` 1, `Reward` 3 and `Receive` 6, so the map holds spends, then mints, then observers, then receives, each by pointer index ascending. A pointer index is the purpose's position among the transaction's sorted spent inputs, mint policies, observers or receive hashes.
3. `MidgardV1` contexts include the `Receive` entries last. `PlutusV3` contexts have no receiving purpose and omit them.
4. Native scripts take no redeemer, so a native-script purpose has no map entry, and a redeemer that points at one is refused as extraneous.
5. The node builds the map in this order (`redeemersData`, `demo/midgard-validation/src/script-context.ts`). The fault proof folds the redeemers down the purpose frontier, which is itself in ledger order, so the committed map is ascending. The fold is implemented in `onchain/plutarch/src/Midgard/FaultProof/ValidationMachine/CekContext.hs`.
6. Duplicate pointers differ from Cardano: Cardano's decoder does not reject duplicate redeemer keys and keeps a single entry for the key, while Midgard rejects a transaction with two redeemers at one pointer.

### Governance-Specific Ordered Fields

1. `txInfoVotes` is ordered by ascending `Voter` and then ascending `GovernanceActionId`.
2. `Certifying` carries the 0-based index in `txInfoTxCerts`.
3. `Proposing` carries the 0-based index in `txInfoProposalProcedures`.

## `Value` Invariants

These apply to Plutus V3 `Value` maps exposed inside `PTxInfo`, including `TxOut` values and `txInfoMint` (`L3`, `L4`, `L5`, `L7`).

1. A `Value` is a normalized nested map: `CurrencySymbol -> TokenName -> Integer` (`PolicyId -> AssetName -> Integer`).
2. The outer non-Ada policy map is ordered lexicographically by policy ID / currency symbol (`L4`, `L7`).
3. Each inner asset-name map is ordered lexicographically by token name (`L4`, `L7`).
4. Duplicate policy IDs cannot appear.
5. Duplicate asset names under one policy cannot appear.
6. Zero-quantity entries and empty inner asset maps cannot appear (`L5`, `L7`).
7. Ada is represented as policy ID `""` and asset name `""`, and is placed first by construction whenever present (`L3`).
8. In Plutus V3, `txInfoMint` has no Ada entry (`L7`), unlike Plutus V1/V2.

## `TxOut`-Specific Value Invariants

These apply to `txInfoOutputs[*]` values and to resolved spent/reference input output values visible through `txInfoInputs[*]` and `txInfoReferenceInputs[*]` (`L3`, `L5`, `L6`).

1. Output values cannot contain negative quantities.
2. Any non-Ada asset that appears in an output value has strictly positive quantity (`L5`).
3. Every spent input, reference input, and output value carries its Ada entry first (`("", [("", lovelace)])`), and every output of the transaction has positive lovelace while `coinsPerUTxOByte > 0` (`L3`, `L6`).
4. Contracts may rely on "Ada first" because:
   - Conway's `transValue` constructs `transCoinToValue c <> transMultiAsset m` (`L3`)
   - Ada uses the empty policy ID and empty asset name
   - the remaining multi-asset map is ordered lexicographically (`L4`)

## Important Non-Guarantees

1. Do not generalize output-value positivity rules to `txInfoMint`. Mint values may contain negative quantities, and those negatives represent burns.
2. Do not assume every spent input has a redeemer entry. Only Plutus script-spent inputs do.
3. Do not assume redeemer positions are stable under reordering of inputs, mint policies, or withdrawals in the underlying transaction construction. Witness indices are a function of ledger ordering, not builder call order.
4. Do not assume output order is sorted. It is preserved body order (`L12`).

## Sources

See [`onchain/plutarch/docs/ledger-invariants.md`](../onchain/plutarch/docs/ledger-invariants.md)
for the full citation table (`L1`–`L18`) linking each guarantee to pinned
`cardano-ledger` and `plutus-ledger-api` 1.65.0.0 source lines, and
`onchain/plutarch/src/Midgard/Lib/Context.hs` for how the Plutarch validators
read Plutus V3 `PTxInfo` fields. Ledger translation determines context ordering:
[Conway TxInfo](https://github.com/IntersectMBO/cardano-ledger/blob/master/eras/conway/impl/src/Cardano/Ledger/Conway/TxInfo.hs)
uses ordered input sets and output sequences, while
[Babbage `transTxRedeemers`](https://github.com/IntersectMBO/cardano-ledger/blob/master/eras/babbage/impl/src/Cardano/Ledger/Babbage/TxInfo.hs)
translates the ordered redeemer-pointer map without re-sorting by the translated
Plutus purpose. These are L1 context guarantees, not guarantees for arbitrary
user-supplied `Data` or hand-built test `TxInfo` values.
