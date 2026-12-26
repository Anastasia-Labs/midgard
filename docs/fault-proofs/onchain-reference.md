# On-Chain Fault-Proof Reference

Status: Active

Last reviewed: 2026-11-23 (source map paths and family step layout).

## Compiled identity

See [catalogue status](catalogue-status.md) for source category IDs and how to
bind a generated blueprint to deployment acceptance. The generated
`onchain/plutarch/plutus.json` is not a checked-in release artifact. Counts and
hashes from older builds do not identify the current deployment.

## Shared validators and libraries

| Surface                                | Source                                                                                                                               |
| -------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------ |
| Catalogue policy/validator             | `onchain/plutarch/src/Midgard/Validators/FraudProofCatalogue.hs`                                                                     |
| Computation-thread policy              | `onchain/plutarch/src/Midgard/Validators/ComputationThread.hs`                                                                       |
| Permanent proof token                  | `onchain/plutarch/src/Midgard/Validators/FraudProof.hs`                                                                              |
| State-queue dispatch, init, and deinit | `onchain/plutarch/src/Midgard/Validators/StateQueue.hs`                                                                              |
| State-queue operational arms           | `onchain/plutarch/src/Midgard/Validators/StateQueueYields/`                                                                          |
| Common family binding/cancel/finalize  | `onchain/plutarch/src/Midgard/FaultProof/Common.hs`                                                                                  |
| Native transaction commitments/codecs  | `onchain/plutarch/src/Midgard/Lib/NativeTx/`                                                                                         |
| Transition-trace proof logic           | `onchain/plutarch/src/Midgard/FaultProof/TransitionTrace/`                                                                           |
| Validation machine and dispute types   | `onchain/plutarch/src/Midgard/FaultProof/ValidationMachine/`, `onchain/plutarch/src/Midgard/FaultProof/ValidationTrace/`             |
| Large-field verifier support           | `onchain/plutarch/src/Midgard/FaultProof/MpfChunkedProof.hs`                                                                         |

## Catalogue validator modules

Family validators live under `onchain/plutarch/src/Midgard/FaultProof/` and
`onchain/plutarch/src/Midgard/Validators/FaultProofs/`. The
catalogue's explicit ID map determines category identity; filesystem order and
shared-helper modules do not. See [catalogue status](catalogue-status.md)
for the complete inventory.

## Native-script and minimum-Ada families

### `native-script-invalid` (`0000001e`)

Five steps bind the transaction and native witness, scan the bounded address-
witness frontier, carry a resumable evaluator cursor/stack, and finalize only
when the selected native script contradicts the authenticated verdict: false
for accepted-invalid evidence, true for wrongful forced rejection. Tests live in
`onchain/plutarch/tests/Validators/FaultProofs/NativeScriptInvalid.hs`.

### `min-ada` (`0000001f`)

Four spending steps and one authenticated rewarding-script yield support the
transaction-output violation shape, for accepted normal transactions and
accepted (`ForcedTxValid`) forced leaves alike. They use
the same canonical minimum-Ada function and production parameter snapshot as
the validation machine, authenticate the transaction or forced-leaf membership,
and reject exact-floor false accusations on the accepted-invalid route. Wrongful forced `OutputBelowMinAda` rejection instead
requires sufficiency, including the exact floor, at the authenticated output
index. Tests live in
`onchain/plutarch/tests/Validators/FaultProofs/MinAda.hs`.

## Invariants for every standalone family

- Step 01 binds the exact challenged HeaderV1 and authentic transaction or
  family source.
- Every transition consumes the expected thread NFT and exact predecessor
  datum.
- Every continuing output carries the same prover, category, and header.
- Each successor script hash is exact and deployment-authenticated.
- Cancellation requires the prover.
- Only an adjudicated terminal state can burn the thread and mint the permanent
  proof token.
- State-queue removal authenticates structural ancestry and the permanent proof
  token before removing the target.

## Environment

Build and deploy with:

```bash
cd onchain/plutarch
cabal test midgard-tests
cd ../..
pnpm --dir demo deployment:build <profile>
```

The default Plutarch build profile is not the demo/preprod/e2e deployment identity.
