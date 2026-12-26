# L1 publication and execution acceptance

The [resolver decomposition decision](../decisions/0003-publishable-semantic-resolvers.md)
records the design choices for resolver size.

## Limits and evidence

Measure complete signed transactions using the applied testnet blueprint and
shared emulator protocol parameters. The 16,384-byte transaction ceiling includes
parameters and publication wrapping; raw script sizes are diagnostics only.
Reference publication must retain the 512-byte reserve (at most 15,872 signed
bytes). Execution uses 16,500,000 memory and 10,000,000,000 CPU units; evaluate all
scripts in a transaction together and preserve the applicable ledger reserve.
Reference-script bytes also incur fees and the aggregate reference-script limit.

Prefer pruning unreachable branches, then authenticated yields, then bounded
continuations where aggregate execution cannot fit. Every yield must authenticate
its role and unique dispatcher and verify the exact claim/successor. Read the
[withdraw-zero guide](../../agents/withdraw-zero-yielding.md) for that handshake.

Any new physical validator changes the applied-parameter graph. Update the SDK,
role tables, deployment manifest, submit routes, funding requirements, cancellation
and recovery, and emulator scenarios together. Asset names must remain within
Cardano's 32-byte bound and match between Plutarch and TypeScript. Rebuild and derive
the catalogue/deployment identity from the resulting applied scripts.

## Verification

Follow [`onchain/plutarch/README.md`](../../../onchain/plutarch/README.md) for the
pinned Plutarch/GHC toolchain, `cabal test midgard-tests`, and blueprint export
(`pnpm --dir demo deployment:build <profile>`). Do not copy an old build cache or
reuse a historical blueprint hash as current evidence. Use the declared Node/pnpm
toolchain for emulator work.

A family's emulator tests are its fit proof: they must submit every physical
publication plus the maximum-shape registered lifecycle transactions, and the
suite's submit guard
([`van-rossem-submit-guard.ts`](../../../demo/midgard-fault-proofs/tests/support/emulator/van-rossem-submit-guard.ts))
refuses any of them over a Van Rossem limit or, for a publication, over the
15,872-byte target. Exercise honest refusal, substitutions,
cancellation/recovery, permanent proof, and removal. Never establish fit
through raised limits, disabled evaluation, or oversized publication
exemptions.
