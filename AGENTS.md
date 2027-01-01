# Midgard Agent Guide

Midgard is an optimistic rollup for Cardano: Plutus V3 validators written in
Plutarch, a TypeScript node, watcher and SDK, and a specification. Work branches
from `tx-validation` and pull requests target it.

Two kinds of failure get opposite treatment:

- **Protocol failure**: an invalid state transition accepted, a fraud left
  unproven, funds or a bond lost, liveness broken. Not traded for anything.
- **Operational cost**: a wasted fee, a transaction built again, a read
  repeated after a restart. Accepted; it justifies no mechanism.

## Rules

- **Complexity carries the burden of proof.** A guard, retry, hold, stored
  record, status, alert, setting or layer stays only when it names a realistic
  trigger and a protocol failure that nothing else already prevents. "Defence in
  depth" and "just in case" justify nothing, and a check that repeats one the
  ledger, a validator or an earlier layer makes is a defect. Read
  `docs/agents/production-l2.md` before adding one.
- **Prefer the change that deletes.** Deepen an existing module and leave less
  code than before. Report net lines added and removed.
- **A review finding is a claim.** Before acting on it, find the real caller and
  the earlier check that may already cover it.
- **Performance is a requirement**: throughput, latency, script budgets and
  proof cost.
- **Nothing has launched on mainnet.** Replace undeployed schemas and APIs in
  place, with no compatibility code. Read `docs/agents/state-reset.md` before
  wiping a store or redeploying.
- Prefer a maintained library, or a newer release of one, over local code.
- Names describe what a thing does, never a ticket or a phase. Version numbers
  appear only in wire, storage and manifest values.
- While working, run the tests your change reaches; the push hook and CI run
  the rest (`docs/agents/verification.md`).
- Other sessions work in this repository. Check for uncommitted changes, and never
  clean, revert or reset what is not yours.
- Settle what the code can answer. Ask only for a decision, in plain English,
  with the context and a recommendation.

## Where Things Are

- `onchain/plutarch`: validators, blueprint exporter and their tests. Read its
  `AGENTS.md`.
- `demo`: the TypeScript workspace. Read its `AGENTS.md`.
- `technical-spec`: the specification, built by `make spec`.
- `offchain`: a Haskell library for operator-directory transactions; no CI
  builds it.
- `docs-site`: the documentation site, with its own pnpm version.
- `docs/agents`: one page per topic; `docs/agents/README.md` says which.
- `docs/toolchain.md`: tool versions.
