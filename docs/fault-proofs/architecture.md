# Fault-Proof Architecture

Status: Active

Last reviewed: 2026-11-23 (catalogue ID authority, watcher progress, correction
and trust boundaries).

## End-to-end path

```text
committed HeaderV1
  → retained DaPayloadV1 and authenticated L1 observations
  → deterministic violation classification
  → catalogue membership for the selected first-step validator
  → computation-thread Init
  → one or more authenticated step transitions
  → permanent fault-proof token
  → state-queue descendant pruning and target removal
  → operator slash / prover reward routing
  → node transaction and L1-event re-inclusion
```

The system uses two proof shapes:

- standalone single-party families for faults with bounded direct evidence;
- `validationTraceDispute` for interactive bisection and one-step resolution of
  canonical validation-machine execution, including CEK semantics.

`transitionTrace` is a separate routed family for boundary, link, event,
source, duplicate, omission, window, count, and one-step transition faults.

## Contract construction

The SDK owns blueprint parameter validation, script identities, and family
recipes. Node and runtime consumers use those builders; runtime `contracts.ts`
modules adapt their results to submission records. The SDK's unique-title lookup
rejects missing and duplicated titles before any application or bare load, and
parameter arity and declared shapes are checked before cache hits. Raw byte
measurement is separate from deployment construction.

Protocol recipes and the intentional native-policy, hub-oracle credential, and
submission metadata adapters are described in the
[SDK construction ownership guide](../../demo/midgard-sdk/README.md#contract-construction-ownership).
Adversarial emulator adapters remain explicit. Publication/deployment continues
to use funding-wallet authority; prover consumption is a separate operation.

## Family workflow assembly

[Manifest-bound family assembly](workflow-family-assembly.md) centralizes deployment
identity, exact published references, prerequisites, and authenticated completion
for every family. Family-specific transaction construction and
historical recovery checks remain in their family modules.

## Watcher proof progress

The watcher supervisor owns one execution slot per deployment, family, and
target header. Callers submit authenticated observations and optional admitted
fault evidence through `requestProgress`; resolution acknowledges admission,
not proof completion. Decision digests and rollback generations are authority
context for that objective, not separate executions.

Each slot holds one invocation and one coalesced pending update. Releasing the
slot and handing over pending work use the same serialized boundary as intake.
A new observation does not mutate the running permit. Explicit loss of chain
authority revokes active and pending permits; handover revalidates authority.

The workflow keeps no record of what it sent. Each run reads the family's
progress from the ledger with the node's mempool overlaid: a transaction we
sent is in a block or the mempool, and if it is in neither, the next pass
builds it again. A step that spends the proof thread cannot land twice, and
publications are found by content. A completion is
acknowledged only after canonical terminal verification, without opening a
signer or invoking the runner; its marker binds the terminal transaction
hash. Past the latest safe start, a run keeps full submission authority until the
header matures, and is marked late. At or past maturity, and while a signed
objective is not the current proof target, the run only observes under a
separate read-only permit, which does not authorize a fresh spend.

A restart drives no objective from local rows: a live fault admits its
objective again, and its run reads from the chain what was done. Canonical
observations wake affected work; identical observations do not spin the worker.
Admitted native blocks also wake pending finality when queue evidence is
unchanged. This progress marker grants no transaction or finality authority;
the runner still authenticates the terminal observations.
Typed transport failures use capped exponential backoff, and temporary funding
unavailability waits for another observation. Corrupt records and
authentication failures remain actionable hard failures.

The chain is authoritative for proof progress. The proof queue lives in
memory: a restart rebuilds it from the open objectives and the next
observation. No separate persistent objective state machine is introduced.

## Catalogue and deployment identity

`DEPLOYMENT_MANIFEST_FRAUD_PROOF_CATALOGUE_CATEGORY_IDS` in
`demo/midgard-core/src/deployment-manifest-identity/catalogue-roles.protocol-categories.ts`
is the explicit ID authority; the SDK `catalogue.ts` re-exports it as
`FRAUD_PROOF_CATALOGUE_CATEGORY_IDS`. The `_ORDER` list controls presentation,
not ID derivation.
Every deployed family uses its applied first-step spending-script hash as the
catalogue leaf value. [Catalogue status](catalogue-status.md) owns the inventory.

The same topology is represented in:

- SDK `FraudProofs` and catalogue types;
- node/core deployment-manifest identity;
- runtime reference-script deployment entries, derived from core deployment identity;
- contract inspection and catalogue membership proofs;
- watcher deployment identity.

Every family step named by deployment identity is consumed as an authenticated
reference script. Derive the catalogue root from the applied deployment identity;
a root from a prior blueprint is not a current deployment pin.

## Computation threads

`onchain/plutarch/src/Midgard/Validators/ComputationThread.hs` mints a family-specific thread
NFT for `Init`, advances it between exact step validators, and burns it on
success or authenticated cancellation. Each family step binds:

- the category and challenged header;
- the prover credential;
- the exact predecessor state and expected successor script;
- required field, transaction, UTxO, event, trace, or resolver evidence;
- cancellation to the original prover.

Successful terminal steps burn the thread NFT and mint one permanent
fault-proof token. That token names the deployment, category, and fraudulent
header and has no normal burn path.

## Evidence and carriage

Canonical V1 commitments use counted/domain-tagged roots where count or domain
identity is consensus-relevant. Standalone transaction families bind raw
native CBOR through `pass_native_tx_to_next_step`; transition-trace uses its
own HeaderV1-bound trace claim.

Field preimages use the shared carriage ladder:

1. inline evidence when the complete signed transaction fits;
2. a published raw-UTxO preimage consumed by reference;
3. chunk publication plus an authenticated certificate for larger fields.

All routes fail closed on malformed, non-canonical, reordered, substituted, or
wrong-root evidence. Retained DA is the production block-data source; local
files and diagnostic node surfaces are not production authority.

## Correction and economics

The state-queue minting policy retains only `InitV1` locally (`Deinit` is
permanently unreachable on chain and rejected directly). Its
four operational redeemer arms—commit, unavailable-timeout removal, fraud
removal, and merge—dispatch to separate rewarding scripts. Each dispatch selects
an indexed reference input carrying the exact role NFT and script reference,
requires a unique zero withdrawal from that reward account, and requires the
arm-specific `YieldStateQueueV1` withdrawal redeemer. The rewarding script
retrieves the original mint redeemer and performs that arm's complete
validation. This keeps each applied script and publication transaction below the
L1 size limit without weakening the original state transition checks.

`RemoveFraudulentBlockHeader` consumes authenticated state-queue ancestry and
the permanent proof token, prunes descendants structurally across operator
rotation, removes the target header, and routes the exact slash/reward outputs.
The SDK derives a digest-bound correction transition. Once the removal lands,
the node's landed-block rebase reopens the removed blocks' transactions and L1
events.

The routing logic and compiled economics are non-zero. The testnet profile uses
a 900 ADA required bond, 500 ADA slash penalty, 400 ADA prover reward, and
100 ADA inactivity penalty; `preprod-public` uses 1,000/250/750/100
ADA and the default (`mainnet`) profile 100,000/25,000/75,000/10,000 ADA
respectively. Independent parameter review, exact live balance
conservation, and duplicate-claim idempotency remain release gates.

Under pre-commit DA (`docs/midgard/decisions/modular-da-backend.md`), every
committed `StateQueueNode` carries an immutable `da_commitment` validated at
commit time via the deployment's withdraw-zero `da_verifier` script, so there
is no `Unattested` queue state or separate attestation-timeout correction path.

For `committee-v1` deployments, any `Challenged` commitment anywhere in the
pending queue whose availability challenge times out can be removed via
`RemoveUnavailableBlockAfterTimeout` (slashing the DA bond pool and pruning
its suffix). Its immediate predecessor may be the confirmed root or an immature
queued commitment. Both the target and its queue links are authenticated by the
state-queue policy.

The first removal consumes the correction lock, preventing appends and merges
from extending or moving the queue during correction. Each pruning transaction
(`PruneUnavailableBlockDescendant`) removes the target's immediate descendant
and retains the lock for that target. Once the target has no descendants,
terminal removal (`RemoveLastUnavailableBlock`) preserves its predecessor's
data and value, clears that predecessor's next link, and releases the lock. A
terminal target can be removed in one transaction with the lock returning to
Idle. The earlier prefix remains intact; maturity is not a prerequisite for
discarding the suffix. For `celestia-v1` deployments, on-chain availability
challenges are omitted (`availability_challenge = None`).

## Off-chain workflow runtime

The fault-proof package performs retained-DA replay, violation classification,
evidence construction, publication, transaction submission, chain-derived
resume, and removal. Runner factories are defined in
`demo/midgard-fault-proofs/src/workflow/runtime.ts`; the watcher composes the
complete source catalogue in its application. [Off-chain reference](offchain-reference.md)
links those authorities. Classification or topology knowledge alone does not
establish runtime readiness or successful challenge acceptance.

## Trust and release boundaries

- Genesis must publish the intended applied first-step hashes and reference
  scripts; the immutable catalogue cannot repair a bad deployment.
- Challengers require authentic evidence for the full challenge window.
- Post-attestation withholding is remedied by the availability challenge
  ([operations](availability-challenge-operations.md)); its live acceptance is
  a release gate.

- The aggregate reserve remains an optimistic invariant protected by timely
  fault detection and correction.
- A production escape hatch for a halted operator path remains separate
  liveness work.
- Emulator success establishes transaction fit only when the lifecycle uses
  the shared Van Rossem size and ExUnit limits without a local override.
  Real-node, cross-process, and preprod operation remain separate acceptance
  concerns.
