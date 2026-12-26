# 0002 — Canonical V1 Goal economics and margin decision record

- **Status:** ACCEPTED. CG5 may bind these values into the release identity
  after the named consumers pass. Amended 2026-08-31: §2.4 superseded by
  §2.4a (claim registry removed; concurrent fraud proofs permitted).
- **Owner/approver:** repository owner (Philip DiSarro).
- **Consumers:** Q53, Q54, Q61, Q63, W04, W12, W31, C74, C80, W46 (production
  hardware floor, §5.2), and the pooled DA committee
  bond (§2.6; `config/deployments/*.yaml` `da_bond` and the three `timing.da_*`
  pool keys, issues #685–#693). No task may invent a value this record owns.

## 1. Fixed protocol constants (recorded, not chosen)

| Constant                                              | Value                                                                | Source                                                                |
| ----------------------------------------------------- | -------------------------------------------------------------------- | --------------------------------------------------------------------- |
| Canonical V1 block maturity                           | 604,800,000 ms (7 days)                                              | `docs/consensus-profile-v1.md` (exact V1 maturity)                    |
| Execution-dispute case duration D_case, public timing | 210,480,000 ms (58.5 h); minimum maturity 2 D_case + 1               | `onchain/aiken/lib/midgard/validation-dispute-v1.ak`                  |
| Execution reserve                                     | ≥ 20% below measured protocol limits                                 | `docs/consensus-profile-v1.md` §10; `docs/spec/protocol-decisions.md` |
| Maturity fit                                          | correction path opens by ½ maturity (302,400,000 ms); case ends by M | `docs/spec/protocol-decisions.md`                                     |

An execution-dispute case opens by half maturity (84 h) and its game lasts at
most D_case (58.5 h), so a profile that installs the dispute needs maturity of
at least 2 D_case + 1 = 420,960,001 ms (116.9 h); 7 days holds it with a 1.44×
margin.

## 2. Accepted economics

### 2.1 Launch economics

`mainnet` uses the amounts in the table below under the schedule identifier
`mainnet-launch-v1`. They are owner-set and not provisional.

`preprod-public` uses `public-preprod-launch-v1`: a 1,000 ADA operator bond
(owner, 2026-12-22), split in the same proportions into a 250 ADA slashing
penalty and a 750 ADA prover reward, with a 100 ADA inactivity penalty. Test ADA
has no value, so its bonds exercise the mechanism and are not sized to deter
fraud.

| Parameter                     | Value                                                  | Rationale                                                                                                                                       |
| ----------------------------- | ------------------------------------------------------ | ----------------------------------------------------------------------------------------------------------------------------------------------- |
| `slashing_penalty`            | 25,000 ADA                                             | Penalty component of the forfeited bond.                                                                                                        |
| `fraud_prover_reward`         | 75,000 ADA                                             | ≥ 7.5× the prover-cost ceiling below; makes proving strongly profitable.                                                                        |
| `inactivity_slashing_penalty` | 10,000 ADA                                             | Strictly less than `slashing_penalty`, preserving the env constraint that a partially slashed operator still funds the full prover reward.      |
| `required_bond`               | `slashing_penalty + fraud_prover_reward` = 100,000 ADA | Env formula preserved exactly; a fraudulent operator forfeits the full 100k bond, so fraud is unprofitable unless the expected gain exceeds it. |
| Prover-cost ceiling           | 10,000 ADA                                             | Planning bound for full interactive-game fees/collateral; C74 must measure the path and the reward must stay ≥ 3× the measured cost.            |
| Operator wallet floor         | `required_bond` + fee headroom                         | Headroom sized by the W31 worst-case computation.                                                                                               |
| Prover/watcher wallet floor   | W31-computed worst-case sweep funding                  | C80 verifies before any state-changing step.                                                                                                    |
| Per-transaction collateral    | 5 ADA                                                  | Standard; W31 enforces reservation.                                                                                                             |

### 2.2 Bounded-acceptance profile (ACCEPTED, tADA — this Goal's drills only)

The Goal's bounded target-testnet acceptance run uses this scaled profile
exactly. It is a drill-only deployment identity and is never a public launch
profile. This removes a runtime/profile-selection decision from C80 and
preserves the structural relations (`required_bond =
slashing_penalty + fraud_prover_reward`; `inactivity_slashing_penalty <
slashing_penalty`; reward > measured prover cost with margin):

| Parameter                     | Scaled value |
| ----------------------------- | ------------ |
| `slashing_penalty`            | 500 tADA     |
| `fraud_prover_reward`         | 400 tADA     |
| `inactivity_slashing_penalty` | 100 tADA     |
| `required_bond`               | 900 tADA     |

The values in lovelace are respectively `500_000_000`, `400_000_000`,
`100_000_000`, and `900_000_000`. Release evidence records the bounded
acceptance deployment identity and profile. The public launch uses §2.1
verbatim under a distinct deployment identity; no acceptance shortcut lowers
or aliases the public profile.

C80 must fail closed until W31 computes the complete headroom and the correctly
credentialed operator, prover/watcher, DA, collateral, and fee wallets are
funded to their resulting floors. Funding evidence must be gathered from the
live target deployment; no dated balance observation is a reusable readiness
claim. Existing role-wallet funds are not silently reassigned or counted
across credentials.

### 2.3 Exact fraud-slash value routing (ACCEPTED)

The operator-directory node holds one slashable bond tranche. It is the sole
source of the protocol reward and penalty; wallet balancing, change, or the
submitting wallet is not a reward-routing rule. Registration and every transfer
between directory lists create a node holding exactly `required_bond`, or
`required_bond - inactivity_slashing_penalty` after a forced retirement. Later
directory updates may leave more lovelace in a node, so a fraud slash accepts
any node holding at least `required_bond - inactivity_slashing_penalty`.
Every deployment profile sets `required_bond` to
`slashing_penalty + fraud_prover_reward`, with
`inactivity_slashing_penalty < slashing_penalty`. Each transaction carries at
most one operator slash, and no availability-challenge timeout.

- The successful fraud-slash transaction pays exactly `fraud_prover_reward` as
  an ADA-only output to the enterprise address whose payment credential is the
  `fraud_prover` verification-key hash preserved in the authentic fraud-proof
  datum, and sets the transaction fee to what the node holds beyond that
  reward, capped at `slashing_penalty`. A node holding `required_bond` or more
  pays a fee of exactly `slashing_penalty`.
- A node previously inactivity-slashed by exactly
  `inactivity_slashing_penalty` holds the remaining tranche
  `required_bond - inactivity_slashing_penalty` and pays a fee of exactly
  `slashing_penalty - inactivity_slashing_penalty`. Across the two slash
  transactions, the total penalty is therefore exactly `slashing_penalty`.
  Lovelace added to that node raises the fee, up to `slashing_penalty`, so
  the total exceeds `slashing_penalty` only by lovelace added to the node.
- Whatever the node holds beyond the fee and the reward is unconstrained
  change; the SDK returns it to the continued directory anchor. The cap keeps
  the collateral a slasher posts, which grows with the fee, independent of
  what the node holds.
- The prover payment credential must match the immutable computation-thread
  prover identity, which `Init` authenticates with an extra signatory. A
  submitter, change address, stake credential, CLI flag, or first transaction
  signer cannot redirect the reward. The same prover must be an extra
  signatory of the reward-bearing slash transaction. On-chain enforcement, not
  an SDK preflight, establishes both bindings.
- Every reward-bearing fraud-slash reason uses this allocation. Bad-state
  slashing obtains the claimant from the authentic fraud-proof datum. Bad-
  settlement disproof and duplicate-registration slashing add an explicit
  bounty claimant to their canonical redeemer, require that claimant's extra
  signature, and pay the claimant's enterprise address. They never infer the
  claimant from a caller-supplied destination or change address.
- The reward output and the fee come from the node. Inputs used for
  unrelated minimum ADA, collateral, or construction fees balance
  independently and cannot reduce, supplement, or receive the reward.
- For a bad-state fault proof, the reward can be paid only within a
  `RemoveFraudulentBlockHeader` transaction for that header (the bond-consuming slashing arms;
  successor-pruning transactions that carry the slash pay the reward;
  `OperatorAlreadySlashed` and target-block-removal-without-bond pay none). A
  path that pays no reward also does not levy the same penalty again.

The mainnet full/partial allocations are therefore
`100_000_000_000 = 75_000_000_000 + 25_000_000_000` lovelace and
`90_000_000_000 = 75_000_000_000 + 15_000_000_000` lovelace, and the
`preprod-public` ones `1_000_000_000 = 750_000_000 + 250_000_000` and
`900_000_000 = 750_000_000 + 150_000_000` lovelace. The bounded
acceptance allocations are `900_000_000 = 400_000_000 + 500_000_000` and
`800_000_000 = 400_000_000 + 400_000_000` lovelace.

### 2.4 Superseded claim-registry requirement

The owner reversed the singleton claim-registry requirement on 2026-08-31.
§2.4a is the governing rule; Git preserves the retired registry design.

### 2.4a Concurrent fraud proofs are permitted; the bond is the reward boundary (ACCEPTED 2026-08-31)

Duplicate fraud-proof activity against the same fault is **permitted, not
prevented**. Independent provers may run concurrent computation threads
against the same `(fraud category ID, fraudulent header hash)`, and the
resulting fraud-proof success tokens may co-exist indefinitely.

The single boundary that matters is economic, and it already exists
independently of any claim bookkeeping: the reward is payable only out of the
accused operator's bond, the bond lives in that operator's singleton
directory node, and that node is consumed exactly once. The first pruning
transaction that carries the slash pays the one reward; every later path
reaches `OperatorAlreadySlashed` or a no-bond arm and pays none (§2.3, §2.5).
Extra fraud-proof tokens for the same header are therefore harmless but
unrewarded — they authorize removal of a block that is already removed.

Consequently the claim registry is removed from the protocol. Its
`MIDGARD_CLAIM_REGISTRY` hub-policy token, its validator, its Merkle root, and
the `OpenClaim`/`CloseClaim`/`CancelClaim` couplings in computation-thread
`Init`/`Success`/`BurnForCancellation` no longer exist. The hub one-shot policy
now mints exactly two assets, `MIDGARD_HUB_ORACLE` and
`MIDGARD_CORRECTION_LOCK`.

Rationale for the reversal:

- The second idempotency boundary §2.4 claimed was not independent of the
  first in any way that changed an outcome. It suppressed duplicate _tokens_,
  never duplicate _rewards_ — those were already impossible.
- The registry made `Init` a globally serialized, permissioned step while the
  expensive `Continue` steps stayed permissionless. A prover could open a claim
  for a real fault and abandon it, and because a live claim had no timeout and
  only its opener could `Cancel`, no other prover could open one. Requiring
  registry consensus to start a fraud proof is strictly worse for censorship
  resistance than allowing redundant proofs.
- Redundancy is the desired property for a fraud-proof system: more independent
  provers racing the same fault raises the probability the fault is proven at
  all, which is the property the protocol actually depends on.

The correction lock is unaffected and remains the mutual-exclusion mechanism
for multi-transaction state-queue corrections.

### 2.5 Current implementation boundary for Q53

Exact fraud-prover reward routing is implemented in the current state-queue
validator and removal builder:

- the fraud-proof datum supplies the immutable prover credential;
- a bond-consuming slash with a non-zero compiled reward must pay exactly that
  ADA-only amount to the prover's enterprise address and require the prover's
  extra signature;
- zero-reward profiles omit the impossible zero-lovelace output; and
- an already-slashed/no-bond arm cannot pay another reward.

**Implementation update (2026-09-07):** the zero-value and lower-bound
placeholders described by earlier versions of this record have been replaced:

<!-- doc-links:historical -->
- `onchain/aiken/env/default.ak` compiles the mainnet profile: 25,000 ADA
  slash, 75,000 ADA reward, 100,000 ADA required bond, and 10,000 ADA
  inactivity slash.
<!-- doc-links:historical -->
- `onchain/aiken/env/testnet.ak` compiles the bounded profile: 500 tADA slash,
  400 tADA reward, 900 tADA required bond, and 100 tADA inactivity slash.
<!-- doc-links:historical -->
- `onchain/aiken/lib/midgard/operator-directory.ak` checks exact full/partial
  bond and fee allocation; `validators/operator-directory/registered-operators.ak`
  requires the exact registration bond. Reward routing remains in the
  state-queue validator.

These source checks establish implementation, not deployment or live economic
acceptance. Use [testnet readiness](../../public_testnet_readiness.md) and
[proof coverage](../../fault-proofs/coverage-matrix.md) for current remaining
gates; this documentation pass did not run a deployment or economic drill.

Duplicate terminal mints are no longer an open item: under §2.4a they are
permitted, and the single-consumption of the operator's directory node is the
whole reward boundary.

The settlement remainder helper and unrelated SDK penalty constants are not
economics authorities. An F04-approved profile must not be described as deployed or
economics-complete without the corresponding acceptance evidence.

### 2.6 DA committee bond pool (values ACCEPTED for testing; public bond, slash and top-up owner-approved; public grace and floor awaiting owner confirmation)

The DA committee backs every block it attests from one pooled bond
([decision record](da-committee-bond-pool.md)). The deployment profiles carry
these values in their `da_bond` section and three `timing` keys; generation
renders them into `env/*.ak`, and the off-chain manifest parser, SDK and node
require the availability `ParametersV1` amounts to equal them. The challenger
bond is not part of this table: it stays a deploy-time manifest value and alone
must exceed the reserve-coverage floor (the DA bond is no longer forced equal
to it).

| Parameter                     | `mainnet`                                             | `preprod-public`              | Testing (preprod-testing, local-devnet-testing) |
| ----------------------------- | ----------------------------------------------------- | ----------------------------- | ----------------------------------------------- |
| `da_bond_lovelace`            | 100,000 ADA — owner, 2026-10-22                       | 1,000 ADA — owner, 2026-12-22 | 500 tADA                                        |
| `da_slash_penalty_lovelace`   | 25,000 ADA (75,000 ADA reward) — owner, 2026-10-22    | 250 ADA (750 ADA reward)      | 100 tADA (400 tADA reward)                      |
| `da_bond_min_top_up_lovelace` | 1,000 ADA — owner, 2026-10-22                         | 10 ADA                        | 5 tADA                                          |
| `da_bond_pool_floor_lovelace` | 5 ADA — awaiting owner confirmation                   | as `mainnet`                  | 5 tADA                                          |
| `challenge_record_lovelace`   | 27 ADA (measured, below)                              | as `mainnet`                  | 27 tADA (measured, below)                       |
| `da_challenge_window_ms`      | 86,400,000 (24 h) — owner, 2026-10-15                 | as `mainnet`                  | 720,000 (12 min)                                |
| `da_slash_grace_ms`           | 172,800,000 (2 d) — awaiting owner confirmation       | as `mainnet`                  | 300,000 (5 min)                                 |
| `da_bond_withdraw_delay_ms`   | 778,080,000 (9 d 8 min) — awaiting owner confirmation | as `mainnet`                  | 2,380,000 (39 min 40 s)                         |

<!-- doc-links:historical -->
Relations, enforced by profile validation and pinned per profile by
`onchain/aiken/lib/midgard/da-bond-profile.test.ak` (run under every profile in
Aiken CI):

- `da_attestation_timeout < da_challenge_window ≤ block_maturity_duration`;
- `0 < da_slash_penalty < da_bond`; the minimum top-up, pool floor and
  challenge-record lovelace are positive;
- the spec withdrawal-delay form, `delay ≥ max_validity_range +
da_challenge_window + full_response_window + da_slash_grace`, and the
  enforced, stronger form, `delay ≥ max_validity_range +
max(da_challenge_window + full_response_window, block_maturity_duration) +
da_slash_grace`;
- public profiles only (profile validation; no Aiken mirror):
  `da_challenge_window − da_attestation_timeout ≥ 2 × max_validity_range +
confirmation_depth × 20 s × 2`, which is 2 × 480,000 + 1,200,000 = 2,160,000
  ms on public timing. A challenger must first see an apply that landed at the
  attestation timeout at confirmation depth, then land an open whose validity
  range may be a full maximum range wide; the second range covers clock skew
  and the poll-and-submit block. The testing profiles keep 120 s of slack
  (720,000 − 600,000) and are exempt (owner flag);
- every profile but the two 900 s testing profiles: the challenge window, the
  maximum validity range and the full response window end before block maturity
  (86,400,000 + 480,000 + 172,800,000 = 259,680,000 < 604,800,000); this rule
  counts from the challenge window instead of the attestation timeout;
- where `validationTraceDispute` is installed: the same sum ends before half
  maturity, the case open deadline (259,680,000 < 302,400,000), and maturity is
  at least 2 D_case + 1 (420,960,001 ms on public timing). preprod-public
  installs the dispute; mainnet and the 900 s testing profiles exclude it.

**Withdrawal-delay amendment.** An unavailable block can be timed out only once
it is the state-queue head, and its predecessors merge no earlier than their end
time plus block maturity, so the slash grace can start as late as maturity
rather than at the response deadline. The enforced form therefore replaces the
spec form's public 432,480,000 (5 d 8 min with the 24 h challenge window; it
was 605,280,000 with the former 72 h window) with 778,080,000; the testing figure is unchanged because there the
challenge path (720,000 + 880,000 = 1,600,000) already exceeds the 900,000
maturity.

**`challenge_record_lovelace` measurement.** It is the exact lovelace of a
challenge record: the min-UTxO of the largest admitted `ChallengeRecordV1`,
measured with the CML encoder (`min_ada_required`, iterated to its fixpoint) on
a draft encoding of the spec type. The record holds a commitment with 64
tranche descriptors at worst-case field widths, the 32-byte challenge token,
the challenger key hash and two POSIX times, as an inline datum at the
availability script's enterprise address, at `coins_per_utxo_byte` 4,310:

- datum 5,838 bytes, output 5,953 bytes, `(160 + 5,953) × 4,310 = 26,347,030`
  lovelace;
- the same output with a stake credential on the address needs 26,467,710, and
  a pessimistic geometry with 5-byte chunk counts 26,476,330;
- rounded up to a whole ADA: **27,000,000**, about 2.5% above the realisable
  case. The value is exact on chain (`==`), so a `coins_per_utxo_byte` rise of
  more than about 2.5% makes the largest-commitment Opens unbuildable until a
  redeploy (owner flag).

## 3. Finality, retries, deadlines (status per row)

| Parameter                                                        | Value                                                                                                                                                                                                                      | Rationale                                                                                                                                                                                                                                                                                                                                                                                                                      |
| ---------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `finalityDepth` (local_node and external_providers)              | 30 blocks (~10 min Preprod) — **ACCEPTED** for testing and, conditionally, for public launch                                                                                                                               | Within watcher config bounds (1–2,160). It governs anchoring only: the finalized audit anchor of a completed workflow, incident records, and evidence stamps. The public-launch acceptance is conditional on the automated deep-rollback requirement below.                                                                                                                                                                    |
| Fault-proof action inclusion                                     | 1 block — fixed runtime behavior                                                                                                                                                                                           | Fault-proof actions use authenticated inclusion: once a step is included, the next step can be built and submitted under fresh authority. There is no configurable action-depth field. This does not change `finalityDepth`, the release finality policy, or the manifest digest.                                                                                                                                              |
| Cardano security parameter `k` (maximum credible rollback depth) | 2,160 blocks (Shelley genesis `securityParam`, mainnet and Preprod; ≈ 12 h at mainnet density)                                                                                                                             | Recorded fact, not a choice. The watcher config maximum (`finalityDepth`/`rollbackDepth` max `2_160`) already matches it.                                                                                                                                                                                                                                                                                                      |
| Automated deep-rollback handling — **ACCEPTED owner condition**  | A rollback deeper than `finalityDepth` but within `k` triggers automated W13 rewind/replay recovery plus W33 submission reconciliation and an explicit incident record; verification resumes without manual state surgery. | This automation is the condition under which `finalityDepth` 30 is acceptable for public launch: shallow finality for latency, full-`k` automated recovery for safety. W44 must include a deeper-than-finality rollback case.                                                                                                                                                                                                  |
| Rollback handling below `finalityDepth`                          | pending-state rewind (W13), permit invalidation, and submission reconciliation                                                                                                                                             | Spec §3.1.8. Invalidate cached authority, re-observe canonical state, reconcile outstanding submissions, and resume under fresh authority. Reuse suitable signed bytes; rebuild only when necessary. Reconstruct wallet availability from canonical UTxOs and unresolved attempts. Terminal inclusion releases the execution slot but remains recoverable until anchoring; no blanket capital hold until finality is required. |
| Submission retry budget                                          | 5 attempts, exponential backoff capped at 120 s                                                                                                                                                                            | Bounded by §3.3 maturity fit; W33 reconciles ambiguity before any retry.                                                                                                                                                                                                                                                                                                                                                       |
| DA availability-challenge response deadline                      | small payloads (≤ 64 KiB): 3,600,000 ms (1 h) public, 720,000 ms (12 min) testing; full payloads: 172,800,000 ms (2 d) public, 880,000 ms (14 min 40 s) testing                                                            | Profile `timing.da_small_response_window_ms` and `da_full_response_window_ms`, counted from the challenge open's inclusive upper validity bound. Validation requires every window to cover the minimum response budget (confirmation depth, five chained publications of a 64 KiB payload and one poll block, at twice the mean block time).                                                                                   |
| DA challenge window (`da_challenge_window_ms`)                   | 86,400,000 ms (24 h) public — owner, 2026-10-15; 720,000 ms (12 min) testing                                                                                                                                               | An availability challenge must open before `header.end_time` plus this window. Longer than the attestation timeout and at most block maturity (§2.6).                                                                                                                                                                                                                                                                          |
| DA slash grace (`da_slash_grace_ms`)                             | 172,800,000 ms (2 d) public — awaiting owner confirmation; 300,000 ms (5 min) testing                                                                                                                                      | Time the challenger has to land the timeout slash once it is possible: after the response deadline or, when later, once the challenged block is the queue head (its predecessors merge at maturity).                                                                                                                                                                                                                           |
| DA bond withdrawal delay (`da_bond_withdraw_delay_ms`)           | 778,080,000 ms (9 d 8 min) public — awaiting owner confirmation; 2,380,000 ms (39 min 40 s) testing                                                                                                                        | Between BeginWithdraw and CompleteWithdraw; covers the latest possible slash of any block the pool still backs, including the head-only removal amendment (§2.6).                                                                                                                                                                                                                                                              |
| `da_attestation_timeout` (Q61)                                   | 3,600,000 ms (1 h)                                                                                                                                                                                                         | Bounds how long a pending commitment may remain unattested. Timeout removal discards its dependent suffix at any queue position while preserving the earlier prefix. It does not slash (D-L1 recommendation).                                                                                                                                                                                                                  |
| DA retention (`minimumRetentionDays`)                            | 15 days minimum. `preprod-public` and `preprod-rehearsal` require 15 days (`da_transport.retention_days`).                                                                                                                 | The minimum covers maturity (7 d), worst-case proof time (3.5 d) and a margin (4.5 d). Public Preprod and rehearsal keep more history. Joining nodes and watchers verify a confirmed ledger snapshot and replay the blocks above it. `RETENTION_DAYS` controls separate SQL housekeeping.                                                                                                                                      |

## 4. DA-governor floors (Q63, ACCEPTED)

- `da_threshold` ≥ ⌈2·committee_len/3⌉ for committee_len ≥ 1; the governor
  rejects any update below the floor.
- `update_threshold` ≥ ⌈2·owner_len/3⌉ for owner_len ≥ 1; the governor holds no
  separate owner-set minimum, so a lone owner governs at update_threshold 1.
- Mid-flight committee rotation must leave partially signed attestations
  rescuable/refundable (Q63 acceptance).

One-member committee and owner sets are valid with threshold one. Two-key
committees remain the standing test configuration, while single-key bootstrap
emits a rate-limited explanatory warning. Empty sets, zero thresholds,
thresholds above their set size, and malformed or unsorted set encodings
reject.

<!-- doc-links:historical -->

The on-chain authority is
`onchain/aiken/validators/da-params-governor.ak`; its off-chain twin is
`demo/midgard-sdk/src/da-attestation.ts`. Focused parity and rotation coverage
lived in `demo/midgard-sdk/tests/da-governor-safety.test.ts` and the superseded
`demo/midgard-sdk/tests/da-attestation-rotation.test.ts` (replaced by pre-commit
`da-verifier.ak` and `demo/midgard-sdk/tests/da-verifier.test.ts`; see
`docs/midgard/decisions/modular-da-backend.md`).

## 5. Resource ceilings and hardware floors

### 5.1 Local acceptance-topology ceilings (C80, ACCEPTED — this Goal only)

These are enforced _containment caps_ for the bounded target-testnet
acceptance run on the owner's workstation. They exist to keep the acceptance
topology from consuming the host and to prove the workload is boundable. They
are deliberately small and are **not** hardware requirements, sizing
guidance, or a performance claim; W46 and the readiness document must never
present them as production specs.

| Container class           | Memory                     | CPU | PIDs |
| ------------------------- | -------------------------- | --- | ---- |
| midgard-node              | 8 GiB                      | 4   | 512  |
| DA committee node (each)  | 4 GiB                      | 2   | 256  |
| midgard-watcher           | 4 GiB                      | 2   | 256  |
| Postgres (each)           | 4 GiB                      | 2   | 256  |
| Whole acceptance topology | ≤ 28 GiB / ≤ 14 vCPU total |     |      |

### 5.2 Production hardware floor (ACCEPTED)

For production operation of a high-throughput L2 node, the minimum
recommended hardware is:

| Role                                         | Floor                                                                                                             |
| -------------------------------------------- | ----------------------------------------------------------------------------------------------------------------- |
| midgard-node (operator)                      | ≥ 32 GiB RAM, ≥ 16 vCPU (2026 gaming-PC class), NVMe storage                                                      |
| DA committee node, midgard-watcher, Postgres | sized from C74/C86 measured usage plus ≥ 2× headroom; the §5.1 ceilings are containment caps, not recommendations |

This floor is owner-set and ACCEPTED. W46 operational documentation and
`docs/public_testnet_readiness.md` must carry it verbatim; C86 bounded-stress
results refine the non-node role sizing but cannot lower the node floor.

## 6. Acceptance-window check

The drills run on the bounded testing profile, where every DA deadline is
short: a 10-minute attestation timeout, 12- and 14-minute response windows, a
12-minute challenge window, a 5-minute slash grace and a 39-minute pool
withdrawal delay. With those deadlines, journal-resumable parallel drills
(C83/Q57 single-execution rule) and 30-block finality, the complete
C83–C87 sweep is planned ≤ 48 h. The public figures (1 h attestation timeout
and small response window, 2-day full response window and slash grace, 1-day
challenge window, 9-day withdrawal delay) are not drilled inside this window.
Any value change that breaks this bound or a §3.3 threshold reopens this record.

## 7. Accepted values and raise-only measurement triggers

- C74 measures the worst-case prover cost. If the public reward is less than
  3× that measurement, or either profile's reward does not exceed its measured
  end-to-end prover cost, the affected reward is raised and this record plus
  all consumers are reopened; measurement cannot lower an accepted reward.
- W31 computes complete-sweep fee, collateral, minimum-ADA, and retry
  headroom. Its operator-wallet base is exactly `100_000_000_000` lovelace for
  mainnet, `1_000_000_000` for `preprod-public` and `900_000_000` lovelace for bounded acceptance, plus that
  profile-independent headroom. It may raise wallet floors but cannot alter
  bond allocation or select a different economics profile.
