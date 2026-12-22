# Shared deployment profiles

Edit the YAML files here, then regenerate and rebuild. A Cardano network is not
a deployment profile: both `preprod-public` and `preprod-testing` use `Preprod`.

| Profile                        | Cardano network | Economics schedule             |
| ------------------------------ | --------------- | ------------------------------ |
| `mainnet`                      | `Mainnet`       | Mainnet                        |
| `preprod-public`               | `Preprod`       | Public                         |
| `preprod-rehearsal`            | `Preprod`       | Bounded testing                |
| `preprod-testing`              | `Preprod`       | Bounded testing                |
| `local-devnet-testing`         | `Custom`        | Bounded testing                |
| `local-devnet-dispute-testing` | `Custom`        | Bounded testing; test only     |
| `preprod-emulator-testing`     | `Preprod`       | Bounded testing; emulator only |
| `preprod-emulator-curated`     | `Preprod`       | Bounded testing; emulator only |

`preprod-rehearsal` rehearses the public deployment on Preprod before it
launches (owner, 2026-10-29). Every value equals `preprod-public`'s, including
block maturity, every DA window, grace and withdrawal delay, the operator
allow-list, the catalogue and the DA retention, except the economics: its
`economics` section and its `da_bond` amounts are `preprod-testing`'s, under
the same `bounded-acceptance-v1` schedule identifier. Validation and the
runtime treat it as a public profile in every other respect: production
commit-event depth, a listed operator allow-list, the public timing rules,
release provenance and the validator-classification file, TLS-only public HTTP
and public diagnostic redaction. The profile tests compare it field by field
against both source profiles, so a change to either one must be carried into it.

The public profiles use seven-day block maturity and a one-hour operator
shift. `preprod-public` activates a registered operator after 30 seconds;
`mainnet` carries a 30 millisecond registration interval. Testing economics are
explicit; selecting a test network does not select them. [Public-testnet parameters](../../docs/public-testnet-parameters.md)
lists every `preprod-public` value with its unit, profile line and rationale.

Every profile allows twenty minutes for a deposit, withdrawal or transaction
order to be included before an operator can be struck for inactivity. A strike
always cites such an undelivered event; a shift with none cannot be struck, so
an idle network need not commit blocks. Validation requires the negligence
timeout to be shorter than the operator shift, so an event included as a shift
starts can make that shift's operator strikable before the shift ends.

`timing.event_wait_ms` is the delay between a user event's transaction
valid-to and its on-chain `inclusion_time`; no block may include the event
earlier. The public profiles use the worst-case wall time for N Cardano blocks,
3N/f slots at f = 0.05 and one-second slots, 60 seconds per block. `mainnet`
adds the maximum validity range: 3k/f slots + 480 s = 129,600,000 + 480,000 ms,
36 hours 8 minutes (N = k = 2160). A commit lands no earlier than one maximum
validity range before its header end time, so when the commit that includes a
due event lands, the event is at least 3k/f slots old, k blocks deep under the
guaranteed chain-growth bound. `preprod-public` waits 30 minutes (N = 30), which
leaves 22 blocks after the eight-minute validity range. Both live testing
profiles use a fixed five minutes and the emulator profiles ten.
Validation requires each public profile's event wait to be at least the maximum
validity range plus confirmation-depth blocks at twice the 20-second mean block
time: 28 minutes for `mainnet` and `preprod-public`. Every event a block must
include was on L1 at least that validity range less than the event wait before
the commit became valid, so an honest block omits one only if L1 rolls back past
that span. The live testing profiles are exempt: a short L1 fork there can make
an honest block omit an event.

`max_event_validity_range_ms` (600,000 ms on every profile) bounds a tx-order's
L1 validity range: the tx-order mint requires a closed range no longer than it
(`validators/user-events/tx-order-v1.ak`), so the orders due at one inclusion time
were all submitted within that range. Deposits and withdrawals already carry
the shorter `max_validity_range_ms`, which their history-list insertion
enforces. Validation requires `max_validity_range_ms ≤
max_event_validity_range_ms`.

`timing.ledger_retention_ms` is how long each L2 block's ledger root stays
readable off-chain, in the watcher and the node. It is off-chain only: it is
not compiled into the Aiken environment, so it changes no script hash. The only
rule on its value is `ledger_retention_ms ≥ block_maturity_ms`; equal is
allowed (owner, 2026-11-21). `mainnet`, `preprod-public` and
`preprod-rehearsal` use 734,400,000 ms (8.5 days): seven days of maturity plus
36 hours, the 3k/f slots (k = 2,160, f = 0.05) the deepest automatic L1
rollback can span. Every other profile uses its own block maturity, since a
testing profile assumes no deep L1 rollback. Like every profile field, it is
part of the profile digest, so a deployment prepared before the key existed
needs its manifest prepared again.

`da_transport.retention_days` sets the public Preprod and rehearsal DA
retention window to 15 days. The profile digest commits that off-chain
minimum. Changing it changes the profile digest, so prepare and sign a new
manifest for a new deployment. A finalized manifest may promise longer
retention. Keep the agreed window for existing deployments. A fresh node
needs a peer serving the ledger at the L1 confirmed UTxO root and DA for
the blocks above it.
The confirmed head and live queue remain available past the time limit.

The existing economics schedule identifiers are retained as manifest data, not
runtime selectors. Profiles sharing a schedule identifier must have identical
economics. Settle launch parameter choices before deploying; generation does not
authorize deployment or alter an existing deployment.

### Commit-event depth

`l1_finality.commit_event_depth` is the commit-event depth d: an event is
committed only below the commit anchor, the follower block d below the view a
commit is planned at. The profile binds d; the finalized manifest carries it as
`l1Finality.commitEventDepth`, and the node reads it from the profile, not from
an environment variable. Three more `l1_finality` keys give the Cardano
consensus the bounds assume: `security_parameter` (k = 2160),
`active_slot_coeff` (f = `"0.05"`) and `slot_length_ms` (1,000), the
Preprod-like values of every profile. `active_slot_coeff` is a decimal string,
not a number, because the deployment identity's canonical JSON admits only
safe-integer numbers; validation requires its one canonical spelling (no sign,
exponent, leading or trailing zero) and a value in (0, 1]. Under the guaranteed
chain-growth bound, n blocks take at most 3n/f slots, 60,000 ms per block here.
Validation reads k, f and the slot length from the profile, turns f into an
exact rational (`"0.05"` is 5/100) and compares in integers. With W =
`event_wait_ms`, N = `user_events_negligence_timeout_ms` and L =
`max_validity_range_ms`, it requires:

- `0 ≤ d ≤ k`. The follower keeps k blocks of history, and the block just
  above the anchor must not be final.
- On every profile, no inactivity strike. A strike cites one undelivered
  event, with inclusion time I = valid_to + W after the state queue's tail end,
  and its validity range must lie after max(shift start + grace, I + N)
  (`scheduler.ak`, `validate_operator_inactivity_and_get_its_link`). With no
  such event there is no constraint. A commit whose header end E reaches I
  moves the tail end to at least I, after which the event cannot be cited, so
  it suffices that each event's covering commit lands by I + N. E is capped
  at time(A) + W − 1 with A the commit anchor (`commit-anchor.ts`), so the
  event is includable once A is dated after its valid_to, which needs d + 1
  blocks, at most 3(d + 1)·slot/f.
  A commit lands by its TTL E, which is capped at the submit slot's start
  plus L − 61 s (`commitValidityEndTimeCapMs`), so within L of its planning.
  Three bounds follow:
  - W + N ≥ 3(d + 1)·slot/f + L, for an event that is due before it is
    includable;
  - N ≥ L, for an event that is includable before it is due: no commit
    planned more than L − 61 s before I reaches it, and the commit then in
    flight lands before I, so the covering commit is planned by I;
  - grace ≥ L (`new_shift_inactivity_grace_period_ms`), for an event already
    overdue at a shift boundary (I + N ≤ shift start). The threshold there is
    shift start + grace, and the successor that inherits the event can plan
    its covering commit only once its shift starts, so the commit lands within
    L of the shift start, by the threshold. Production profiles (`mainnet`,
    `preprod-public`, `preprod-rehearsal`) set `grace = 1,200,000 ms` (20 min)
    and `N = 1,800,000 ms` (30 min) so the 10-min L1-event batch clamp plus
    `L = 8 min` (`18 min`) fits inside both windows and the 20-min watchdog
    progress window covers the 15-min L2 commit cadence; test profiles keep
    `grace = L = 480,000 ms`. After a fraud removal rolls the tail end back, an event the
    removal re-exposes is held only to shift start + grace, which may already
    have passed; this is by design.
- On every profile, a plannable commit: W − B − slot ≥ 3(d + 1)·slot/f, with
  B = 30,000 ms (`COMMIT_TTL_FUTURE_BUFFER_MS`, the history-commit TTL floor).
  A commit's end time E is capped at time(A) + W − 1 with A the commit anchor,
  and must be at least now + B rounded up to the next slot. When a commit is
  planned, the view's tip is d blocks above A and the next block has not
  arrived, so now is at most 3(d + 1)·slot/f after A; the cap reaches the
  floor whenever the bound holds.
- On `mainnet`, `preprod-public` and `preprod-rehearsal`: W − L ≥ 3d·slot/f, so a due event is d
  blocks deep when the commit that includes it lands.

Each profile uses the largest d all bounds admit:

| Profile                        | No-strike largest d | W − B − slot | Plannable largest d | Production largest d | d    |
| ------------------------------ | ------------------- | ------------ | ------------------- | -------------------- | ---- |
| `mainnet`                      | 2,190 − 1 = 2,189   | 130,049,000  | 2,167 − 1 = 2,166   | 2,160 (tight)        | 2160 |
| `preprod-public`               | 52 − 1 = 51         | 1,769,000    | 29 − 1 = 28         | 22                   | 22   |
| `preprod-rehearsal`            | 52 − 1 = 51         | 1,769,000    | 29 − 1 = 28         | 22                   | 22   |
| `preprod-testing`              | 17 − 1 = 16         | 269,000      | 4 − 1 = 3           | —                    | 3    |
| `local-devnet-testing`         | 17 − 1 = 16         | 269,000      | 4 − 1 = 3           | —                    | 3    |
| `local-devnet-dispute-testing` | 26 − 1 = 25         | 849,000      | 14 − 1 = 13         | —                    | 3    |
| `preprod-emulator-testing`     | 22 − 1 = 21         | 569,000      | 9 − 1 = 8           | —                    | 8    |
| `preprod-emulator-curated`     | 22 − 1 = 21         | 569,000      | 9 − 1 = 8           | —                    | 8    |

The no-strike column divides W + N − L by 60,000 ms, the plannable column
divides W − B − slot and the production column W − L; each rounds down.
Mainnet's d also meets d ≤ k with equality. `local-devnet-dispute-testing`
keeps `local-devnet-testing`'s d = 3, which every bound admits. Production
profiles have N = 1,800,000 and test profiles have N = 1,200,000, with
L = 480,000 on every profile, so N ≥ L holds with at least 720,000 ms to spare.

### Local execution-dispute drill

`local-devnet-dispute-testing` is a test-only profile for drilling the Plutus
execution dispute (`validationTraceDispute`, 00000006) on a local devnet before
its first live run. It is `local-devnet-testing` with the execution dispute
installed and with the values every rule then requires. Only the two 900 s
profiles are exempt from the public timing rules, so this profile is held to
them all:

- 72-hour block maturity, the emulator profiles' value. The longest
  transition-trace thread binds it (252,320,000 ms); the execution dispute
  needs 2 D_case + 1 = 72,440,001 ms.
- an event wait of 880,000 ms, the public floor (maximum validity range plus
  ten confirmation blocks at twice the mean);
- a DA challenge window of 1,960,000 ms, the attestation timeout plus the public
  open-after-apply margin, and the withdrawal delay that follows from it and
  maturity, 259,980,000 ms.

Its dispute values are sized at the profile's declared cadence (f = 0.05,
one-second slots), with the watcher acting at depth 1. A move costs at most one
dependent transaction: one block at twice the 20-second mean, 120 seconds to
build and 30 to submit, 190 seconds. C covers 34 charged moves on one side
(6,460,000 ms). L_d is two worst-case blocks at 3/f slots (120,000 ms). R covers
the 19-transaction one-step resolution of two threads (7,220,000 ms). So
D_case = 36,220,000 ms. Every other value equals `local-devnet-testing`'s. Build
it with `pnpm --dir demo deployment:build local-devnet-dispute-testing` and run
with `MIDGARD_DEPLOYMENT_PROFILE=local-devnet-dispute-testing` and
`NETWORK=Custom`.

### Interactive emulator tests

`preprod-emulator-testing` is selected only by the interactive Vitest projects
in `midgard-fault-proofs` and `mg-challenger`. It uses 72-hour block maturity
and bounded testing economics. Its event wait,
DA challenge window and bond withdrawal delay satisfy the full profile checks.
Emulator tests advance the ledger clock directly; 72 hours of protocol time
adds no wall-clock wait.

The test setup verifies generated profiles and caches a separately stamped
blueprint at `onchain/aiken/build/interactive-emulator/plutus.json`. Its Vite
plugin selects the matching TypeScript profile only within that test project's
module graph. The checked-in selected profile and default `plutus.json` remain
`preprod-testing`; live testing and devnet timings stay unchanged. New interactive
journey files belong in `interactiveTests` in the fault-proof Vitest config.

### Curated emulator tests

`preprod-emulator-curated` is `preprod-emulator-testing` with the stage-0
operator allow-list and the `preprod-public` catalogue, which holds every
category. The list names one key derived from a fixed test seed
(`tests/support/curated-emulator.ts` in `midgard-fault-proofs`). The fault-proof `curated-emulator` Vitest project
selects it the same way and caches its blueprint at
`onchain/aiken/build/curated-emulator/plutus.json`; build it directly with
`node demo/midgard-test-support/curated-emulator.js`. The project's journeys
register a listed and an unlisted operator, initialise a computation thread and
open a DA challenge with keys no profile names, and claim a family with another
category's catalogue membership proof.
New curated journey files belong in `curatedTests` in the fault-proof Vitest
config.

### Public release signing test

The node tools' `preprod-public-release` Vitest project selects `preprod-public`
the same way and caches its blueprint at
`onchain/aiken/build/preprod-public/plutus.json`; build it directly with
`node demo/midgard-test-support/preprod-public-profile.js`. Its one file signs a
release with `sign-deployment-release` and opens it with public listen's release
check.

### Live testing profiles

`preprod-testing` and `local-devnet-testing` use fifteen-minute block maturity,
a thirty-minute operator shift, 30-second registration, and the existing eight-minute
maximum transaction validity. DA attestation has a ten-minute timeout; full
and small responses both have fourteen minutes forty seconds. A
response window opens at the challenge open's inclusive upper validity bound,
so a backdated open cannot shorten it. Validation requires every profile's
windows to cover a minimum response budget: the confirmation depth, the five
chained publications of a 64 KiB payload and one poll block, at twice the
twenty-second mean block time (ten minutes forty seconds for the testing
profiles, 24 minutes for the public ones). The full budget also counts every
bounded wait on the way to an answer;
`demo/da-committee-node/tests/availability-response-budget.test.ts` adds them up
for both testing profiles and both public profiles. The 880-second full
window still holds only about 33 chained publications per tranche at
twenty-second blocks after the ten-block confirmation wait and the poll block,
roughly 460 KB, far short of the 300 publications of a
whole 4 MiB tranche. On these profiles a
challenge against a larger payload cannot be answered in full. Attestation waits
for ten descendant blocks before signing and then lands three
confirmation-serialized transactions, about four and a third minutes on average
at twenty-second blocks (520 seconds at twice the mean, inside the ten-minute
timeout); a single dropped transaction alone costs 160 seconds, which takes that
doubled estimate past the timeout. Economics remain the bounded
testing schedule. The node derives its retention defaults from the DA timeout:
the retention poll runs every quarter timeout (150 seconds) and the L1 view
deadline, `L1_VIEW_FATAL_MS`, is the timeout itself (ten minutes).

`l1_finality.confirmation_depth` selects the L1 confirmation count. The two live
testing profiles use 10 and the emulator profiles
use 3; `mainnet` and `preprod-public` use 30. Raising the testing profiles to
30 also requires longer response and maturity windows. The count is included in
the profile digest and finalized manifest, and runtime services must match it.
The testing counts are a testing policy, not a production security guarantee.
Existing deployments keep their signed finality policy; a changed count applies
to newly prepared manifests, not a reset of deployed state.

Fault proofs are **accepted as non-functional** on the two live testing
profiles, and neither profile provides production
security. Fifteen-minute maturity is shorter than the consensus profile's
`minValidationDisputeMaturityMs` (2 D_case + 1 = 21,560,001 ms, about six
hours) and than the transition-trace proof path. An execution-dispute case
cannot finish inside fifteen-minute maturity, so both live testing profiles
exclude `validationTraceDispute` from their catalogue; validation refuses a
profile that installs it without the maturity it needs.
Automated fault-proof coverage runs in the emulator on `preprod-emulator-testing`
(see [Interactive emulator tests](#interactive-emulator-tests)). L1 inclusion and
node polling add latency, so finalization is not guaranteed at exactly fifteen
minutes.

The local profile targets the real-stack deposit/transfer/withdrawal journey,
two-member DA attestation and public retrieval, automatic merge and reserve payout,
and reconciliation across chain, SQL, cache, and native ledger. It retains the
`Custom` network and bounded economics, with the same protocol timings as Preprod
testing. This profile does not change Cardano slot length or block production;
configure the local chain separately using the verified
Preprod-like consensus and protocol parameters. Faster protocol maturity does not
make a local chain equivalent to an emulator with an advanceable clock.

Before a fresh local deployment, build with
`pnpm --dir demo deployment:build local-devnet-testing`, rebuild the off-chain
packages, and use `MIDGARD_DEPLOYMENT_PROFILE=local-devnet-testing` with
`NETWORK=Custom`. Use the new matching manifest and clean run-specific state; do
not attach the changed constants to an existing deployment. This update retains
the checkout's `preprod-testing` selection; configuring the local profile does not
compile or deploy it. Generation with an explicit profile selects the off-chain
configuration, while `deployment:build` also compiles and binds its blueprint.

### Pooled DA committee bond

The committee backs every block it attests from one pooled bond. Each profile's
`da_bond` section holds its amounts, and three `timing` keys hold its windows:

| Key                                   | `mainnet`               | `preprod-public`        | Live testing profiles   |
| ------------------------------------- | ----------------------- | ----------------------- | ----------------------- |
| `da_bond.da_bond_lovelace`            | 100,000 ADA             | 1,000 tADA              | 500 tADA                |
| `da_bond.da_slash_penalty_lovelace`   | 25,000 ADA              | 250 tADA                | 100 tADA                |
| `da_bond.da_bond_min_top_up_lovelace` | 1,000 ADA               | 10 tADA                 | 5 tADA                  |
| `da_bond.da_bond_pool_floor_lovelace` | 5 ADA                   | 5 tADA                  | 5 tADA                  |
| `da_bond.challenge_record_lovelace`   | 27 ADA                  | 27 tADA                 | 27 tADA                 |
| `timing.da_challenge_window_ms`       | 86,400,000 (24 h)       | 86,400,000 (24 h)       | 720,000 (12 min)        |
| `timing.da_slash_grace_ms`            | 172,800,000 (2 d)       | 172,800,000 (2 d)       | 300,000 (5 min)         |
| `timing.da_bond_withdraw_delay_ms`    | 778,080,000 (9 d 8 min) | 778,080,000 (9 d 8 min) | 2,380,000 (39 min 40 s) |

A slash burns the penalty as fee and pays the rest of one DA bond to the
challenger. The pool floor stays in the pool UTxO for its minimum ADA and never
counts as backing. `challenge_record_lovelace` is the exact lovelace of a
challenge record, the minimum ADA of the largest admitted record; the YAML
comment and the [economics record](../../docs/midgard/decisions/0002-canonical-v1-goal-economics-and-margins.md)
§2.6 carry its measurement. An availability challenge must open before the
block's end time plus the challenge window. The withdrawal delay separates the
two steps of a committee withdrawal, and the timeout slash has the slash grace
to land. The owner set the public challenge window to 24 hours (2026-10-15) and
approved the public bond, slash penalty and minimum top-up (2026-10-22), and
confirmed the slash grace and pool floor for the public testnet (2026-10-28).

Validation requires:

- `0 < da_challenge_window_ms ≤ block_maturity_ms`, so a challenge and a merge
  of the same block are never both valid;
- `0 < da_slash_penalty_lovelace < da_bond_lovelace`, and a positive minimum
  top-up, pool floor and challenge-record lovelace;
- a withdrawal delay of at least the maximum validity range plus the later of
  the challenge response deadline (challenge window plus full response window)
  and block maturity, plus the slash grace;
- on public and interactive emulator profiles, a challenge window of at least
  two maximum validity ranges plus the confirmation-depth budget
  (`confirmation_depth` blocks at twice the 20-second mean), 2,160,000 ms on
  public timing. A challenger must first see a committed block at confirmation
  depth, then land an open whose validity range may be a full maximum range
  wide. The live testing profiles keep a shorter window and are exempt;
- on public and interactive emulator profiles, the challenge window, the maximum validity range
  and the full response window fit before block maturity, so fraud stays
  provable after the latest DA response;
- on every profile that installs the execution dispute (`validationTraceDispute`
  not in `excluded_fraud_proof_categories`), that same sum ends strictly before
  half maturity, because a case opens by block end plus M / 2 (`case_can_open`),
  and maturity is at least 2 D_case + 1, where D_case = 2 C + 2 (2 rounds + 3)
  L_d + R from `dispute_side_clock_ms`, `max_bisection_rounds`,
  `dispute_max_validity_range_ms` and `dispute_resolution_allowance_ms`
  (validation-dispute-v1.ak). On preprod-public that is 259,680,000 < 302,400,000
  and 604,800,000 ≥ 420,960,001. midgard-core repeats this check at load time;
- on public and interactive emulator profiles, block maturity of at least the
  longest transition-trace thread at twice the 20-second mean block interval:
  the proof against the accepted L2 transaction with 819 spend inputs and 780
  of the smallest outputs the replay stages (40 bytes, 7 steps each) takes
  6,308 chained steps, 252,320,000 ms (`maximumTransitionTraceThreadBudgetMs`).
  The emulator profiles' 72 hours hold it with 6,880,000 ms to spare.

The generated environments carry these values as `da_bond_lovelace_v1`,
`da_slash_penalty_lovelace_v1`, `da_bond_min_top_up_lovelace_v1`,
`da_bond_pool_floor_lovelace_v1`, `challenge_record_lovelace_v1`,
`da_challenge_window_ms_v1`, `da_slash_grace_ms_v1` and
`da_bond_withdraw_delay_ms_v1`; `onchain/aiken/lib/midgard/da-bond-profile.test.ak`
checks the relations against each environment, and Aiken CI runs it under every
profile. The availability `ParametersV1` amounts in a finalized manifest must
equal the selected profile's `da_bond` section, so the node takes them from the
profile rather than from an environment variable. The challenger bond stays a
deploy-time manifest value (`MIDGARD_DA_AVAILABILITY_CHALLENGER_BOND_LOVELACE`)
that must cover the maximum publication, settlement and terminal fees.

## Build

From the repository root, with nix installed:

```sh
pnpm --dir demo deployment:build preprod-testing
pnpm --dir demo build
```

The first command validates the selected profile and the other checked-in
profiles, generates the Aiken environments and typed off-chain configuration,
then runs `aiken build --env preprod_testing` with the compiler locked in
`demo/flake.lock` (`scripts/lib/aiken.mjs`). Hyphens in profile filenames become
underscores in Aiken environment names. It records the resolved profile, its
SHA-256 digest, and the blueprint hash in `onchain/aiken/plutus.json.deployment.json`.
It invalidates the previous build record before compiling. The second command checks generated files and builds the TypeScript
workspace. Rebuild off-chain packages whenever the selected profile changes.

Deploy the blueprint and its adjacent build record together. Node blueprint
loading verifies the record against the generated off-chain profile and blueprint
bytes. The Docker image includes both files. A raw `aiken build` is useful for
contract development but does not produce a deployable profile binding.

For generation and drift checking without compilation:

```sh
pnpm --dir demo deployment:generate preprod-public
pnpm --dir demo deployment:check preprod-public
node --test demo/scripts/deployment-profiles.test.mjs demo/scripts/deployment-profiles.retention.test.mjs
```

The checkout's generated off-chain selection is `preprod-testing`. Production
builds must explicitly select their deployment. `env/default.ak` is generated
from mainnet; `env/testnet.ak` remains a generated development alias for
preprod-testing. Every named environment is generated too. Do not edit
generated environments or `demo/midgard-core/src/generated-deployment-profiles.ts`.
`env.ak.template` holds only constants that do not vary by deployment.

Validation rejects unknown fields, incorrect network/name combinations, unsafe or
nonpositive integers, inconsistent bond/reward values, invalid DA timing order,
operator shifts shorter than grace/validity windows or the negligence timeout, incompatible dispute
schedules (with the explicit non-interactive testing rule above), and pooled DA
bond values that break the relations above (challenge window order, slash
penalty inside the DA bond, withdrawal delay, and the public challenge-window
margin), a ledger retention below block maturity, and a commit-event depth
outside the bounds in
[Commit-event depth](#commit-event-depth). Digests use SHA-256 over recursively
key-sorted JSON, independent of YAML formatting and key order.

## Runtime and manifests

Select the profile at runtime:

```dotenv
MIDGARD_DEPLOYMENT_PROFILE=preprod-testing
NETWORK=Preprod
```

The runtime selection and network must match the compiled profile. Economics come
from that profile. Existing operator bond and slash settings, if supplied, must
equal the generated values; they cannot override a profile.

Finalized manifests include `deploymentProfile` and `deploymentProfileDigest` in
their authenticated identity, alongside the actual blueprint and script hashes.
Readers reject missing, changed, or mismatched profiles, networks, economics,
and timing. Validators receive compiled constants and never
read YAML.
