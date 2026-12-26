# Operations alerts

Each alert in the Prometheus rules of the node, the watcher and the public stack
has one section here: what it means, what to check first, what to run, and when
to escalate. The rules live beside the services they watch:

- [`demo/mg-sequencer/alert-rules.yml`](../../demo/mg-sequencer/alert-rules.yml)
  reads the node's metrics. The node exports them only when started with
  `listen --with-monitoring` (port 9464, scraped by
  [`prometheus.yml`](../../demo/mg-sequencer/prometheus.yml), which loads the
  rules).
- [`demo/mg-challenger/alert-rules.yml`](../../demo/mg-challenger/alert-rules.yml)
  reads the watcher's `GET /metrics`. That endpoint is on the watcher's
  loopback operations server (`operationsEndpoint` in the watcher process
  configuration), so the Prometheus that loads these rules runs on the
  watcher's host.
- [`demo/midgard-node-tools/config/public-alert-rules.yml`](../../demo/midgard-node-tools/config/public-alert-rules.yml)
  covers a public stack as a whole: that every service answers its scrape, and
  what `mg-node`, the DA members and the user check report. The public stack's
  Prometheus loads all three files.

Thresholds and `for` durations are starting values; tune them to the
deployment's block cadence. In the commands below, `$NODE` is the node's HTTP
address and `$OPS` the watcher's `operationsEndpoint` (for example
`http://127.0.0.1:7402`).

An alert names a symptom; the node's `GET /readyz` and the watcher's
`GET /v1/status` name the cause. Read those before acting. On the public
deployment profiles (`preprod-public`, `mainnet`) the node's `/readyz` keeps
each detail's code and drops its free text; the node log carries the rest.

## Where alerts go

A public stack runs Prometheus (`127.0.0.1:9090`) and Alertmanager
(`127.0.0.1:9093`) on the stack's host. Every firing alert shows there. To
notify a person as well, give the stack two URLs in private files:

- `public.alertWebhookUrlFile` receives every alert. `critical` alerts are
  pages: they repeat hourly until they resolve. `warning` alerts repeat daily.
- `public.alertHeartbeatUrlFile` receives the always-firing `Watchdog` about
  every four minutes, and nothing else.

Either may be `null`. The stack then starts and prints a warning: without the
webhook nobody is notified, and without the heartbeat nothing reports the loss
of the host. Set both before sharing a deployment with others.

**The webhook.** Alertmanager sends its
[webhook JSON](https://prometheus.io/docs/alerting/latest/configuration/#webhook_config)
as a POST. Each alert in it carries `labels.severity`, `annotations.summary` and
`annotations.runbook`. The receiver must notify a person, and should wake one
for `critical`.

- An on-call service with a Prometheus or Alertmanager integration gives you a
  URL that accepts this JSON. Put that URL in the file.
- A chat endpoint (Slack, Telegram, Discord) expects its own message format and
  refuses this JSON. Put a relay in between: a small service of yours, or a
  hosted automation, that takes the POST and sends the summary on. The file
  holds the relay's URL, which may be plain `http://` when the relay listens on
  `127.0.0.1` of this host. Any other URL must be `https://`.

The URL usually carries a token, so keep the file at mode 0600. The stack never
prints its contents.

**The heartbeat.** Alerts cannot report the loss of the host they run on.
Create a check at a heartbeat (dead-man's switch) service that accepts a POST,
with a period of 5 minutes and a grace of 10, and put its ping URL in the file.
Use one check per stack: a check two stacks share stays quiet while either calls.
Have that service notify the same people by a route that does not depend on
this host. Its URL must be `https://`: a monitor on this host would stop with
it.

After a change to either file, rerun the stack: it recreates Alertmanager. Then
[prove that alerts reach a person](../../docs-site/content/docs/operators/node/preprod-public-deploy.mdx#prove-that-alerts-reach-a-person).

## Node alerts

### MidgardCommitLag

**Meaning.** The node has had work to commit for more than twenty minutes, and
no operator's block has landed in that time
(`midgard_commit_waiting_since_ms`; beyond the 15-minute production commit
cadence). Users' transactions are not reaching blocks. The wait is counted from
the node's start after a restart, and a node that is off shift reports it too.

**First checks.**

```bash
curl -s "$NODE/readyz"
```

Read `reasons`, `livenessReasons`, `blockCommitmentCoordination`,
`commitPlanningProgress`, `commitDaFramePressure` and `l1Follower`. A named
liveness reason or follower hold is the cause; the commit worker waits on it.

**Action.** Resolve the named reason (an L1 provider, Postgres or DA committee
outage clears by itself once the dependency is back). Do not edit the
database.

**Escalate** when `/readyz` names no reason that explains the lag, or the lag
persists after the named dependency has recovered.

### MidgardCommitSchedulerAlignmentFailing

**Meaning.** Work is waiting to be committed, but for ten minutes every commit
tick failed to align the L1 scheduler before the commit worker
(`midgard_liveness_reason_age_ms{source="commit_scheduler"}`). The node cannot
take its scheduler turn, or push an expired turn on to the next operator, so
its users' transactions are not reaching blocks. The node logs the same
failure at error level after ten minutes.

**First checks.** `GET /readyz` names the reason
`commit_scheduler_alignment_failed`; its `livenessReasons` entry carries the
first line of the last failure. Common causes: an operator wallet with no
plain ADA to pay the scheduler transaction, an L1 provider that cannot read
the scheduler or operator lists, or a registered operator due for activation
that blocks the scheduler's rewind.

**Action.** Fix what the detail names (fund the operator wallet, restore the
provider, or activate the registered operator). The next tick that aligns or
waits clears the reason. Do not edit the database.

**Escalate** when the detail names none of these, or the reason stays raised
after its cause is fixed.

### MidgardCommitPlanningCatchUp

**Meaning.** For 30 minutes the commit planner has selected catch-up plans
(`midgard_commit_planning_catch_up` is 1; it reads 0 while the commit pipeline
is idle or once the last plan is older than the age limit `/readyz` applies to
it): the L1 event backlog (deposits,
withdrawals, forced orders) exceeds one block, so each block commits a
window of events that stops short of the block time and includes no ordinary
L2 transactions until the backlog clears.

**First checks.** `commitPlanningProgress.planned` in `GET /readyz` shows the
plan: `mode`, `selectedEndTimeMs`, `eligibleEventCountLowerBounds` and
`selectedEventCounts`. Check that consecutive readings advance
`selectedEndTimeMs`.

**Action.** None while the window advances: catch-up ends by itself. The
node's error log names `catch_up_da_frame_hold` or
`catch_up_instant_exceeds_cap` when a single event instant cannot fit a
block.

**Escalate** when the selected window stops advancing or either log alarm
appears.

### MidgardForcedAdmissionDivergence

**Meaning.** The node's off-chain admission screen refused a forced order the
chain admitted (`forced_admission_divergence_total` increased, labelled
`refusal_code`). The on-chain check and its off-chain twin disagree. The
order is still ingested and classified, and the node stays ready.

**First checks.** `GET /readyz` lists the latest divergent orders as
`forced_admission_divergence:<orderIdHex>:<refusalCode>` details (a public
profile shows the code alone), and the node logs one
`ForcedAdmissionDivergence` error event per order.

**Action.** Record the order id, refusal code and log event. Do not change
node state.

**Escalate** every occurrence to the protocol developers, with the order id,
refusal code and deployment manifest.

### MidgardL1EventRefusals

**Meaning.** The node's L1 follower leaves L1 events out of ingestion
(`midgard_l1_event_refusals`, labelled `reason`):

- `l1_event_undecodable`: an event that does not decode into the node's row.
  The node stays ready; `/readyz` names the count as a detail.
- `l1_event_identity_conflict`: an event whose public id has a local row
  under another admission. It is a follower hold until a chain change lifts
  it.

Both read 0 while the follower is not running; `/readyz` then names the
follower's own state.

**First checks.** `l1Follower.readiness` in `GET /readyz`, and the node log
line `event refused (<reason>): ...` for each event.

**Action.** None in node state: the follower re-reads on every chain change.

**Escalate** any `l1_event_undecodable` (a decoder disagrees with the chain),
and an `l1_event_identity_conflict` that survives past L1 finality.

### MidgardMergeFailures

**Meaning.** For ten minutes the node's merge attempts have kept failing
(`merge_failure_count` keeps rising). The counter counts an attempt that could
not read or fund from the merge wallet, failed its merge build, or refused the
oldest block's candidate check. Blocks still commit, but the state queue grows
and nothing reaches the confirmed state. A failed submission or confirmation
is not counted here; it shows in the log as `Submit tx error` or
`Confirm tx error`.

**First checks.** The node log around each attempt: an `E_MERGE_` code names
a refused candidate check or build; `No operator wallet inputs available to
fund state_queue merge tx` and `Failed to read the merge wallet view` name the
merge wallet. Read `midgard_wallet_plain_lovelace{role="merge"}` too (see
[MidgardWalletBalanceLow](#midgardwalletbalancelow)).

**Action.** Fund the merge wallet when it is empty, and restore the L1
provider or Postgres when the log names one. The next merge attempt picks the
change up.

**Escalate** any `E_MERGE_` code, and failures that continue once the merge
wallet holds funds and the provider answers.

### MidgardTxExpiring

**Meaning.** At least two L1 transactions the `listen` process submitted
expired unconfirmed within 30 minutes (`midgard_tx_expired` keeps rising):
the transaction's upper validity bound lies the deployment's confirmation
depth under the observed L1 tip while every one of its inputs is still
unspent, so it did not land. In `listen` it mainly counts startup and
operator-verb transactions; the operation that built one rebuilds it from
fresh chain state at once, and a rebuild that expires too means L1 is not
including the node's transactions within their validity windows. One expiry
alone does not fire the alert. After a restart the counter's first expiry is
not seen, so the alert fires one expiry later.

The operator watchdog's strikes and force-retires are not counted here. They
are waited on inside a 180 s L1 control-plane hold, which ends before their
bound can lie the confirmation depth under the tip. An unconfirmed one shows
as the watchdog skip `control_plane_hold_timeout` instead, and after three in
a row as the readiness reason `l1_control_plane_hold_timeouts:operator_watchdog`.
The next watchdog tick rebuilds it from the current operator set, spending the
same scheduler or operator node, so at most one of the two lands.

Only the `listen` process is scraped. The one-shot commands (operator
register, activate, retire, recover-bond, force-retire, slash-duplicate and
strike, and protocol initialization) rebuild an expired transaction once too,
but their expiries reach only that command's log, never this alert.

**First checks.** The node log: `Transaction expired` names each transaction,
its bound and the tip slot. For a one-shot command, its own output shows
`rebuilding from fresh chain state`, or `rebuild(s) allowed are used up` when
it gave up. Read `/readyz` for the `l1Follower` tip, and the L1 node's own
block production: long gaps between blocks are the usual cause. A wait whose
L1 reads stop answering logs `Transaction <hash> is undecided:` with the
reads that fail (status, tip, ancestry or inputs), again only when that set
changes, and `its confirmation reads decide again` once they all answer; it
neither expires nor confirms in between.

**Action.** Restore L1 block production or the provider the node reads its
tip from. A one-shot command that gave up (`TxExpiredError`) is safe to run
again: it re-reads the chain and skips what already landed.

**Escalate** when transactions keep expiring while L1 produces blocks
normally.

### MidgardSettlementStalled

**Meaning.** The stateless settlement runner on `mg-sequencer` has finalized
deposits or withdrawals ready on L1 (`readyDeposits > 0` or
`readyWithdrawals > 0`) that are not clearing, or its loop reported an error
(there is no `settlement_jobs` / `settlement_attempts` Postgres queue). Block
production is unaffected, and users can always self-settle any finalized
withdrawal permissionlessly via `midgard-user claim-payout`.

**First checks.** Read `GET /readyz` on `mg-sequencer` for `settlement`:
`state`, `inFlightTxs` (bounded by `MAX_IN_FLIGHT_SETTLEMENT_TXS = 4`),
`readyDeposits`, `readyWithdrawals`, `detail`, and `workerFailures` (`count`,
`since`, `last`).

**Action.** Fix what `detail` or `workerFailures.last` names (L1 provider
reachability, settlement wallet plain ADA, or reserve liquidity/fragmentation).
On the next tick the runner re-derives all unretired work directly from L1 and
resumes.

**Escalate** when ready items persist after provider and wallet health recover.

_(Note: `MidgardSettlementStalled` is an operator runbook condition read from
`GET /readyz`; `alert-rules.yml` alerts on `MidgardWalletBalanceLow` for the
settlement wallet and `MidgardLivenessReasonPersistent` for worker failures.)_

### MidgardWalletBalanceLow

**Meaning.** A node role wallet holds less plain ADA (outputs with no token
or script reference; a tag datum on a refund does not matter) than its
transactions need for five minutes. The
`role` label names the wallet; the balance is
`midgard_wallet_plain_lovelace` and the requirement
`midgard_wallet_required_lovelace`. Both are read from the wallet view the
node builds its transactions from, every five seconds.

| `role`             | Requirement                                                                                                                                                                                                        | Short of it                                             |
| ------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ------------------------------------------------------- |
| `operator`         | The defense reserve [validation-trace-defense.md](../../demo/mg-sequencer/docs/validation-trace-defense.md) asks for (2 × 82.4 + 5 + 10 ADA) plus one commit's 3 ADA block-node min-UTxO headroom, about 182.8 ADA | Commits, or a validation-trace Defend, cannot be funded |
| `merge`            | No requirement of its own; the 5 ADA collateral a merge presents (the collateral floor)                                                                                                                            | Merges fail; see MidgardMergeFailures                   |
| `settlement`       | No requirement of its own; the 5 ADA collateral a settlement transaction presents (the collateral floor). Exported only when the node has a settlement wallet                                                      | Settlement ticks fail; see MidgardSettlementStalled     |
| `reference_script` | None: publication tops it up from the operator wallet                                                                                                                                                              | No rule                                                 |
| `defense_pocket`   | None: an empty pocket is its normal state, and a Defend pays it its collateral output                                                                                                                              | No rule                                                 |

The `reference_script` and `defense_pocket` balances are exported for reading
only; the rule never fires for them.

**First checks.**

```bash
curl -s "$NODE/readyz"
```

A wallet that cannot fund pending work also shows there (for example
`validation-trace-defense-underfunded` with its shortfall).

**Action.** Send plain ADA to the named role's wallet. The alert clears on the
first sample after the funds land in the wallet view.

**Escalate** when the balance keeps falling after a top-up with no matching
commits, merges, settlements or Defends in the node log.

## Watcher alerts

Some alerts in the watcher's `GET /v1/status` (`activeAlerts`) are kept one
subject per state-queue header: `da_fetch_failure` (a retained-DA fetch for the
header failed), `validation_trace_replay_stuck` (a script re-execution in the
header keeps failing the same way), `fault_detector_failed` and
`proof_family_coverage_gap`. Each clears by itself, with no restart or operator
action, when the header gets its own outcome or leaves the observed state
queue, including when an L1 rollback drops the header: each decision pass
clears every one of them for each header that is no longer queued. For
`da_fetch_failure`, a header still counts as queued while any DA fetcher of
the watcher may still fetch it: availability while it holds the header
pending at release depth, and the replayed ledger, once a replay asked for
the header's payload, until its ledger store is found to hold the header's
ledger or the L1 follower no longer shows the header (one removed or rolled
back, or one pruned after it left the ledger window). The same holds for every other clear of
`da_fetch_failure`: the header's own outcome, and a later header deferring on
the header's missing payload, whose own `pending_da` record keeps the wait
visible without holding readiness. Either clears the alert at once when no
DA fetcher names the header, and otherwise once none does, even while the
header is still queued. A failed fetch after that clear stands again.
`unproven_fault_merged` is also one subject per header, but it never clears
([MidgardWatcherUnprovenFaultMerged](#midgardwatcherunprovenfaultmerged)).
`da_fetch_failure` and `validation_trace_replay_stuck` have no rule of their
own: an active `da_fetch_failure` holds readiness until 180 seconds after its
latest failed fetch, whether its header is queued, pending for availability
or merged ahead of the replay checkpoint, and `validation_trace_replay_stuck`
never holds readiness. A failed fetch the replay checkpoint needs also holds
readiness as `replayed_ledger_source_pending` for as long as it fails.

### MidgardWatcherReplayRootMismatch

**Meaning.** A confirmed block's events, replayed over its parent's ledger,
do not open the root its header commits (or the block does not start from its
parent's root). The watcher replays every confirmed block above the last one
it verified, whether or not its store already holds the root the block
commits, and keeps that verified head in the replayed-ledger store across
restarts. The `root_mismatch` alert is active, the watcher holds its replay
checkpoint (`/readyz` names `replayed_ledger_checkpoint_pending` and
`active_alert`), and the watcher logs one `replayed_ledger_root_mismatch`
error per such block. The alert clears once the ledger advances to the
confirmed state again. A confirmed block whose replay itself is refused is
[MidgardWatcherConfirmedReplayRefused](#midgardwatcherconfirmedreplayrefused).

A confirmed block below the confirmed head that can no longer be replayed is
passed and logged once as a `replayed_ledger_confirmed_unverified` warning
naming the header hash and the cause: `payload-not-retained` (every
configured DA source answered that it holds no payload of the block),
`parent-ledger-not-held` (the ledger the block starts from is neither held
nor derivable) or `header-not-held` (the L1 follower no longer holds the
header, so neither it nor the confirmed blocks below it were replayed). The
warning holds nothing and raises no alert. A block is passed for its payload
only when every configured DA source answers that it holds none: one that
does not answer, or serves a payload that does not verify, is waited for as
`replayed_ledger_source_pending`. The confirmed head's own payload is always
waited for.

**First checks.**

```bash
curl -s "$OPS/v1/status"
curl -s "$OPS/v1/diagnostics?kind=alert"
```

`replayRefusals.rootMismatch` in `/v1/status` names the header hash, the kind
(`root-mismatch` or `parent-mismatch`) and the detail. Check `l1Readiness`
and the L1 source status: a follower still catching up or a rollback in
progress resolves by itself.

**Action.** Keep the watcher running and preserve its state directory. Do not
delete or edit the replayed-ledger store
(`replayed-ledger-<hub-oracle policy id>.sqlite` in the journal directory).

**Escalate** at once when the alert lasts past the next confirmed-state
advance: the watcher's replay and the confirmed state disagree, and the
watcher cannot classify later blocks until they agree.

### MidgardWatcherReplayedLedgerRootLost

**Meaning.** The watcher's replayed-ledger store
(`replayed-ledger-<hub-oracle policy id>.sqlite` in the journal directory) no longer
holds a ledger that the retention window keeps and that this process had
held. The `replayed_ledger_root_lost` alert is active, and the watcher logs
one `replayed_ledger_root_lost` error per lost root. The watcher derives a lost
ledger again from its retained DA payloads on the next lookup that needs it;
the alert clears once the store holds every lost root again, or once the
window no longer keeps it. It never holds readiness.

**First checks.** The `replayed_ledger_root_lost` errors in the watcher log
name each root. Check that nothing else writes to the journal directory and
that the disk is healthy.

**Action.** None while the alert clears by itself. A lost ledger whose
blocks' payloads are no longer retained cannot be derived again; such a
lookup then waits as `replayed_ledger_source_pending`.

**Escalate** when the alert recurs on a watcher whose journal directory
nothing else touches: the store is losing ledgers it was asked to keep.

### MidgardWatcherConfirmedReplayRefused

**Meaning.** While moving its replay checkpoint to the confirmed state, the
watcher refused to replay a block (`replay-refused`), for example because
its payload could not be read as a block. The checkpoint stays held. Every
confirmed block above the last verified one is replayed, so this also names
a merged block whose events the replay refuses while the store already holds
the root the block commits.

**First checks.** `replayRefusals.recent` in `GET /v1/status` and the
watcher's `replayed_ledger_refused` warning name the header and the detail.
Check retained-DA reachability (`retainedDaTransport`, `da_fetch`
diagnostics).

**Action.** Restore the retained-DA sources if they are failing; the next
advance retries.

**Escalate** when the refusal repeats for a header whose payload is reachable.

### MidgardWatcherBlockReplayMismatch

**Meaning.** A committed block's replay was refused while the watcher
classified it: its replay does not open the root its header claims, or does
not start from its parent's root. This is the path fault proofs exist for;
the counter only records that the watcher saw it.

**First checks.** `replayRefusals.recent` in `GET /v1/status` names the
header. Follow the proof in `GET /v1/diagnostics?kind=proof_step` and in
`supervisor` of `/v1/status`.

**Action.** None while the watcher proves the fault. The fault-proof alerts
below cover a proof that does not land.

**Escalate** when no proof objective appears for the header.

### MidgardWatcherL1EventRefusals

**Meaning.** The watcher's L1 follower refused user orders the on-chain
observer admitted (`l1_user_event_refused`), or could not read its refusals
(`l1_event_refusals_unreadable`). Every refused order was admitted on chain,
so a refusal is a disagreement between the decoder and the chain.

**First checks.** `l1Degradations` in `GET /v1/status` gives the count per
refusal reason and the newest refusal; `/readyz` names it until it is k deep
and pruned.

**Action.** None in watcher state.

**Escalate** every `l1_user_event_refused` to the protocol developers with the
newest refusal's detail.

### MidgardWatcherChecksStopped

**Meaning.** The watcher's L1 follower refuses a read that classifying a block
needs, so neither that block nor any after it is checked, and the watcher is
not ready (`classification_l1_refused:<reason>`). Faults in those blocks go
unproven by this watcher, whatever its wallet holds.

**First checks.** `l1Readiness` in `GET /v1/status` names the block and the
refused read. `<reason>` is `beyond_retention` or `point_beyond_retention`
when the history was pruned. Any other reason is a follower or configuration
defect.

**Action.** The watcher retries on its own and clears the reason once the block
is classified. While the refusal repeats, start another watcher with an empty
state directory: it reads the whole deployment from the manifest's L1 origin
and checks every block still open to challenge. Keep the first one's state
directory if it holds an open proof.

**Escalate** with the detail when the reason is not one of those two, when a
freshly started watcher is refused the same read, or when a block's challenge
window would close first.

### MidgardWatcherProofSubmissionFailure

**Meaning.** The watcher could not land a fault-proof transaction
(`proof_submission_failure` alert): a submission failed or an objective was
quarantined. A quarantine's alert
clears once the objective leaves quarantine: a run meets another outcome, or
the objective settles, including when its header leaves the observed queue
between retries. A settled objective is not retried.

**First checks.**

```bash
curl -s "$OPS/v1/diagnostics?kind=alert"
curl -s "$OPS/v1/diagnostics?kind=proof_step"
```

**Action.** Submission is automatic and retried by the watcher; fix the cause
the diagnostics name (prover wallet funds, L1 provider). See the
[challenger runbook](../fault-proofs/challenger-runbook.md#5-when-a-proof-does-not-land).

**Escalate** when the alert stays active after the cause is fixed.

### MidgardWatcherProofHeld

**Meaning.** The watcher holds a fault-proof objective; the `reason` label
names why:

| `reason`                            | What holds it                                                             | What clears it                               |
| ----------------------------------- | ------------------------------------------------------------------------- | -------------------------------------------- |
| `fault_proof_objective_quarantined` | A run stalled or met an integrity error of its own; retried on a backoff  | Another outcome, or its objective settling   |
| `fault_proof_start_deadline_passed` | The header matured with nothing of ours landed                            | Its header leaving the finalized state queue |
| `fault_proof_l1_refused:<reason>`   | The L1 source refused a read the proof needs (for example pruned history) | The next run whose reads the source answers  |

**First checks.** `l1Readiness` and `supervisor.journalDecisionMissing` in
`GET /v1/status` give each held objective as `<category>/<headerHash>` with
its detail.

A pause on prover funding pages
[MidgardWatcherProverFundingUnavailable](#midgardwatcherproverfundingunavailable)
instead.

**Action.** Keep the watcher running: every hold except the two
deadline-bound ones clears by itself.

**Escalate** `fault_proof_start_deadline_passed` at once: the header matured
unproven, and no removal can land any more. If the header merged, its block is in
confirmed state and
[MidgardWatcherUnprovenFaultMerged](#midgardwatcherunprovenfaultmerged) fires;
escalate as that section says. Escalate a
`fault_proof_l1_refused:<reason>` hold that persists across observations:
history the L1 source has pruned does not come back.

### MidgardWatcherProverFundingUnavailable

**Meaning.** A fault-proof objective is paused because the prover wallet
cannot fund its next transaction (`prover_funding_unavailable` alert, one
subject per objective). The watcher keeps observing the objective; the
readiness reason `prover_funding_unavailable` names it as
`<category>/<headerHash>` with the funding error. The alert clears once a run
meets something else, as the first run after a top-up does, or once the
objective settles.

A prover wallet with no spendable coin at all makes the watcher not ready
before any fault asks for a proof: readiness reason `prover_wallet_empty`,
with the funding address in its detail. It raises no alert of its own and
clears once the wallet holds a plain-ADA coin.

**First checks.** `l1Readiness` in `GET /v1/status`, and the prover wallet's
plain-ADA coins at its funding address (a coin holding a token or a
reference script is never spent, a refund's tag datum does not matter; one
reserved pool of coins funds a transaction and posts its collateral). Proof
materials sit at the prover's proof-materials address and are never funding.

**Action.** Top up the prover wallet with plain-ADA coins at once: the proof
still has to land before its header matures, and `supervisor.deadlineHealth`
and `remainingSafeStartMs` count the paused objective.

**Escalate** when the alert stays active after a top-up, or when
[MidgardWatcherProofStartedLate](#midgardwatcherproofstartedlate) fires with
it.

### MidgardWatcherProofStartedLate

**Meaning.** A fault proof ran after its header's latest safe start
(`maturity_deadline_risk` alert), whether it started then or signed a step
before. The latest safe start is a margin: the state queue accepts a
completed fraud-proof removal until the header matures, so until then the
watcher keeps every right an on-time run has: a fresh submission for each
later step, and a new attempt for a signed step whose validity lapsed. The watcher writes
one error line naming the objective, and the readiness reason
`fault_proof_started_late` names it as `<category>/<headerHash>` with its
latest safe start and its maturity. A restarted watcher raises both again on
the objective's first run, before or after maturity. The alert clears when the correction is
included, another record resolves the objective, or the header leaves the
queue. At maturity an objective with nothing landed is held as
`fault_proof_start_deadline_passed`
([MidgardWatcherProofHeld](#midgardwatcherproofheld)).

**First checks.**

```bash
curl -s "$OPS/v1/status"
curl -s "$OPS/v1/diagnostics?kind=proof_step"
```

`supervisor.remainingSafeStartMs` is negative; the readiness detail gives the
maturity time.

**Action.** Remove whatever slows the proof at once: prover wallet funds
([MidgardWatcherProverFundingUnavailable](#midgardwatcherproverfundingunavailable)),
L1 provider latency, retained-DA reachability.

**Escalate** at once to the other challengers: proving is permissionless, and
another challenger can prove the same fault before maturity.

### MidgardWatcherProofDeadline

**Meaning.** A fault proof's deadline is at risk (`deadline_at_risk`) or can
no longer be met safely (`deadline_unsafe`). The watcher keeps running; a
restart would meet the same deadline. A fault whose removal has landed no
longer counts, even while that removal waits for finality.

**First checks.** `supervisor.deadlineHealth` in `GET /v1/status`
(`at_risk` or `unsafe`) and the objectives the supervisor lists.

**Action.** Remove what slows the proof (prover wallet funds, L1 provider
latency, retained-DA reachability).

**Escalate** `deadline_unsafe` at once.

### MidgardWatcherFaultDetectorFailed

**Meaning.** A fault-proof family's replay of a committed block failed in a
way a retry would only repeat, and the header it failed on is still not
decided. The watcher withholds that family's result and decides the header
from the other families. When they find a provable fault the header is decided
in the same pass, and the `fault_detector_failed` alert (one subject per
header, informational: it does not hold readiness) is raised and cleared
together. It stays active when nothing else decides the header: the header is
recorded `failed` and the bridge proves nothing after it until the follower
moves or rewinds, so a later faulty block can merge unproven. A later replay of
another header, by the same family or any other, does not clear it. It clears
by itself, with no restart or operator action, when the header gets its own
outcome (decided, proven, removed, merged or past its horizon) or leaves the
observed queue, including when an L1 rollback drops the header: each decision
pass clears it for every header that is no longer queued, as it does every
other per-header alert ([Watcher alerts](#watcher-alerts)). A failure the decision pass retries or
defers (an L1 source or the retained DA not answering, a held script
re-execution, a local replay fault, a store connection dropping) never raises
it. Each withheld result writes one error line with `reason`
`fault_detector_failed`, naming the `family`, the `headerHash` and the error
`detail`, whether or not the alert stays active.

**First checks.**

```bash
curl -s "$OPS/v1/diagnostics?kind=alert"
curl -s "$OPS/v1/diagnostics?kind=verification"
```

The watcher log's `fault_detector_failed` lines name the family and the error;
the verification record with outcome `failed` names the header.

**Action.** Keep the watcher running and preserve its state directory. A
restart replays the header with the same detector and fails the same way.

**Escalate** every occurrence at once to the protocol developers with the
header hash, the family and the error detail: a detector that cannot replay a
committed block is a watcher defect, and while the alert stands no later
header is proven.

### MidgardWatcherProofFamilyCoverageGap

**Meaning.** The watcher classified a committed block as unprovable: its
earliest finding is one no installed fault-proof family proves.
The `proof_family_coverage_gap` alert is active, one subject per header, and
holds readiness (`active_alert`). The watcher keeps classifying and proving
the later blocks. The alert clears by itself when the header is decided
otherwise, merges, is removed, or leaves the observed state queue.

**First checks.**

```bash
curl -s "$OPS/v1/diagnostics?kind=alert"
curl -s "$OPS/v1/diagnostics?kind=verification"
```

The verification record with outcome `unprovable_gap` names the header.

**Action.** Keep the watcher running and preserve its state directory.

**Escalate** every occurrence to the protocol developers with the header
hash.

### MidgardWatcherUnprovenFaultMerged

**Meaning.** A block this watcher found faulty merged into confirmed state
before any proof removed it. The invalid block is now part of confirmed state.
The watcher records the merge in its journal database, with one error line
when it first records it, and exports when it saw each recorded merge as
`midgard_watcher_unproven_fault_merge_timestamp_seconds`, one series per
merged block (`header` label). Each time comes from the record, so it survives
restarts: this rule pages for 30 minutes after each new merge as an alert of
its own, including a second merge inside an earlier one's 30 minutes and one
the watcher first sees on its first pass after an outage, and does not page on
a restart that finds none new. The page's `header` label names the block.
The merge itself stays listed as an active `unproven_fault_merged` alert (one
subject per header) in `GET /v1/status`,
raised again after every restart. That alert never clears and nothing
acknowledges it, so it is informational: it does not hold readiness.

**First checks.**

```bash
curl -s "$OPS/v1/diagnostics?kind=alert"
curl -s "$OPS/v1/diagnostics?kind=verification"
```

The watcher log's `unproven_fault_merged` line names the header, its fault
category, its decision digest and the merge transaction.

**Action.** Keep the watcher running and preserve its state directory. Find
why the proof did not land before maturity: the
[MidgardWatcherProverFundingUnavailable](#midgardwatcherproverfundingunavailable),
[MidgardWatcherProofStartedLate](#midgardwatcherproofstartedlate),
[MidgardWatcherProofHeld](#midgardwatcherproofheld) and
[MidgardWatcherProofSubmissionFailure](#midgardwatcherproofsubmissionfailure)
alerts before the merge.

**Escalate** every occurrence at once to the protocol developers with the
header hash and the merge transaction.

## Stack alerts

The public stack's own rules. In the commands below, `$RUN` is the stack's
`runDirectory`, and `docker ps -a --filter name=<service>` finds a service's
container.

### Watchdog

**Meaning.** Nothing is wrong. This alert always fires, and Alertmanager sends
it only to the heartbeat URL. The alarm comes from the heartbeat service, when
the calls stop: Prometheus or Alertmanager is down, the host is down, or it has
no route out. **No other alert arrives until this is fixed.**

**First checks.** On the host:

```bash
docker ps -a --filter name=public-prometheus --filter name=public-alertmanager
curl -s http://127.0.0.1:9090/-/healthy
curl -s http://127.0.0.1:9093/-/healthy
docker logs --tail 50 <public-alertmanager container>
```

The Alertmanager log names a heartbeat URL that refuses its calls. With
`alertHeartbeatUrlFile` set to `null`, Alertmanager sends this alert nowhere.

**Action.** Bring back the host or the container. Then read
`http://127.0.0.1:9090/alerts` for whatever fired while nobody was told.

**Escalate** when the host does not come back.

### MidgardServiceDown

**Meaning.** Prometheus could not read a service's metrics for more than half of
the last ten minutes. A service that stops fires this after about eight minutes.
The `job` label names it: `midgard_nodes` (a sequencer; `instance` is its
metrics port), `watcher`, `mg-node`, `da-committee` (`instance` is the member's
API port) or `transfer-check`. The service stopped, hangs, or restarts in a
loop.

**First checks.** `docker ps -a` for the container's state and restart count,
then `docker logs --tail 100` for why it stopped.

**Action.** Every service but a sequencer restarts by itself (`unless-stopped`),
so a stopped container was stopped by hand, or was left down by a reboot of the
host (see "Restarting after a reboot" in the public Preprod deployment guide),
or the daemon is failing. `docker start` it. For a restart loop, fix what the
log names. By service:

- a sequencer: no transaction is accepted and no block is committed while the
  shift is its own;
- the watcher: no fault is detected or proven, so treat it as urgent;
- `mg-node`: wallets cannot read balances or statuses; submissions carry on;
- a DA member: blocks go on while the others reach the signing threshold.

**Escalate** when the service does not stay up, or when the watcher is down for
an hour.

### MidgardReadNodeDisputed

**Meaning.** `mg-node` replayed a landed block itself and refused it
(`mg_node_disputed` is 1). It goes on serving the last valid state, the one
before that block, and stays ready. New blocks on top are not shown until the
bad block is removed. Transactions in or after it may be reverted.

**First checks.** `mg-node`'s `/readyz` carries `disputed`: the block's
`headerHash`, the `kind` and the `detail` of the refusal. Every read answer
names the same block in `x-midgard-landed-head`. Look for that header hash in
the watcher's `GET $OPS/v1/status` and alerts: it should report a fault for it.

**Action.** Follow the watcher's runbook section for the fault. Tell the people
who rely on this node that transactions in or after that block may be reverted.
The alert resolves when the chain drops the block.

**Escalate** at once when the watcher reports no fault for that block: the two
disagree.

### MidgardReadNodeNotReady

**Meaning.** `mg-node`'s `/readyz` has failed for ten minutes. On a new
deployment it fails until the first block lands.

**First checks.** Its `/readyz` names the reason; the log carries the detail.
`landed_lag` means it has not caught up with the landed chain for more than ten
minutes (`mg_node_landed_lag_seconds`): read the log for L1 follower or DA fetch
errors. A chain on which no block lands is not a cause.

**Action.** Fix the named reason. A restart is safe. If its store is damaged,
stop it, move the whole `$RUN/mg-node-data` directory aside, and start it again:
it rebuilds from L1 and DA.

**Escalate** when it names no reason that explains the failure.

### MidgardReadNodeSoftFeedDown

**Meaning.** For ten minutes `mg-node` has had no live feed of the sequencer's
accepted transactions. Users still see landed blocks, but not their own
transactions between acceptance and landing. On a new deployment it also fires
until the first block lands, because the feed builds on a landed block.

**First checks.** Has a block landed? Is the sequencer up? Then read the
`mg-node` log for its connection to the sequencer.

**Action.** Restore the sequencer; the feed reconnects by itself. If it does
not, restart `mg-node`.

**Escalate** when both are healthy and the feed stays down.

### MidgardDaMemberNotReady

**Meaning.** A DA member's `/readyz` has failed for ten minutes. `instance`
names its API port. A member that waits as the passive process behind another
one on the same store is also not ready.

**First checks.**

```bash
curl -s http://<instance>/readyz
```

**Action.** Fix the reason it names; see the
[DA committee node README](../../demo/da-committee-node/README.md). If it names
`committee_startup_failed`, fix the detail and restart the member.

**Escalate** when enough members are down that the rest cannot reach the signing
threshold: no block can then be committed.

### MidgardDaMemberNotSigning

**Meaning.** For at least 20 minutes, this member's last hour has held no
signature while another member's held two or more. An idle chain does not cause
this.

**First checks.** Its `/readyz` and log: refused requests, a full disk, or no
connection from the producer.

**Action.** Fix what the log names, or restart the member.

**Escalate** as for [MidgardDaMemberNotReady](#midgarddamembernotready).

### MidgardDaMemberMissingBlocks

**Meaning.** For 30 minutes the member has lacked the data of landed blocks that
it should hold (`da_committee_unheld_headers`). While that lasts it cannot serve
them, and a challenge over that data costs the committee's bond.

**First checks.** Its log for failed fetches from its peers, and the volume's
free space.

**Action.** Restore its connection to the other members or free disk space. It
fetches the missing data by itself.

**Escalate** when more than one member lacks the same block.

### MidgardDaMemberRejectedBlock

**Meaning.** In the last 30 minutes the member received block data it refused to
sign.

**First checks.** The member's log names the block and the reason. Did the other
members refuse it too?

**Action.** If one member alone refuses, compare its version and deployment
manifest with the others'. If all refuse, the producer sent a bad block; read
the sequencer's log.

**Escalate** when all members refuse.

### MidgardTransferCheckFailing

**Meaning.** The user check sends a small L2 transfer to itself through the
public ingress every few minutes. Two in a row failed: a user would see the
same.

**First checks.**

```bash
docker logs --tail 5 <transfer-check container>
```

Each line is one check; `failure` says where it stopped.

**Action.** By `failure`:

- `holds ... lovelace on L2`: deposit to the check's wallet; see
  [the user check](../../docs-site/content/docs/operators/node/preprod-public-deploy.mdx#the-user-check);
- `was rejected`, or an HTTP error: read the ingress and sequencer logs;
- `gave up ... to be accepted`: the sequencer does not validate, or `mg-node`
  does not answer `/tx-status`;
- `gave up ... to be committed`: no block took it; go to
  [MidgardCommitLag](#midgardcommitlag).

**Escalate** when no other alert explains it.

### MidgardTransferCheckSlow

**Meaning.** The last check succeeded, but took more than 30 seconds to be
accepted or 20 minutes to be committed.

**First checks.** `midgard_transfer_check_accepted_seconds` and
`midgard_transfer_check_committed_seconds` at `http://127.0.0.1:9466/metrics`
say which stage was slow.

**Action.** For a slow acceptance, look at the sequencer's load. For a slow
commit, go to [MidgardCommitLag](#midgardcommitlag).

**Escalate** when it grows from day to day.
