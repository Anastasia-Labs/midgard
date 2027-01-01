# mg-challenger

`mg-challenger` is the independent verifier and challenger. The DA committee
service is a separate package, `demo/da-committee-node`.

## Runtime and commands

From `demo/mg-challenger`, run `pnpm run build` before invoking the CLI, and
build the node transport sidecar with
`pnpm --dir ../l1-node-transport run native:build`. Configure
`l1NodeTransportBinaryPath` to the resulting
`../l1-node-transport/dist/native/midgard-l1-node-transport` binary:

```sh
export MALLOC_MMAP_THRESHOLD_=131072
node dist/cli.js start --config /absolute/path/watcher-process.json
node dist/cli.js replay --config /absolute/path/watcher-process.json
```

On glibc/Linux hosts, set `MALLOC_MMAP_THRESHOLD_=131072` **before Node starts**.
The `start`, `replay`, and `test` package scripts set this default; direct Node
invocations, service managers, and `pnpm exec vitest` need the same environment.
A fixed 128 KiB mapping threshold lets glibc return freed large snapshot buffers
to the OS. Dynamic threshold growth can otherwise retain gigabytes of unused
native heap during catch-up and make native query process creation progressively
slower. This setting is ignored by allocators that do not implement it. See the
[GNU allocator documentation](https://sourceware.org/glibc/manual/latest/html_node/Memory-Allocation-Tunables.html)
and [Node.js memory guidance](https://nodejs.org/api/process.html#processmemoryusage).

Give the watcher process at least 4 GB of memory. Its heaviest proof work is
the validation-trace dispute (family `00000006`): each runner run replays the
disputed transaction to rebuild its claim material. On a deployment that drives
CEK script selections, the script-decode-record stage (before Init, before
entering resolution and before each resolution move) replays it once more to
find the scripts the trace selects. A one-step pass replays it once more,
keeping only the two states and work witnesses each ready thread's move reads,
in one replay for every thread ready in that pass. At the deepest trace that
admission allows (394,860 steps, 2026-10-22) each replay takes about 8 s and
the process peaks at about 1.9 GB; the peak is the same in every stage, in
later runs and after a restart, which rebuilds the same material. The 4 GB
covers that peak plus about 2 GB for the watcher's own state and headroom.

`start` constructs the watcher runtime and runs until SIGINT/SIGTERM. `replay` constructs the same
runtime, waits for durable catch-up, and closes it; it is not an offline or
transport-free command. Both may drive proof and availability workflows.

Startup requires admitted proof runners, recovered workflows, and an accepting
supervisor before emitting `productionReady: true`. A proof deadline at risk or
unsafe never stops the process (a restart would meet it again): the record
carries it as `proofDeadlineHealth`, and `/readyz` names it
(`deadline_at_risk`, `deadline_unsafe`) while the supervisor keeps proving.
That field describes this runtime's readiness checks, not public-testnet launch
approval. Invalid arguments exit 64. A process configuration refused before
the operations server binds exits 78, since no `/readyz` could name it. A
startup failure a restart may clear (L1 reads that outlasted the startup
budget, a dropped connection, a system error such as a port in use or a file
not written yet) exits 70. Once the server is bound, any other startup
failure, a permission or other error that a restart repeats included
(EACCES, EPERM, EISDIR, EINVAL), holds the process up, unready with
`startup_failed`, until the operator fixes it and restarts the watcher. On a
failure that exits, closing the runtime has 10 s; past that the watcher logs
`close_deadline_exceeded` and exits 70 anyway.
An L1 read during startup that fails transiently is not a runtime failure: the
node transport not ready, a sidecar exit, or a query the node did not answer
in time (`node_timeout`), classified as the L1 follower's provider classifies
a query's transport error. The stage reports `pending` and the read is
repeated after a capped backoff. A transaction submission that times out stays
a request error.

Use `GET /readyz` for readiness: HTTP 200 carries `ready: true`; HTTP 503
carries `ready: false` and current `reasons`. The operations server binds
before the L1-dependent startup stages, so while they wait out an unanswering
node `/readyz` names `startup:<stage>` and `/v1/status` answers 200. `GET /v1/status` remains the
detailed runtime status and can return 200 while the watcher is held. Its
`l1Degradations` are named L1 conditions that never fail readiness on their
own; among them `l1_user_event_refused` counts, by reason, the user orders the
follower refused to admit within k and names the newest. Every such order was
admitted by the on-chain observer, so a refusal is a disagreement between the
node's decoder and the chain, and `/readyz` also names it until it is k deep
and pruned. While the follower refuses an L1 read a block's classification
needs, no block from it on is checked and `/readyz` names
`classification_l1_refused:<reason>`. `GET /metrics` serves readiness, the L1 readiness and
degradation counts, active alerts and replayed-ledger refusals in the
Prometheus text format for the rules in
[`alert-rules.yml`](alert-rules.yml) (runbooks in
[`docs/operations/alerts.md`](../../docs/operations/alerts.md)). The
operations endpoint is loopback and currently has no application bearer gate;
keep it internal. An alive process does not establish watcher readiness. A held runtime must remain visible for diagnosis
without admitting proof or availability work. Readiness must come from a live
runtime snapshot, never a persisted supervisor status file.

Two surfaces report readiness and they prove different things. The
fault-proof application's startup readiness binds the verified deployment and
resolves every installed family's published reference scripts through the
registry roster; it reads no secret, acquires no lease and opens no retained-DA
transport, so it is safe to run repeatedly and proves only that the deployment
is bound and the scripts exist. Operations status (`readiness`,
`readinessReasons`) is the live signal: it reports the supervisor phase,
recovery, launch scope, proof deadlines, L1 source freshness, active alerts
(except the informational DA bond pool alerts below),
and the shared retained-DA transport, which starts on the first fault
classification and is reported as `retained_da_transport_failed` if that start
fails. Starting builds the local libp2p node without contacting a peer, so a
failure is local; the classification that needed it defers and asks again,
and the start is tried again after a growing delay.
Peers are dialed per retrieval request, and a retrieval failure for an attested
header is answered by an availability challenge, not by the transport status.
Dependency health belongs to the live surface, not to startup readiness.
See [launch readiness](../../docs/public_testnet_readiness.md) and the
[challenger runbook](../../docs/fault-proofs/challenger-runbook.md) for acceptance
and operating boundaries.

A fault-proof family whose replay of a block fails in a way a retry would only
repeat does not stop the other families. The decision pass withholds that
family's result and decides the header from the rest when they select a
provable fault, writes one error line (`reason` `fault_detector_failed`, with
`family`, `headerHash` and `detail`), and raises the informational
`fault_detector_failed` alert, one subject per header, which stands until that
header is decided. A header no other family decides, or whose remaining
findings are only an unprovable gap, still fails its pass, and its alert
stands ([runbook](../../docs/operations/alerts.md#midgardwatcherfaultdetectorfailed)).
A failure the pass already retries or defers (an L1 source or the retained DA
not answering, a held script re-execution, a local replay fault, a store
connection dropping) still fails the pass as before.

Non-tail removal, which peels the successor commitments stacked on a
fraudulent block, is coordinated locally: the workflow orchestrator retries a
lost peel against a fresh authenticated L1 view until the removal confirms. The
watcher never talks to a Midgard node and holds no node credentials.

Committed rollback snapshots bind completed validation to its schema, policy,
deployment, and blueprint. Restart authenticates that saved
result and its independently protected head without replaying retained history.
Changed bindings or unusable persisted state fail closed for explicit recovery.
Forward progress validates new evidence and state transitions before committing.

SQLite progress markers reference shared records in the existing evidence archive.
Unchanged state, decoded events, and raw block bytes are stored once; derived
positional caches are rebuilt when reading cold state. The same transaction
writes newly referenced records and advances the marker before the independent
head is published. Ordinary event-history restart restores its authenticated
semantic validation and corroborates the exact current native head. Full replay
remains an explicit recovery operation.

The fault decision and proof objective journals are tables in
`watcher-journals.sqlite` inside `decisionJournalDirectory`. Each record is
one row, and a persist writes only the rows it changes. Startup checks every
row, and so does any later read: a row whose body does not parse or whose
revision passes its journal's counter is refused, as is a file SQLite finds
malformed. Rows edited, deleted, replayed or restored by hand are not
detected. A refusal holds for the rest of the process:
the watcher stays up, `/readyz` reports `journal_integrity`, and `/v1/status`
names the failure in `supervisor.journalIntegrity` until an operator repairs
the journals (below) and restarts the watcher. A journals file created by a
different schema is such a refusal (`schema`): delete the journals file and
start again. If the journals cannot be opened at
all (a busy, locked or unreadable file), the watcher stays up, `/readyz`
reports `journal_unavailable` and `supervisor.journalUnavailable` names the
failure; the next use of the journals opens them again, and the reason clears
without a restart once an open succeeds. The watcher is the only
writer of its journals. A write that meets another connection's lock past the
busy timeout (SQLITE_BUSY or SQLITE_LOCKED) commits nothing and exits the
process; the restart rebuilds its proof work from the journals. A journal directory
that cannot be used, or one written for another deployment, is a configuration
error: the watcher exits before the operations server binds.
An objective that is released (its header left the finalized state queue)
or whose completion is final is cleaned up in process: the watcher forgets
its rows in `watcher-journals.sqlite` once no job of the objective is queued,
running or awaiting a retry in this process. A final completion is cleaned up
once an observation no longer queues its header. An objective no admitted
fault names any more is driven by nothing; once its header leaves the queue
it is released, and a thread of ours it leaves standing is reclaimed by the
own-thread sweep. A removal that fails
keeps the rows, is retried by every admission, and is listed in
`supervisor.objectiveCleanupFailures` in `/v1/status`, and `/readyz` reports
`fault_proof_objective_cleanup_failed` until the removal succeeds. Only open objectives count toward the cap of 2,048; at the cap the
watcher stays up and `/readyz` reports `journal_capacity` until objectives
complete.

To repair refused journals: stop the watcher, move `watcher-journals.sqlite`
and its `-wal` and `-shm` files aside (never delete them), and start it again.
The new journals start empty and the L1 follower's facts survive. A fault
still in the finalized queue is detected and admitted again, and its proof
continues from what the chain holds: the watcher keeps no record of its
proof workflows, so nothing else needs repair. Follower pins of objectives
that are never admitted again are left to retention. The moved-aside file is
never read again.

The watcher keeps no record of the transactions it sends: on every pass it
reads each proof's progress from the chain with the L1 node's mempool
applied, so a transaction still in the mempool counts as sent and the next
step is built on its outputs, after a restart as before it.

Every watcher SQLite file, the journals included, must sit on a local disk,
never a network filesystem (NFS, SMB and the like): those break SQLite's file
locking and its write-ahead log.

The launch deployment starts with a fresh data directory; before reusing an older one, follow
[state reset rules](../../docs/agents/state-reset.md).

## Configuration and trust boundaries

CLI configuration uses `midgard-watcher-production-process-config-v1`.
The nested watcher configuration uses `midgard-watcher-config-v1`. A nested
configuration by itself is not a complete CLI process configuration.

The exact schemas and validation rules live in
[src/runtime/process-config.parse-watcher-process-config.ts](src/runtime/process-config.parse-watcher-process-config.ts) and
[src/runtime/config.parse-watcher-config.ts](src/runtime/config.parse-watcher-config.ts). Unknown/missing fields fail
closed. Process configuration binds deployment identity, durable storage,
transports, proof funding, and operational endpoints.
Keep secrets in the supported environment/file references.

### Local credential file

The CLI loads `./config.yaml` relative to its working directory before parsing
the process configuration. This optional file is a flat mapping of existing
environment variable names to nonempty strings. Quote every value, including
numbers and booleans; nested objects and YAML numeric/boolean values are not
accepted. Values already present in the process environment take precedence.

| Control                                          | Behavior                                                                                                                                       |
| ------------------------------------------------ | ---------------------------------------------------------------------------------------------------------------------------------------------- |
| No override                                      | Load `./config.yaml` when present; an absent default file is allowed.                                                                          |
| `MIDGARD_CONFIG_FILE=/absolute/path/config.yaml` | Load that file; a missing explicit file is fatal.                                                                                              |
| `MIDGARD_CONFIG_MODE=disabled`                   | Disable YAML loading, including an explicit file.                                                                                              |
| `MIDGARD_DOTENV_MODE=disabled`                   | Disable implicit default YAML loading for isolated harnesses; an explicit `MIDGARD_CONFIG_FILE` still applies unless YAML loading is disabled. |

Set these controls in the launching process environment. Loading happens only
at CLI bootstrap, not when importing the watcher library. YAML errors redact
file contents. Keep the credential file gitignored and readable only by its
owner (`chmod 600 config.yaml`); do not commit real credentials.

YAML supplies secret environment references; it does **not** replace the
required process JSON or its deployment, authority, storage, and funding
configuration. Continue to launch with
`node dist/cli.js start --config /absolute/path/watcher-process.json`.
To use YAML credentials, set `watcherConfig.proverWallet.keySource` to
`{ "kind": "environment", "variable": "WATCHER_PROVER_KEY" }` and
`availability.keySource` to
`{ "kind": "environment", "variable": "WATCHER_AVAILABILITY_KEY" }` in that
JSON, keeping the corresponding nested runtime configuration consistent.

Both variables contain a **raw mnemonic without a `seed:` prefix**, or an
`ed25519_sk...` Bech32 private key. The prover and availability actor require
independent payment keys. These are not DA committee `cardano-seed:` key-source
strings. A credential file neither generates a key nor recovers a missing
signer; required credentials and funding must already exist.

[watcher-process.example.json](watcher-process.example.json) is a complete
`start` configuration: configuration and bundles under `/etc/midgard`, state
under `/var/lib/midgard-watcher`, secrets as files under `/run/secrets`. Copy it
and replace every placeholder (genesis identity, DA peers, history providers)
before use; a unit test keeps it parseable.

Availability actuation requires an independent payment key and a durable journal:

```json
"availability": {
  "keySource": { "kind": "environment", "variable": "WATCHER_AVAILABILITY_KEY" },
  "journalPath": "/var/lib/midgard-watcher/availability.sqlite",
  "minimumFundingLovelace": "20000000000"
}
```

The funding amount is an operator-selected floor, not a protocol constant. Supply
the deployed challenger bond, fees and separate plain-ADA collateral. Open spends
one challenger-owned funding coin covering challenger bond plus challenge-record
lovelace plus the Open fee ceiling plus any `Challenged` queue-node min-ADA
top-up (either exact or larger with valid change); that coin's out-ref derives
the challenge identity, and the actor consolidates fragmented coins with
`prepare` only when no single unreserved coin can fund Open directly. A Timeout pays the committee's slash penalty out of
the pooled DA bond as part of its fee, so collateral must cover the protocol
collateral percentage of penalty plus the Timeout fee ceiling, in at most three
plain-ADA coins. Every process using this payment key must share the same
journal. Before every Open, and before preparing its coin, the watcher requires
the bond plus one queue-bounded removal reserve and one Timeout collateral set,
held once per wallet however many challenges are live: removals are serialized
by the correction lock, and each Timeout removes its head and prunes every
descendant. It rechecks the complete live queue before timeout takes the
correction lock.
The timeout references that queue's tail, so a concurrent append invalidates the
quoted removal budget.

The watcher rotates public reads across attested headers until their Open
deadline. Each pass checks the newest and oldest unseen headers, retries misses,
revisits earlier successes and prioritizes approaching deadlines. A new or
failed read keeps classification pending until a copy is served or the Open
window ends. An inclusion probe and a release probe have separate histories.
Only a fresh release probe can lead to an Open. See the
[probe limits](../../docs/fault-proofs/availability-challenge-operations.md#public-probes).

Public retrieval failure for a committed header schedules an availability
challenge before fault classification. The commitment an Open needs is recovered
from the header's `CommitBlockHeader` transaction and must hash to the queue
node's immutable `da_commitment`. An Open is only attempted before the header's
Open deadline (`block_time` plus the challenge window); a withheld header past it
merges unchallenged and is reported under `missedOpenDeadlines`. Each header's
next step is selected independently and due Opens run first, earliest deadline
first, including a withheld descendant of a header already Challenged. The
availability journal keeps one workflow per header, so a live challenge never
holds back another header's Open in the same deployment; it refuses every step
for a different deployment while any challenge is live. An Open the wallet cannot
fund is skipped and reported under `openRefused` (header, required and available
lovelace, the `shortfall` - `collateral`, `working-capital` or
`preparation-input` - and a `detail` naming the plain-ADA funding needed),
and the watcher takes the next step in the same reconciliation, so a
live challenge's settle, close or Timeout is never starved. A Timeout reads the
pool at the source tip; when no authentic pool is found there it is skipped for
that reconciliation and reported under `timeoutsDeferred`, and the next step
runs. Every step's validity interval is measured from the L1 node's ledger tip,
not the wall clock, because the ledger judges a lower bound against its latest
block: a step whose lower bound (for an expired tranche's settle or a Timeout,
the response deadline) the tip has not yet passed by two slots, or whose
on-chain window leaves no interval, is skipped for that reconciliation and
reported under `stepsDeferred` (header, action, `reason` -
`ledger-tip-behind`, `validity-window-closed` or `no-validity-interval` - and
a `detail`), and the next step runs. A step the journal refuses is reported under `workflowRefused` with the
journal's reason, which names the deployment and header of the live workflow
that blocks it. A terminal step landed by someone else (the committee's Close,
another watcher's Timeout, a prune or removal of the header) releases this
actor's workflow for that header, in any deployment, once a finalized, verified
transaction burns the header's queue node or closes its challenge; the release
is reported under `workflowReleased`, and a failed release check keeps the row
and is reported under `workflowReleaseDeferred`. Until that transaction reaches
`automaticRecoveryMaxDepth` (2160) the release is checked again on every
reconciliation; if it is no longer canonical the row is live again and the
change is reported under `workflowReleaseDeferred`. Our own Timeout keeps the
wallet reserved while descendants remain to be pruned. The actor settles answered or expired tranches, closes complete responses, and
prunes descendants before removing an unavailable head. None of `openRefused`,
`timeoutsDeferred`, `stepsDeferred`, `workflowRefused`, `workflowReleased` or
`workflowReleaseDeferred` blocks actuation or readiness. Pending availability is not a healthy or faulty classification. After
close, canonical L1 publication history supplies the committed envelope if the
original peers still withhold it. Startup reconciles signed intents before new
actions; rollback revokes actuation immediately and re-derives from the fork
point. A confirmed intent the new chain contradicts is rewound and its identical
signed bytes rebroadcast; no replacement is signed while it can still land.

Under `committee-v1`, a withheld challenged header anywhere in the queue can be
timed out via `RemoveUnavailableBlockAfterTimeout` once its response deadline
passes. Its Timeout slashes the DA bond pool, prunes any descendants, and
removes the timed-out header. While the queue head is `Challenged`, it cannot
merge to confirmed state until its challenge is closed or timed out. Under `celestia-v1`, the watcher configures
`da.scheme: "celestia-v1"` with `da.peers: []`, reads Celestia via
`CELESTIA_RPC_URL` / `CELESTIA_AUTH_TOKEN_FILE`, runs with a no-op availability
runtime, and requires no availability wallet.

Timeout is permissionless, so several watchers can race the same header. When
another transaction consumes a pending intent's inputs first, reconciliation
expires the intent once its validity has passed, releases its reservations, and
the watcher moves on to its next step. It expires the intent either when one
normal input is spent while another is still unspent at the same point, or when
a normal input was consumed by another valid canonical transaction at
confirmation depth. That spend counts only after the consuming transaction is
read back and shown to be valid and to list the input. Missing inputs alone
never expire an intent.

The watcher also reads the pooled DA bond on every availability reconcile, in a
read of its own bound to the same finalized point as its availability
snapshots, whether or not a header is pending. `GET /v1/status` serves the latest readout as `daBondPool`:
`state` (`missing`, `bonded` or `withdrawing`), `lovelace` and `backing` (lovelace
above the pool floor), `requiredBacking` (`da_bond_lovelace`), `belowBond`,
`unlockAt` and `unlockable` while withdrawing, `alerts: {underBacked, withdrawing}`
and `observedAtMs`, with amounts as decimal lovelace strings; it is `null` before
the first read. Two alert codes follow it, with a digest of the hub-oracle policy id
as subject: `da_bond_pool_under_backed` fires when the backing is below one DA bond
(after a slash or a withdrawal; a missing pool counts) and clears after a top-up,
and `da_bond_pool_withdrawing` fires on BeginWithdraw and clears on cancel or
completion. Both appear in `activeAlerts` and count in `/v1/metrics`
`activeAlertCount`, but they are informational: they never add a readiness reason,
never make the watcher not ready, and never stop it from opening a challenge. An
alert diagnostic is recorded only when an alert changes. A failed pool read (a
transport error, or a pool output that fails authentication) is reported only:
it never changes the availability phase or the watcher's readiness, and it never
holds back a challenge action. `daBondPool` keeps the last good readout, whose
`observedAtMs` shows its age, and `GET /v1/status` serves the failure as
`daBondPoolReadFailure: {error, failedAtMs}` (the latest failure) until the next
good read sets it back to `null`. Funding, top-up and the owner-quorum withdrawal are operator commands; see
[DA bond pool commands](../mg-sequencer/docs/da-bond-commands.md).

Fault proofs and DA availability challenges are permissionless: no profile
lists fault provers or DA challengers, and the validators admit any key that
signs and funds its own Computation-Thread Init or availability Open. The
watcher detects, proves and submits every admitted fault-proof objective with
its prover key, and opens every due availability challenge with its
availability key.

`$.l1.source` names one source, `local_node`: the Cardano node the L1
follower reads over its socket. `$.l1.finality` holds only `depth`. The
installed CLI process parser requires `mode: "acceptance"`, `targetNetwork` of
`"Preprod"` or `"Custom"`, and a finality depth equal to the compiled
deployment profile's `l1_finality.confirmation_depth` (10 for the live testing
profiles, 3 for `preprod-emulator-testing`, 30 for `mainnet` and
`preprod-public`). Rollback handling is the follower's: it rewinds and
recomputes every projection, and a rollback deeper than the security parameter
k leaves the watcher up and unready with the `/readyz` reason
`rollback_beyond_k`. `Custom` admits an explicitly bound isolated devnet, the
network the automatic watcher journeys run against; it is not a relaxation of
finality.

The L1 follower starts at the verified deployment manifest's recorded
`l1Origin`, the local node tip the deployer read before it signed the
hub-oracle nonce. `$.l1.origin`,
`{"slot": <n>, "blockHash": "<64 lowercase hex>"}`, overrides it. An override
after the recorded `l1Origin` holds the watcher unready
(`origin_after_protocol_init`), since its store may lack outputs created
between the two points; an earlier one is accepted. For a manifest without
`l1Origin`, `$.l1.origin` is the origin: the point immediately before the
block holding the `prepareHubOracleNonce` tx, as
`midgard-l1-follower find-origin` prints it (see
[the follower README](../midgard-l1-follower/README.md#origin)); with neither,
the follower holds the watcher unready (`l1_origin_not_configured`).
`$.l1.origin` is operator configuration only: it is not part of any profile or
manifest and changes no deployment identity.

`$.l1.finality.depth` stays the manifest's release depth and governs anchoring:
finalized audit anchors, incident records and evidence stamps. Fault-proof
state-queue observation, classification dispatch and proof-step submission use
fixed authenticated inclusion depth 1. This is not a runtime configuration field
and does not change the release finality policy or manifest digest. On rollback, invalidate cached authority, re-observe canonical
state from the chain, then resume under fresh authority. A transaction this
process sent is in a block or in the node's mempool: every read overlays the
node's mempool on the ledger, so its inputs read as spent and its outputs as
present. If it is in neither, the next pass builds it again. Nothing is
remembered about what was sent.

Local authority binds the Cardano node socket, node/genesis configuration, and
genesis identity; the node transport sidecar (`demo/l1-node-transport`) provides
ordered chain evidence and checks each block's body against its header's body
hash. Every node request is bounded by `l1.requestTimeoutMs`. The process runs one sidecar on one node connection for
its chain-sync streams and exact-point queries; a sidecar crash, hang or
protocol violation fails every open stream and in-flight query, and the
transport restarts it.
Authenticated rollback recovery protects durable replay.
DA retrieval authenticates the configured peer and payload commitments.
For the committee backend, `da.maxConcurrency` limits all public requests
from the watcher. The reader also shares two active requests per peer across
manifest, blob and snapshot reads to match the generated listener profile.
Waiting for a slot counts toward the original request deadline.
Acceptance of a generic nested configuration does not establish support by the
installed process launcher.

Startup verifies the deployment manifest against the canonical V1 consensus
profile exactly, including `forcedTransactionSourceEncoding`
(`midgard-forced-submission-v1`). A manifest without that field fails closed
with `canonical_manifest_invalid`; the deployment must be republished, not
patched.
Forced submissions are adjudicated per
[the forced-submission decision](../../docs/midgard/decisions/forced-inclusion-submission-verdict.md):
the L1 order authenticates the immutable submission and the operator's
`OperatorVerdictV1` is the sole committed classification.

A watcher that joins late, or restarts after its local state is lost, reads L1
from the deployment's origin, block by block; it needs nothing of the node's
past ledger states, which a node serves for the last k blocks only. It does not
replay Midgard's own history from genesis: it reads the `ConfirmedState` datum
at the root of the L1 state queue (confirmed header hash, UTxO root, end time)
and asks its
configured `da.peers`, in order, for the ledger with that UTxO root
(`ledger-snapshot`, served by nodes; a DA committee peer does not serve it and
is passed over). The ledger arrives in pages and is checked as a whole against
the UTxO root from L1 before the watcher keeps it, so the serving peer need not
be trusted; a peer whose ledger fails the check is not asked again until the
watcher restarts. At least one `da.peers` entry must therefore be a node for a
late start to work under `committee-v1` (under `celestia-v1`, `da.peers` is `[]`
and a fresh watcher replays directly from Celestia blobs). With none answering, the watcher can only replay from
genesis, which succeeds only while every payload since genesis is still
retained; otherwise it reports `replayed_ledger_checkpoint_pending` and asks
again on each pass. From the
confirmed state it replays the DA payloads of every header still live in the
L1 queue and classifies to the tip. The confirmed head, live headers and
challengeable payloads stay available even when a deployment's minimum storage
period has elapsed.

### How the watcher classifies a new header

The watcher authenticates the queue observation and the retained DA payload.
It checks raw transaction fields before strict decoding, reconstructs the
counted roots and checks the trace against independently observed L1 events.
A self-contradictory trace can already prove a fault here. Its proof keeps
the authenticated L1 events and needs no predecessor ledger.

The watcher processes dependent headers in queue order. For protocol v1 it
authenticates the public DA, fresh L1 events and predecessor ledger, then
replays withdrawals, forced orders, normal transactions and deposits in
committed step order. A forced order must match the submitted transaction
and the exact native verdict, including any rejection coordinate. A correctly
rejected order leaves the ledger and fees unchanged.

The watcher resolves the union of spend and reference keys at each batch's
starting root. Only unspent outputs at that root enter the snapshot. Native
replay owns input existence, transaction validity and script execution under
the declared budgets. Its working ledger applies successful changes in order,
so later transactions can use outputs created earlier in the batch and cannot
reference spent outputs. The watcher binds the returned fees and deltas to
authenticated DA, applies them to the predecessor trie and verifies every
intermediate root and the final commitment. Publication requires a current
follower view and no outstanding script retries. The keeper can then confirm
the header without fetching or replaying it again.

A discrepancy or incomplete result invokes the ordered proof catalogue.
After a transaction rejection, the catalogue can reuse successful verdicts
when the committed ledger walk matches and their inputs are independent of
the skipped writes. Cross-event rules still see the full block. An interrupted
script evaluation counts once against its event. Missing or malformed replies
supply no verdict. An unexplained rejection holds the block. Only a provable
finding can start a challenge. Proof preparation independently reopens the
evidence under the existing deadline and rollback rules.

Within one process, the watcher reuses a healthy finding for as long as its
header stays queued. The finding is bound to the header's L1 inclusion: the
minting transaction, its chain point and the node's current data, which carries
the header, DA commitment, availability challenge status and proof state. It is
also bound to the hub's event policies and to the content of every event due in
the header's interval, compared against a fresh L1 capture on every pass. A
rollback drops no finding by itself: a header it did not move keeps its
finding, and one that lands again is classified again. The 64 headers that left
the queue last keep theirs too, in case a rollback undoes a merge. A header
with a conflicting journaled fault is classified on every pass. At a new depth
the watcher binds the healthy summary to the new observation digest. It never
carries a proof permit forward this way: a rollback still revokes every permit.
Findings hold no payload bytes, proof authority or evidence of current public
availability.

Findings live in process memory. A restart classifies every queued header
again, in passes of about ten seconds, so a new release checks the whole queue
with its own rules. That takes time proportional to the unsettled
transactions, which the maturity window bounds.

A watcher that loses its whole data directory in the middle of a proof
thread, and restarts with the same keys, detects the fault again and continues
its own thread. It keeps no record of the thread output's lineage, so the
output is accepted as its own custody only when the authenticated L1
source shows it carrying this objective's computation-thread token (this
deployment's policy, quantity 1, the only non-ADA asset) under a step datum
whose `fraud_prover` is the watcher's funding key. Any other contract output
stays refused.

## Running with compose

[compose.yaml](compose.yaml) runs the watcher as one service, `watcher` (the
image's default `start`). It uses `network_mode: host` because the operations
endpoint and every L1 endpoint the watcher dials must be loopback.

Prerequisites on the host:

- A Cardano node with its socket directory (default
  `../mg-sequencer/cardano/ipc`, override with `MIDGARD_L1_IPC_DIR`) and a
  directory holding the node config and Shelley genesis
  (`MIDGARD_L1_CONFIG_DIR`), mounted at `/ipc` and `/cardano-config`. The
  watcher reads L1 only through its follower over the node socket; it dials
  no Ogmios or Kupo. A socket path that exists but is not a socket (a file or
  a directory) is refused at config load; a missing one holds the watcher
  unready until the node creates it.
- `config/watcher-process.json` from
  [watcher-process.example.json](watcher-process.example.json) and
  `config/watcher-runtime.json` holding exactly its `watcherConfig` object
  (startup refuses any difference).
- `bundles/` holding the six release artifacts the process config names:
  deployment authority, rule bundle, funding profiles, deployment manifest,
  blueprint and contract deployment info.
- The prover key and availability key as regular files (the loader refuses a
  symlinked secret, so compose `secrets:` are not used), without a trailing
  newline. Startup refuses two secrets that resolve to one wallet before the
  operations server binds; no restart clears that. Copy
  [.env.example](.env.example) to `.env` and point each variable at its file.

The image runs as UID 10001, which must be able to read those files and connect
to the node socket.

Set `MIDGARD_WATCHER_IMAGE` in `.env` to a
[published image](../../docs/deployment-release-tooling.md#runtime-images) by
digest, or run `docker compose build` with the public build inputs described
there. Either is compiled for `preprod-public`.

Then `docker compose up -d`. The service restarts `unless-stopped`: restarting
is the supervision, so do not cap restarts.

Known gap (belongs to the shared L1 stack work): on public networks the
Mithril-bootstrapped node image keeps its node config and genesis inside the
image, so nothing on the host produces the genesis file the watcher hashes
(`genesisIdentitySha256`). Until the L1 stack exports them, place them in
`MIDGARD_L1_CONFIG_DIR` yourself. The devnet journeys have the file only
because the harness generates the devnet genesis.

## Unattended lifecycle verification

Rebuild every changed package and the native binary before starting a journey;
record the source revision and artifact hashes. Preserve existing deployment
state on a provider outage. A retry may re-observe a fresh canonical source,
but it cannot substitute guessed history, release unresolved wallet inputs,
clear quarantine on a timer, or sign a replacement while old signed bytes can
still land. Inspect live readiness reasons and follow explicit recovery only
after the cause and retained residue have been verified.

The reliability program's final acceptance requires a fresh deployment,
automatic deposit/transfer/merge/withdrawal and exact payout, then separate
Cardano restart, public retained-DA loss, and all-operator outage drills.
The running services must recover without manual commit, merge, or database
repair. Focused tests and provider-only calibration do not close these gates.
The response-budget decision must include actual source/cursor cost, signed
attempt expiry and retry, and the full response workflow; a local timing
measurement does not establish a public-network deadline guarantee. See the
[release checklist](../../docs/public_testnet_readiness.md#release-verification).

## Source and verification map

- [CLI](src/cli.ts) and [command lifecycle](src/runtime/scaffold.ts).
- [Runtime composition](src/runtime/watcher-runtime.create-watcher-runtime.ts).
- [Installed proof categories](../midgard-fault-proofs/src/workflow/family-application-registry.ts):
  the family application registry's keys are the installed set. The
  [watcher application](src/fault-proofs/fault-proof-application.production-dependencies.ts) derives
  `WATCHER_INSTALLED_WORKFLOW_CATEGORIES` from them in catalogue order and
  names no family itself. Installation is source scope only, not live
  acceptance.
- [Catalogue status](../../docs/fault-proofs/catalogue-status.md): source
  inventory, deployment identity, and acceptance boundaries.
- [Automatic watcher journeys](../../docs/fault-proofs/automatic-watcher-journeys.md):
  the real-devnet acceptance harness in
  `demo/midgard-node-tools/devnet/watcher-journeys/`. It launches this package's
  built `dist/cli.js` against a fresh Cardano devnet and drives each
  non-interactive family from committed header to healthy successor; that
  document describes the run. The interactive
  `validationTraceDispute` family is installed and covered by emulator tests,
  not by a live journey.
- `pnpm run typecheck` and `pnpm test` check this package; lint and format
  run workspace-wide (`pnpm --dir demo lint`, `pnpm --dir demo format-check`).
  The tests drive a scripted fake node transport; the sidecar itself is tested
  in `demo/l1-node-transport`.
  The journey harness runs the built `dist`; rebuild before a live run or the
  child process executes stale code while the test process reads source.

The [verification-boundary decision](../../docs/midgard/decisions/watcher-verification-boundaries.md)
explains the trust and recovery model; the runtime and its tests determine
implemented behavior.
