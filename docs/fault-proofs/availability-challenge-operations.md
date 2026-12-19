# Availability challenge operations

Status: implemented; live release acceptance is open. The
[DA validators reference](../../docs-site/content/docs/onchain/da-validators.mdx)
describes the contract decomposition. This page describes the operational
boundary; it does not change the protocol, bonds, deadlines, or reference roles.

## Delivered behavior

The SDK exports all seven transaction builders, authenticated live snapshots,
payload reconstruction, opening-funding preparation and the shared signed
operation executor. The [CLI guide](../../demo/mg-sequencer/docs/availability-challenge-commands.md)
describes the command group; the [committee guide](../../demo/da-committee-node/docs/availability-responder.md)
describes dedicated responder keys and durable storage. The watcher drives its
independent actor from public retrieval failure and finalized native observations.
It can recover publication bytes from authenticated L1 history.

A lost challenge slashes the pooled DA bond, which backs every attestation of
the committee. The [DA bond pool guide](../../demo/mg-sequencer/docs/da-bond-commands.md)
covers how `init` first funds the pool, the permissionless top-up, the owner
quorum's two-step withdrawal through the offline multi-signer flow, and the
watcher alerts and committee readiness reasons raised while the pool is short
or withdrawing.

Under pre-commit DA (`committee-v1`), `CommitBlockHeader` verifies the
committee quorum and DA bond pool backing inline via `da_verifier.committee.withdraw`.
A withheld challenged block anywhere in the queue can be timed out via
`RemoveUnavailableBlockAfterTimeout` once its response deadline passes: its
Timeout slashes the DA bond pool, removes the timed-out block, and prunes every
descendant. While the queue head is `Challenged`, `MergeToConfirmedStateV1`
refuses to merge it until the challenge is closed or timed out, which is why
the responder answers promptly and the watcher times out unanswered challenges
as soon as they are due. For `celestia-v1` deployments, on-chain availability
challenges are disabled (`availabilityChallenge = null`).

The journal distinguishes canonical inclusion from finality so response chains
can advance without waiting the finality depth after every chunk. It preserves
resources until the transaction can no longer land, shares collateral only
between the same actor's compatible operations, and reconciles causal
descendants before ancestors. A canonical child proves inclusion of its
ancestors; a confirmed child becomes the audit anchor. Confirmed records and
their workflow rows are retired, not deleted, and pruned only beyond the
manifest's `automaticRecoveryMaxDepth` (2160). Uncertain evidence holds the
affected intent: until fresh evidence resolves it, readiness fails with its
reason and the same actor signs no new transaction, while its other intents
still reconcile on every pass. The committee responder reports such a hold as
`held` and fails readiness with `availability_operation_held:<tx>: <reason>`.
A responder drain that fails is retried at most three times on a 5 s, 10 s,
10 s backoff (`AVAILABILITY_RESPONDER_RETRY_POLICY`); once that burst is spent
readiness fails with `availability_responder_retries_exhausted:<error>` and the
responder keeps draining on its poll interval until a drain no longer fails. A confirmed intent the chain no longer
carries is rewound to pending and its identical signed bytes are rebroadcast.
Ordinary rollback and expired orphan chains reconcile without replacement bytes.

Each opened challenge is its own journal workflow, keyed by actor, deployment and
header. The workflow ends when the actor's own terminal transaction is finalized
or its own Open expires. A terminal step landed by someone else (the committee's
Close, another watcher's Timeout, a prune or removal of the header) releases the
row once a finalized, verified transaction burns the header's queue node or
closes the header's challenge. The watcher checks this on every reconciliation
for each of its rows in any deployment: from its own confirmed Open it walks the
header's queue node from spend to spend, each spend proven by the consuming
transaction's raw bytes at the finality depth, until a transaction burns the
node or spends the challenge record while minting nothing under the queue
policy. Consuming the record alone never releases the row: a Timeout with a
descendant consumes it while the header's removal chain still needs the
wallet's reserve. Released rows are reported under `workflowReleased`; a failed
check keeps the row, is reported under `workflowReleaseDeferred` and is retried
on the next reconciliation. A release stays reversible until its terminal
transaction exceeds `automaticRecoveryMaxDepth`: the journal keeps the evidence,
each reconciliation verifies it again, and a terminal transaction that is no
longer canonical makes the row live again, reported under
`workflowReleaseDeferred`. One actor may run challenges on several headers of
one deployment at once. While any of them is live or its terminal step remains within the rollback
recovery horizon, the journal refuses every step for another deployment, because the wallet's removal reserve is computed
from one deployment's queue, and it refuses a new challenger-coin preparation
for a header whose own Open landed. The watcher reports each refused step under
`workflowRefused`, naming the deployment and header of the live workflow that
blocks it. A challenge still live in a deployment nobody drives any more keeps
refusing other deployments until someone terminates it. Actor processes must
share one journal. A provisional terminal permits progress in the
same deployment while keeping the capital guard against another deployment;
a failed terminal re-verification keeps that guard. A verified foreign
terminal beyond recovery depth clears the capital guard even while its Open
history remains. An Open proved never landed after TTL expiry also clears
its capital guard without deleting its historical progress. Confirmed
ancestor history is pruned independently using authenticated block heights,
so continuous activity does not retain the entire ancestry. Expired progress
is kept through 2160 blocks after its first authenticated post-expiry boundary
and while an unresolved child still needs it.
Wallet funding excludes resources reserved under
any deployment. Both watcher and CLI check the
remaining live queue suffix before timeout; the transaction references that
queue's tail to prevent appends from invalidating the checked removal budget.
Initial timeout keeps the wallet reserved while descendants remain to be pruned.
Dedicated actor wallets provide the opening input (exact or with change, plus
any `Challenged` node min-ADA top-up); responder fees use the protected
on-chain challenge shares.

A pending intent whose inputs another transaction consumed first, such as a
Timeout another watcher landed on the same header, or a pool top-up that spent
the pool input, expires once the intent's validity has passed. Reconciliation
needs positive evidence: one normal input spent while another is still unspent
at the same point, or a normal input consumed by another valid canonical
transaction at confirmation depth, verified by reading that transaction back.
The expiry releases the intent's reservations, so the actor proceeds to its next
step instead of waiting on the lost intent. Missing inputs alone, or a spent
collateral input, never expire an intent.

Capability reports distinguish missing deployments from deployed but unobserved
availability state. Neither classification authorizes payload deletion. Node and
committee collectors authenticate exact consumed queue outputs and ordered
transitions, persist per-header terminal evidence, and revalidate it with finality
and retention deadlines. Rollback revokes authority and serializes against
pruning. Generic terminal status, missing UTxOs and an attestation alone retain
bytes.

The locked [Lucid dependency patch](../../demo/patches/README.md) resolves its
explicit-fee delayed-redeemer bootstrap failure. Resolved transactions retain real
local evaluation and fee checks. Lifecycle limits apply to the final signed CBOR
and aggregate execution units with a 20% execution reserve. The separate
512-byte publication reserve remains enforced on reference-script publication;
it is not subtracted again from a fully signed response transaction.

## Public probes

The watcher checks up to twenty attested headers concurrently. Each release
pass takes up to one append each from the oldest unseen headers, the newest
unseen headers, earlier failures and earlier successes. It also takes up to
two appends close to the Open deadline. At twenty headers per append these
limits give at most 120 distinct release probes. The priority interval covers
one request timeout and three transaction validity lookaheads. Inclusion-only
reads have their own rotation and no Open authority. Ongoing challenges and
detached workflows remain eligible on every pass.

A previous success lets the classifier attempt its own verified retrieval.
It cannot authorize a challenge. An unseen, failed or timed-out probe leaves
the header pending. A changed commitment, departure or rollback discards
the earlier result. A restart begins with empty queues of probe results.

Size the public links for repeat traffic as well as arrivals. With 2,880 live
attestations and twenty successful revisits per pass, one complete rotation
takes 144 passes, or 48 minutes at 20 seconds per pass. Slow peers and
classification delays extend this interval. Monitor pending headers, the time
between reconciliations and `missedOpenDeadlines`. A successful earlier probe
cannot establish that a payload remains available until the deadline.

## Verification

Primary emulator checks, from the repository root with the declared toolchain:

```sh
MIDGARD_SKIP_DB_TESTS=1 NODE_ENV=emulator pnpm --dir demo/mg-sequencer exec vitest run \
  tests/availability-challenge-operation.test.ts \
  tests/availability-challenge-sdk-lifecycle.test.ts \
  tests/availability-challenge-responder-lifecycle.test.ts \
  tests/availability-challenge-lifecycle.test.ts
pnpm --dir demo/midgard-core exec vitest run tests/availability-operation-journal.test.ts
MIDGARD_SKIP_DB_TESTS=1 NODE_ENV=emulator pnpm --dir demo/mg-sequencer exec vitest run \
  tests/availability-challenge-publication-admission.test.ts \
  tests/availability-challenge-readiness.test.ts \
  tests/mainnet-protocol-parameters.test.ts \
  tests/initialization-emulator.test.ts \
  tests/reference-script-publication-fit.test.ts
```

Set `MIDGARD_AVAILABILITY_FIT_REPORT_DIR` to an existing directory to retain
the lifecycle transaction measurements.

These local checks establish implementation behavior, not acceptance of a live
deployment. Release acceptance still needs independent live actors and retained
payload service, actual publication/registration, withholding and partial-response
timeout exercises, and recovery under the target deployment's chain/finality
configuration. See [release acceptance](execution-plan.md).
