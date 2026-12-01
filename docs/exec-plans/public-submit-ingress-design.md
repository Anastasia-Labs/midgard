# Public submit ingress and the pending pool

**Status:** Active. The design below is implemented except the option
marked "not built" (D8); the P1–P3 release gates are outstanding.

**Last reviewed:** 2026-11-30 (against `demo/mg-sequencer` after the pending
pool moved into memory, tracking issue #966).

**Related:**

- [`demo/mg-sequencer/PUBLIC_HTTP.md`](../../demo/mg-sequencer/PUBLIC_HTTP.md):
  the current `/submit` behaviour, bounds and refusals.
- [`demo/mg-sequencer/README.md`](../../demo/mg-sequencer/README.md), "Submit
  Ingress Load Harness": `pnpm load:submit-ingress` and the benches.
- [`docs/research/l2-tx-ingress-throughput.md`](../research/l2-tx-ingress-throughput.md):
  how Base, OP Mainnet and Arbitrum take transactions.
- [`docs/research/parallel-stateless-validation.md`](../research/parallel-stateless-validation.md):
  how Aptos, Sui, Agave, reth and Firedancer run stateless validation in
  parallel.

## Scope and goal

The path of a natively submitted L2 transaction from a client's
`POST /submit` to the block that includes it: the submit check, the pending
pool, stateful validation, the accepted mempool, and what the commit reads
of the work done before it. Block production itself, reads, and the client's
request mix (lucid-midgard's `/protocol-info` and `/tx-status` polling) are
out of scope.

**Goal:** ingress must not be the bottleneck at the network's intended
1,000 TPS of real-world traffic from many clients, some behind shared
addresses, with mixed tx sizes and some hostile load.

**Design target:** at least 5,000 TPS of admissions per node, so that 1,000
TPS uses at most 20 % of capacity. The headroom covers bursts from L1 block
gaps and retries, slower cloud cores, peer-forwarded transactions sharing
the pool, and hostile traffic refused at line rate.

## Principles

1. Rate limits give fairness, not capacity. Capacity is protected by
   shedding load on real queue state.
2. Reject cheaply before holding anything.
3. The main thread only does I/O and sequencing. CPU work runs on worker
   threads.
4. Charge per tx and byte, not per request.
5. Compute once and carry the result. A value derived from a transaction's
   bytes alone is derived where the bytes are first read and travels with
   them; a later stage reads it and derives it again only when it is missing.
6. Postgres stores verdicts, not work in progress. A transaction that is
   acknowledged and not yet judged is held in memory only.

## The pipeline

| #   | Stage               | Runs on            | Does                                                                                                                                                                                                                                                                                                | Holds the tx in                   |
| --- | ------------------- | ------------------ | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------------------------- |
| 1   | HTTP                | main thread        | Media type, body size, a check-pool slot. Neither decodes nor hashes the body.                                                                                                                                                                                                                      | the request                       |
| 2   | Submit check        | check worker pool  | Decode, the consensus profile, the stateless checks (Phase A), then the transaction's commit material.                                                                                                                                                                                              | one transferred buffer            |
| 3   | Pending pool        | main thread        | Duplicate, bounds, input claims, queue. Answers 202.                                                                                                                                                                                                                                                | process memory                    |
| 4   | Stateful validation | main thread        | Takes the oldest transactions, reads each checked candidate out of its material, runs Phase B on the working ledger, stores the verdict, and keeps in memory a certificate of each accepted transaction: its validity interval and the out-refs it spends and reads.                                | `mempool` or `tx_rejections`      |
| 5   | Write-behind        | main thread, async | Stores each accepted transaction's ledger delta and commit material.                                                                                                                                                                                                                                | `mempool_tx_deltas`               |
| 6   | Commit              | commit worker      | Selects up to the consensus transaction count, reads deltas and material, takes as validated the leading transactions whose certificate still holds (block slot inside the interval, every out-ref still unspent), re-runs Phase B in block order on the rest, builds the roots and the DA payload. | the block's journal               |
| 7   | Landing             | main thread        | When the block lands on L1: marks its transactions included and stores the DA payload the commit built.                                                                                                                                                                                             | the pending tables, `da_payloads` |

Phase A runs once per transaction, in stage 2. Before this design it ran at
ingress (result discarded), again in the validation pool on bytes re-read
from Postgres, and a third time in the commit.

## The pending pool

`services/pending-pool.ts`. One instance per node process, every method
synchronous on the main thread, so it needs no locks and admission costs no
database work. What a client sees of it (bounds, 503 shedding, duplicate
and input-conflict answers, `/tx-status`, stop and restart, peer routes) is
in `PUBLIC_HTTP.md`; this section is the structure and the reasons.

- **Entry.** The transaction id, the full hash (id plus witnesses), the
  canonical bytes, the commit material, the source (`native` for `/submit`,
  `peer` for `/peer/txs`), an admission sequence number and the admission
  time.
- **Structure.** A map by id, a queue in admission order, a list of
  transactions given back for a later retry, the input claims, and a
  fixed-size ring of the last transactions judged (id, full hash, verdict)
  in typed arrays keyed with a per-process secret.
- **Bounds.** A transaction count and a byte count that includes each
  entry's commit material. Both are exact and read at every admission, so
  shedding has no gauge to drift. The defaults are provisional until P1.
- **Shedding order.** `/submit` is shed first, readiness fails next, and
  `/peer/txs` is admitted up to the full bound, so transactions other
  operators forward still land while users are shed.
- **Input claims.** First seen wins, and an acknowledged transaction is
  never evicted or replaced. The claim check reads the working ledger's
  in-memory view without the validation lock and is advisory: when the view
  cannot tell, the transaction is admitted and stateful validation decides.
  Peer-forwarded transactions are never refused on their inputs, because
  the forwarding operator's order may differ from this node's.
- **Validation batches.** An admission wakes stateful validation. A batch
  is one database transaction and costs about 2 ms of main-thread time
  whatever it holds, so a drain loop whose batch emptied the queue lets
  admissions gather for 10 ms before the next; a full batch is followed by
  the next at once. Only a verdict's first appearance on `/tx-status` waits
  for it, never the 202.
- **Order.** Stateful validation takes the oldest first. An accepted
  transaction gets its `accept_seq` from a database sequence in the
  transaction that stores its verdict, in validation order, so a parent
  precedes its child. Block selection and peer forwarding read the mempool
  in that order; there is no forwarding outbox.
- **Leaving.** A transaction leaves when its verdict is stored (`settle`,
  remembered in the ring), or, for a peer-forwarded transaction whose
  parent has not arrived, without a verdict and without being remembered
  (`forget`), so the peer's next forward is taken as new. A batch that
  fails before its transactions are judged (a database error, say) is given
  back whole and retried with a doubling delay; its transactions keep their
  claims. Nothing expires.
- **Status.** The sequencer answers no status request. `mg-node` serves
  `/tx-status` from what the sequencer publishes, so it knows an accepted
  transaction once its acceptance is stored and published, and does not
  know one the pool still holds.
- **Restart.** Nothing is rebuilt at start: the pool, the claims and the
  ring start empty. A crash loses every acknowledged transaction that was
  not judged; a clean stop judges what it can first.

The reason for losing acknowledged transactions on a crash rather than
storing them first: the stored row backed no promise the protocol makes (a
transaction is final when its block is, and a wallet must handle
`not_found` in any case), and it cost several statements per transaction on
the thread that also serves every request.

## The checked transaction

The submit check produces, for a transaction that passes, its **commit
material**: everything later stages need that depends on the transaction's
bytes alone.

| Part        | What it is                                                               | Read by                                |
| ----------- | ------------------------------------------------------------------------ | -------------------------------------- |
| Root value  | The transaction's value in the block's transactions root                 | commit (transactions root, DA payload) |
| Trace value | Its validation-trace entry for an accepted, normally sourced transaction | commit (validation traces root)        |
| Candidate   | The checked form Phase B reads (decoded fields, signers, references)     | stateful validation, commit            |
| Leaves      | The ledger leaf of each output                                           | commit (UTxO root)                     |

It travels as one byte string of length-prefixed parts:

1. **Worker to main thread:** one transferred buffer per transaction laid
   out as id, full hash, canonical bytes, material. The main thread takes
   views into it and decodes nothing.
2. **Pool:** held with the transaction and counted against the byte bound.
3. **Stateful validation:** decodes only the candidate. Phase A does not run
   again.
4. **Accept:** the verdict's transaction writes the `mempool` row; the
   write-behind fiber then stores the ledger delta and the material in
   `mempool_tx_deltas` (unlogged, asynchronous commit).
5. **Commit:** reads each selected transaction's delta and material before
   planning the block, and uses the candidate, the root value, the trace
   value and the leaves as they are. It still re-runs Phase B in block
   order, because that depends on the block's ledger.

The material is a cache with a full fallback, never an input the node
trusts without being able to rebuild it. It is valid only for the process
that wrote it: node start clears the stored column, and a transaction whose
delta is not flushed yet when a commit selects it has none. On such a miss
the commit runs Phase A and derives every part from the bytes, as before.
The commit logs hits and misses (`material_hit_count`,
`material_miss_count`).

## Where the stateless checks still run in full

A value that came from this node's own check is carried. Anything that came
from elsewhere is checked in full:

- **Forced (L1) transactions**, when a block's event window classifies them.
- **Foreign blocks**, when the node imports another operator's block: the
  replay validates every transaction from the DA payload.
- **Import-check rebuilds and validation-trace disputes** (fault proofs),
  which replay from stored bytes.
- **A commit without material** for a transaction (above).

Peer-forwarded transactions pass the same submit check as `/submit`; the
check is not skipped because a peer signed the body.

## Design decisions

Behaviour and limits are in `PUBLIC_HTTP.md`; this section records the
choice and its reason.

- **Fixed-memory limiter.** Public rate classes keep their buckets in
  fixed hashed arrays keyed with a per-process secret, so memory and
  per-request cost are constant and there is no eviction or "table full"
  refusal; a collision only tightens a limit. A looser tier is keyed on the
  IPv4 /24 or IPv6 /48; a client is an IPv4 address or an IPv6 /56.
- **Client tiers.** Anonymous clients and signed peer operators only.
  There are no API keys and no fixed global tx/s cap; load shedding is the
  global bound and sheds anonymous traffic first.
- **Cheap single-tx requests.** No batch-submit route: wallets send one tx
  per call and none of the surveyed L2s offers one. `/submit` has a lean
  handler outside the Effect router and samples its refusal logs.
- **Worker threads in one process.** The submit check runs on a pool of
  worker threads (`services/submit-check-pool.ts`,
  `SUBMIT_INGRESS_WORKER_POOL_SIZE`), which groups bodies into batches and
  refuses with 503 past its queue instead of waiting. A body waits up to
  1 ms for others to share its message. Posting each body at once to an idle
  worker halves the latency of a 202 at light load (1.2 ms against 2.0 ms
  at 500 a second), but at saturation the per-body messages crowd validation
  off the main thread: 4,600 accepted per second against 5,600. Prototypes of seven
  hand-off models (threads or processes; `postMessage`, shared-memory rings
  or Unix sockets; HTTP on the main thread or in the workers) showed that
  separate processes buy no throughput over threads and cost about 0.7 GB
  more memory, and that the hand-off encoding matters more than the
  transport: one binary buffer per batch costs the receiving thread 28 µs
  per transaction against 49 µs for a structured clone of the checked form.
- **Check workers do not own the HTTP sockets (#977).** In the stateless
  prototypes, workers that accept connections themselves and leave the main
  thread as a sequencer sustained 32,000–36,000 tx/s of checks against
  21,000 for HTTP on the main thread, because every worker was saturated and
  its batches to the main thread were full. On the node, at 2,000 and 6,000
  offered per second, a worker's batches hold about one transaction, so
  each request still costs the main thread a message and a thread wake: a
  build of it saved the main thread 32% and 9% per request and cost the
  whole process 52 to 56% more CPU per request (#977).
- **Late acknowledgement.** The 202 is sent after the pool admitted the
  transaction, never after the check alone. An early 202 would answer
  duplicates, input conflicts and a full pool as accepted and drop them
  silently; the prototypes showed no throughput gain outside run-to-run
  spread.
- **Native signature verification.** Ed25519 signatures, about half of the
  stateless check, are verified by libsodium through `sodium-native` in
  Node (29 µs per signature against 57 µs in WebAssembly). Other runtimes,
  and a Node where the native module does not load, use the WebAssembly
  build; the node logs which one it runs.
- **Fail fast before holding.** Every stateless refusal is Phase A's own
  verdict, answered 400 with its code, so ingress and validation cannot
  disagree. The stateful input check is the pool's claim check above.
- **Blocks fill to the consensus transaction count.** The block planner no
  longer stops at an estimate of the L1 commit transaction's size: that
  transaction carries the header and roots, not an entry per L2 transaction,
  and measures the same at 1,000 and 10,000 transactions.
- **The DA payload is built once.** The commit worker has every section of
  the block's DA payload in memory, so it encodes the stored payload and the
  block's journal keeps it until the block lands; the landing stores it with
  one statement. The journal's members can rebuild the same payload, which
  is what a landing does when the journal keeps none.
- **Transport.** TLS ends at the nginx edge, which talks plain HTTP to the
  node over a Unix socket with reused connections. nginx rate-limits only
  liveness routes and connection count; the node's fixed-memory limiter does
  the rest.
- **D8, scale out (optional, not built).** Extra ingress-only processes
  behind an operator's load balancer would run the limits and checks above
  and forward checked transactions to their node through one internal
  batched route. P2 decides whether it is needed.

The minimum fee schedule of this design (`MIN_FEE_A` = 1 lovelace
per byte, `MIN_FEE_B` = 2,000 lovelace) is set in
`demo/mg-sequencer/config.preprod-public.example.yaml`; it is committed in
every block header and must match across operators.

## Measurements

One 32-thread development machine, the emulator provider, Postgres and the
load client on the same host over loopback, 414-byte transactions with one
input and two outputs that do not depend on each other. They size the
design; they are not the release gates below. The comparison with the
admission tables is on #966.

- **`/submit` to the accepted mempool:** about 5,800 accepted per second
  at 6,000 offered (p99 25 to 35 ms), bound by the main thread, whose event
  loop is 0.91 to 0.95 busy there. Past that rate the node refuses the excess with
  503 and keeps accepting 4,100 to 4,900 per second up to 10,000 offered.
  Four check workers accept the same as eight. At 500 offered per second
  the main thread spends about 0.67 ms per transaction and its event loop is
  0.31 busy; at 2,000, 0.27 ms and 0.51.
- **Queue drain:** 13,100 transactions per second from a pool holding
  20,000; 69 µs of main thread and 41 µs of Postgres CPU per transaction.
- **Submit check:** about 380 µs per transaction on a check worker, of
  which the commit material is about 240 µs. With 4 inputs and 4 outputs:
  about 720 µs, of which about 420 µs.
- **One own block of 10,000 transactions:** commit 4.9 to 5.1 s, landing
  2.3 to 2.4 s, and the commit finds the material of every transaction.

A full block's commit and landing fit in one 20 s L1 block interval, so the
node's bound is the cadence of one own block per L1 block: about 500
transactions per second (#979). `/submit` admits about eleven times that.

## Outstanding gates and follow-ups

The release gates of the ingress program were written for the admission
tables. They stand, restated for the pool; none has been run. Each runs the
load harness (`pnpm load:submit-ingress`) through nginx on the public
profile and records its results on its issue.

| Gate      | Measures                                                                                                                                                                                             |
| --------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| P1 (#877) | Admissions per second flat from 10,000 to 300,000 pending transactions. Resident memory at a full pool, which sets `PENDING_POOL_MAX_TXS` and its byte bound.                                        |
| P2 (#884) | 5,000 TPS admitted from 1,000 or more source addresses on new connections, through nginx on the public profile. A peer body of 500 transactions admitted in under 1 s. Main-thread time per request. |
| P3 (#889) | 5,000 TPS admitted for 10 minutes with 20 % junk added, p99 admission latency under 250 ms, and no junk the checks catch reaching the pool.                                                          |

Three parts of the old gates have no subject left: admission writes no
rows, so there is no admission batch latency against a shared WAL (M1) and
no database work in a 503, and the pool counts itself exactly, so there is
no gauge drift (M7).

Follow-up, not built:

- **#979:** one own block per L1 block bounds the node at about 500 TPS.
  Going past it means building on an unlanded own block or a larger
  consensus block, which is an owner decision.
