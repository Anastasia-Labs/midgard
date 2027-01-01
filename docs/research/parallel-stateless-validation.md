# Parallel stateless validation and trusted "checked" transactions

Reviewed: 2026-11-29.

Document class: research evidence for the
[public submit ingress design](../exec-plans/public-submit-ingress-design.md),
which records the decisions taken from it. It answers four questions for the
node's stateless transaction checks (Phase A): how the fastest systems spread
that work over cores, how they mark a transaction as already checked and pass
it on, which ed25519 verifiers accept exactly what Cardano accepts, and what
Node.js offers for the same job.

Everything here comes from reading source at the commits below. Nothing in
this document was built or benchmarked; the node's own measurements are in the
design document. A claim reasoned from the source, and not stated by it, is
marked **(inferred)**.

| Repo                       | Ref    | Commit         |
| -------------------------- | ------ | -------------- |
| `aptos-labs/aptos-core`    | main   | `d3a697b04406` |
| `MystenLabs/sui`           | main   | `51507a719b1d` |
| `anza-xyz/agave`           | master | `0690accd0cc1` |
| `paradigmxyz/reth`         | main   | `f53574ac72c3` |
| `firedancer-io/firedancer` | main   | `1d04afafd2e8` |

Also read: `anza-xyz/solana-sdk` and `anza-xyz/cryptography` (master),
`dalek-cryptography/curve25519-dalek` (main), `paulmillr/noble-curves` (main),
`openssl/openssl` (master), `input-output-hk/libsodium` at the revision
iohk-nix pins (`dbb48cce54`), the `novifinancial/ed25519-speccheck` README,
`nodejs/node` (v24.x docs), `napi-rs/napi-rs` (main) and `libuv/libuv` (v1.x
docs).

## Summary

1. **One process with a pool of threads is the common design.** Aptos, Sui,
   Agave and reth all run stateless checks on threads or blocking tasks inside
   one process. Firedancer uses a process per stage, for sandboxing and memory
   locality, and makes the boundary cheap with shared-memory rings. Separate
   worker processes otherwise appear only where the workers are meant to run
   on other machines.
2. **Work is handed over in batches, not one transaction at a time.** Agave
   uses 64-packet batches and verifies in chunks of 128; Firedancer flushes a
   batch when full, idle or 1 ms old; Aptos cuts each incoming batch into one
   chunk per CPU.
3. **Duplicates are dropped before any signature work** (Agave's Bloom
   deduper, reth's known-hash filter, Firedancer's signature cache).
4. **The checked result travels as a type or a flag the next stage trusts.**
   Sui's `VerifiedEnvelope` cannot be serialized, and rebuilding it from stored
   bytes takes an explicit `new_unchecked`. Agave carries a DISCARD bit on the
   packet. reth carries `Recovered<T>` and a shared sender cache.
5. **Checks are repeated only across a trust boundary.** Aptos re-verifies
   every signature at block prepare because batches come from other
   validators. Sui does not re-verify consensus output, Agave re-parses but
   does not re-verify, and reth's execution reads the sender cache.
6. **Only libsodium is equal to Cardano's verifier by construction.** dalek
   `verify_strict` and OpenSSL each need extra pre-checks to match it, the
   batch equation cannot match it, and `@noble/curves` cannot match it at all.

## Aptos

**Process and threads.** One process on a tokio runtime. CPU work goes through
`par_map_blocking` (`crates/bounded-executor/src/par_map_blocking.rs`), which
splits the items into `parallelism` chunks and runs each chunk with
`tokio::task::spawn_blocking`. <!-- doc-links:external -->

**Batching.** `mempool/src/shared_mempool/tasks.rs`
`process_incoming_transactions` filters, applies a per-peer rate limit, fetches
sequence numbers with `par_map_blocking(items, num_cpus::get(), ...)`, then
calls `validate_and_add_transactions`, which validates with the same
`par_map_blocking` call, precomputes `committed_hash()` and `txn_bytes_len()`,
and only then takes `mempool.lock()` and adds each transaction.
`shared_mempool_batch_size` is 300 (`config/src/config/mempool_config.rs`). <!-- doc-links:external -->

**Checked type.** `types/src/transaction/signature_verified_transaction.rs`
defines `enum SignatureVerifiedTransaction { Valid(Transaction),
Invalid(Transaction) }`, built on the consensus side. The mempool's check
produces no type that carries forward. <!-- doc-links:external -->

**Pool.** `mempool/src/core_mempool/transaction_store.rs`: in memory only, a
map per account plus priority, TTL, timeline, parking-lot and hash indexes.
Limits are 2,000,000 transactions or 2 GiB in total and 100 per user. <!-- doc-links:external -->

**Repeats.** Every check is repeated. `consensus/src/pipeline/pipeline_builder.rs`
creates `SIG_VERIFY_POOL`, a 16-thread rayon pool, and the prepare stage
re-verifies every transaction in the block with
`into_par_iter().with_min_len(optimal_min_len(n, 32))`. Block batches arrive
from other validators through the quorum store, so they are untrusted
**(inferred)**. <!-- doc-links:external -->

## Sui

**Process and threads.** One process. `authority_server.rs`
`handle_submit_transaction_inner` verifies inline on the async task; no
`spawn_blocking` was found on that path, and transactions are not batched for
verification.

**Signature cache.** `crates/sui-core/src/signature_verifier.rs` `verify_tx`
computes the digest, looks it up in a verified-digest cache, and verifies only
on a miss. The cache is an LRU of 100,000 entries
(`crates/sui-types/src/signature_verification.rs`). <!-- doc-links:external -->

**Checked type.** `crates/sui-types/src/message_envelope.rs` defines three
wrappers: <!-- doc-links:external -->

| Type               | What it is                                                                                                                                                                 |
| ------------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `Envelope`         | data and signature as received                                                                                                                                             |
| `TrustedEnvelope`  | serializable, documented as "DO NOT USE in networked APIs"                                                                                                                 |
| `VerifiedEnvelope` | not serializable, enforced by a static assert; built by `new_from_verified` or the explicit `new_unchecked`; `serializable_ref` exists for writes to its own database only |

Verified status cannot leave the process by accident, and re-entering it from
stored bytes is a named, greppable act.

**Repeats.** `consensus_validator.rs` verifies again when voting on a block,
which the digest cache makes cheap. Consensus output is not re-verified:
`consensus_handler.rs` calls `VerifiedTransaction::new_unchecked` with the
comment "Safe because transactions are certified by consensus."

## Agave

**Process and threads.** One process, pipelined OS threads joined by bounded
channels of 50,000 entries (`core/src/tpu.rs`). `core/src/sigverify.rs`
`SigVerifyWorkerPool` runs N threads, each receiving one `PacketBatch` at a
time. <!-- doc-links:external -->

**Batching.** 64 packets per batch (`perf/src/packet.rs`); verification runs in
chunks of 128, "Empirically derived to constrain max verify latency to ~8ms"
(`perf/src/sigverify.rs`). Packet payloads are ref-counted buffers and are not
copied between stages. <!-- doc-links:external -->

**Order of work in a verify thread.** Dedupe first, with a Bloom-style deduper
of about 64 million bits and a 2-second age; then drop packets under a priority
floor the scheduler publishes; then sanitize and verify each signature,
stopping at the first failure.

**Verifier.** `Signature::verify` in `anza-xyz/solana-sdk` follows the rules of
dalek `verify_strict`.

**Checked type.** A `DISCARD` bit in the packet's flags
(`perf/src/packet/meta.rs`). The verified batch moves on as a shared pointer and
the consumer trusts the absence of the bit. <!-- doc-links:external -->

**Pool and overload.** Bounded channels of 16,384 entries that evict when full
(`core/src/banking_channels.rs`); forwarding drops when its channel is full. <!-- doc-links:external -->

**Repeats.** The scheduler re-parses each transaction but does not verify its
signatures again.

## reth

**Process and threads.** One process. `crates/transaction-pool/src/validate/task.rs`
spawns one blocking validation task plus `additional_tasks` more (default 1)
on a shared job channel. `validate_batch` walks a batch sequentially with one
shared state provider. <!-- doc-links:external -->

**Order of work.** `crates/net/network/src/transactions/mod.rs` keeps only
unknown transactions (per-peer tracking and a bad-imports LRU), asks the pool
which are still unknown, then recovers senders in parallel with rayon. Dedupe
comes before signature recovery. <!-- doc-links:external -->

**Checked type.** `Recovered<T>` carries the recovered sender.
`crates/evm/evm/src/sender_recovery.rs` keeps a lock-free cache of 131,072
entries shared between network ingress and payload execution; its
documentation says cached senders are trusted without re-checking the
signature. <!-- doc-links:external -->

**Pool.** 10,000 transactions or 20 MB per subpool, 16 slots per sender.

## Firedancer

**Process and threads.** A process per "tile". `src/app/shared/commands/run/run.c`
forks each tile after setting CPU affinity, cgroup and NUMA first-touch, and
each tile has its own seccomp policy. Tiles talk over shared-memory rings: one
ring for metadata and one for payload.

**Batching.** `src/disco/verify/fd_verify_tile.h` flushes a batch when it is
full, when the tile is idle, or after 1 ms. Signatures are verified 8 at a time
in SIMD lanes, each with the result it would get alone; this is not the batch
equation.

**Order of work in a verify tile.** Tiles take fragments round-robin by
sequence number, copy the payload once from the input ring to the output ring,
parse, dedupe on a hash of the first signature, then verify and publish.

**Verifier.** `src/ballet/ed25519/fd_ed25519_user.c` rejects s ≥ L and
small-order A and R, does not enforce canonical encodings, and compares points
where libsodium compares bytes.

**Overload.** Rings are unreliable by design: `src/tango/fctl/fd_fctl.h` calls
backpressure "the worst thing in the world for a large scale distributed
system". A slow consumer is overrun and the loss is counted.

**Published numbers.** `book/guide/tuning.md`: a verify tile "Handles 20-40k TPS
per tile. Recommend running many verify tiles, as signature verification is the
primary bottleneck"; the network tiles each handle more than 1,000,000 TPS. <!-- doc-links:external -->

## Worker-process sequencers

Some rollup sequencers put the stateless checks in separate worker processes
that hold no ledger state and may run on other machines. The shape is: workers
check transactions in chunks on plain threads, then forward each one in a
binary frame that carries a small metadata record (hash, keys, cost, flags)
next to the transaction bytes; the sequencer reads the frame without copying
and trusts the record; a bounded queue applies backpressure down the
connection. The checks run again only when a block is rebuilt from data
availability. The argument for processes here is adding machines, and its cost
is a trust boundary between worker and sequencer that a thread pool does not
have. No public source with measured cross-machine scaling was found.

## Comparison

| System           | Workers                                    | Batch unit                     | Dedupe before verify                | Checked result                      | Repeats checks downstream            | Overload                                |
| ---------------- | ------------------------------------------ | ------------------------------ | ----------------------------------- | ----------------------------------- | ------------------------------------ | --------------------------------------- |
| Aptos            | blocking-task chunks, one per CPU          | one chunk per CPU              | mempool hash index                  | none carried from mempool           | yes, all signatures at block prepare | capacity and rate limits                |
| Sui              | inline on the async task                   | none                           | digest cache hit                    | `VerifiedEnvelope`, digest cache    | on vote, served by the cache         | not read                                |
| Agave            | N OS threads, one batch each               | 64-packet batches, 128 chunks  | Bloom deduper, 2 s                  | DISCARD bit on the packet           | re-parse, no re-verify               | shed by priority floor, evicting queues |
| reth             | blocking tasks, rayon for recovery         | sequential within a batch      | known-hash filter, bad-import cache | `Recovered<T>`, sender cache        | execution reads the cache            | pool limits                             |
| Firedancer       | process per tile, pinned and sandboxed     | 8 SIMD lanes, 1 ms age         | signature cache, dedup tile         | frame on the next ring              | none found **(inferred)**            | drop on overrun                         |
| Worker processes | processes, possibly remote, threads inside | chunks, size- and time-bounded | none                                | metadata record beside the tx bytes | only on rebuild from DA              | block (bounded queue)                   |

## Threads or processes

Firedancer chose processes for isolation and locality, and pays for the
boundary with one memory copy per fragment. Worker-process sequencers chose
them to scale across machines. Agave, Aptos, Sui and reth use one process and
none of their sources argues the point: a bounded channel or chunked blocking
tasks feed a single-writer pool structure.

Node.js states its own position in `doc/api/worker_threads.md`: workers "are
useful for performing CPU-intensive JavaScript operations" and, "Unlike
`child_process` or `cluster`, `worker_threads` can share memory" through
transferred `ArrayBuffer`s or `SharedArrayBuffer`; and workers should be
pooled, because "the overhead of creating Workers would likely exceed their
benefit". `doc/api/cluster.md` warns that sharing one listen socket between
processes "tends to be very unbalanced ... over 70% of all connections ended
up in just two processes, out of a total of eight". <!-- doc-links:external -->

For a node on one machine, what matters is how CPU work is spread, not crash
isolation, so threads sharing memory are the default expectation and processes
have to earn their place with a measurement **(inferred)**.

## ed25519: what the node must match

Cardano's Plutus `verifyEd25519Signature` runs libsodium. iohk-nix pins
`input-output-hk/libsodium` at `dbb48cce54`, whose
`src/libsodium/crypto_sign/ed25519/ref10/open.c` matches upstream `stable`
apart from a fence macro and an include. Without `ED25519_COMPAT`,
verification does this in order:

1. Reject unless s < L.
2. Reject if R's bytes are a small-order point.
3. Reject unless A is canonical (y < p; the sign bit is ignored).
4. Reject if A is a small-order point.
5. Decode A; reject on failure.
6. Compute h = SHA-512(R ‖ A ‖ M) mod L from the original bytes.
7. Compute R' = [s]B − [h]A.
8. Accept only if the encoding of R' equals R byte for byte. This is the
   cofactorless equation, and it rejects a non-canonical R implicitly.

The small-order test is a 7-entry blacklist with the top bit masked, which
covers every encoding of every small-order point.

A node whose verifier accepts more than this admits transactions a fault proof
convicts. One that accepts less refuses valid blocks from other operators.

### Published conformance results

The `ed25519-speccheck` vectors (0–2 small-order A or R; 3 mixed-order, passes
both equations; 4 passes only the cofactored equation; 5 pre-reduced scalar;
6–7 s > L; 8–9 non-canonical R; 10–11 non-canonical A). V accepts, X rejects:

| Library                    | 0   | 1   | 2   | 3   | 4   | 5   | 6   | 7   | 8   | 9   | 10  | 11  |
| -------------------------- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| libsodium                  | X   | X   | X   | V   | X   | X   | X   | X   | X   | X   | X   | X   |
| dalek `verify_strict`      | X   | X   | X   | V   | X   | X   | X   | X   | X   | X   | X   | X   |
| dalek `verify`             | V   | V   | V   | V   | X   | X   | X   | X   | X   | X   | X   | V   |
| OpenSSL 3.0, BoringSSL, Go | V   | V   | V   | V   | X   | X   | X   | X   | X   | X   | X   | V   |
| Zebra (ZIP-215)            | V   | V   | V   | V   | V   | V   | X   | X   | X   | V   | V   | V   |

### Each verifier against libsodium

- **libsodium built natively** is the same code as the reference, so it is
  equal by construction, provided the version's `open.c` is the same.
- **OpenSSL** (`crypto/ec/curve25519.c` `ossl_ed25519_verify`, which Node's
  `crypto.verify` reaches **(inferred)**) checks s < L, decodes A without a
  canonical or small-order check, and compares bytes with the cofactorless
  equation. It lacks three pre-checks: small-order A, small-order R and
  canonical A. Adding those three should give the libsodium accept set
  **(inferred)**.
- **dalek `verify_strict`** (`ed25519-dalek/src/verifying.rs`) rejects
  small-order R and A, requires s < L and compares bytes. It matches libsodium
  on all twelve vectors. The remaining gap is a non-canonical A that is not
  small order, which libsodium rejects and dalek accepts; adding a y < p check
  on A should close it **(inferred)**. <!-- doc-links:external -->
- **`@noble/curves`** (`src/abstract/edwards.ts`) always uses the cofactored
  equation, so it accepts vector 4 in every mode. Pre-checks cannot fix that. <!-- doc-links:external -->
- **Zebra, ZIP-215 and dalek `verify_consensus`** are deliberate supersets.
- **Firedancer's verifier** accepts some non-canonical R encodings that
  libsodium rejects **(inferred)**.

### Batch verification

The batch equation cannot reproduce libsodium. Anza's
`solana-ed25519/src/ed_sigs/verification_key.rs` says it is "the cofactorless
equation, not these checks, that makes batch verification of verify_strict
semantics impossible", and dalek documents that `verify_batch` "uses different
verification rules". A cofactored batch can accept vector 4. <!-- doc-links:external -->

Two things called batching are safe: verifying several signatures in SIMD
lanes with an exact result for each, as Firedancer does, and caching the
pre-checks or the decoded point per public key.

## Node.js mechanics

- **`worker_threads`.** Each worker is its own V8 isolate with its own heap and
  event loop, so garbage collection is per worker **(inferred)**.
  `postMessage` structured-clones its payload; an `ArrayBuffer` in the transfer
  list moves without a copy; a `SharedArrayBuffer` is shared.
- **Shared-memory rings.** Slots of offset and length over one
  `SharedArrayBuffer`, with `Atomics.wait` in workers and `Atomics.waitAsync`
  on the main thread, give results written in place with no clone
  **(inferred)**. No primary source publishes `postMessage` against ring costs.
- **`reusePort`.** `server.listen({reusePort: true})` sets `SO_REUSEPORT`
  (added in v22.12.0), and the kernel spreads connections across the listening
  sockets, so each worker could own a listener and skip the main thread.
- **`cluster`.** Round-robin from the primary is the default; the
  shared-handle mode is documented as badly unbalanced.
- **N-API.** napi-rs `AsyncTask` runs on libuv's pool, which has 4 threads by
  default and is shared with file, DNS and crypto work. A thread pool owned by
  the addon, reporting back through a thread-safe function, avoids that. A
  `Buffer` passed to an addon is read in place.

## Candidate models to prototype

Each runs Phase A once per transaction and hands the result to the one thread
that sequences transactions.

1. **Main thread owns HTTP, workers check.** Today's shape, with the workers
   returning the checked transaction where they now return a verdict. The
   hand-off encoding is the open question: a structured clone of the validated
   value, a compact binary record beside the raw bytes, or raw bytes with a
   decode on the sequencing thread.
2. **Workers own HTTP and check.** Each worker thread listens with
   `reusePort`, parses and checks in place, and hands checked batches to the
   sequencing thread by `postMessage`.
3. **The same over shared-memory rings** in both directions.
4. **Separate ingress processes** forwarding checked batches over a Unix socket
   in a binary frame.
5. **A native verifier under any of these**: libsodium called natively per
   signature from each worker, or a batch call into a thread pool the addon
   owns.

From the systems above: dedupe by transaction id before signature work, hand
over batches of 64 to 256, bound every queue and decide what overload does,
give the checked value a type that untrusted bytes cannot become without a
named constructor, and verify each signature singly with libsodium's rules.
