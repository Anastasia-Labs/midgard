# Native MPF owner

Status: Active

Last reviewed: 2026-12-11 (embedded `fjall` binary KV store, Epoch GC, Rayon
PHAS roots, native witness generation, incremental staging, and raised bounds).

This Rust crate supplies the native `architecture-g-owner` binary shared across
`mg-sequencer`, `mg-node`, and `mg-challenger` via
`@al-ft/midgard-mpf-native` (`../src/`).

From `demo/midgard-mpf-native`, check the crate (format and locked tests) with
`pnpm run native:test` and build the runtime binary with `pnpm run native:build`.
The mg-sequencer suite replays the adversarial corpus against it:
`node scripts/contrib.mjs test --package mg-sequencer --file tests/mpf-differential.test.ts`
from the repository root.

The binary runs in three CLI modes:

- `architecture-g-owner --rpc` — stateless RPC mode (for `BuildScratchRoot` and
  external storage adapters).
- `architecture-g-owner --rpc --db <dir>` — KV-backed RPC mode owning a
  persistent pure-Rust `fjall` LSM binary KV store at `<dir>`, eliminating
  `NeedNodes` / `ProvideNodes` / `PromotionChunk` round-trips.
- `architecture-g-owner --inspect-root <dir>` — offline inspection printing the
  durable 64-hex root (exits with code 3 if uninitialized).

## Embedded binary KV store & Epoch GC

In `--db <dir>` mode, `KvStore` (`src/storage/`) persists partitioned binary
keyspaces directly inside `architecture-g-owner` using `fjall` (pure Rust LSM):

- `nodes`: raw 32-byte BLAKE2b hash → `[last_written_epoch:u64 LE | kind:u8 | packed_prefix | payload]`
- `utxos`: raw out-ref bytes → raw output CBOR bytes
- `roots`, `epochs`, `retired_by_epoch`, `meta`

`PromoteEpoch` atomically persists only newly created reachable nodes and records
replaced nodes under a monotonic epoch ID in one synced `WriteBatch` (zero
per-child refcounts). On a linear prefix prune the owner deletes retired nodes
only when `last_written_epoch < retire_epoch`. Rewinds, snapshot jumps, dropped
side roots and holes in the retained history can leave a node shared without
a matching retirement. Those cuts trace the surviving roots once and scan
stored keys during collection. A rewind moves the marker immediately and
leaves reclamation to the next collection. That collection walks surviving
roots newest first. It repairs node and output epochs overwritten by an
abandoned fork in the same batch as the cut, so the next linear prefix
prune can use retirements again. The epoch record is now a one-byte kind
followed by the 32-byte root, including rewind records. A store with a
pending 41-byte rewind record from the earlier development schema needs
the previous binary to finish collection before switching.

## Owner node cache

The child holds the durable root (the marker), a bounded cache of trie nodes
keyed by content hash, and up to two canonical worker generations.
In KV mode one separate slot supports replay from a retained root. A new
replay fork replaces that slot. Its owner can reconstruct a displaced branch
from the retained parent and the branch's immutable event logs. Persisting
it as a side root releases those logs and leaves the durable root unchanged.

Opening a KV store can replay the database journal before the child handles
`Hello`. Its handshake uses the storage request deadline. Stateless owners
use the shorter handshake deadline and receive their root via `SetRoot`.

In stateless mode, an apply walks the stream's keys from the marker through the cache, selecting
the nodes on the touched paths plus, where deletes could leave a branch with
one child, all of that branch's children (subtree sizes skip this when two
children must survive). If a node is not cached the child answers `NeedNodes`
with every absent hash it can name this round and changes nothing. The parent
reads them from its store, sends them in `ProvideNodes`, and sends the same
`ApplyEvents` again. A child whose delete decides a branch's fate is fetched
before that branch's siblings, so no sibling is fetched speculatively. Each
round reaches at least one level deeper, so a path of n nodes takes at most n
rounds plus one for the siblings of a collapse at its bottom. When nothing is
absent the events are applied to an arena built from the selected nodes,
exactly as before.

Every provided record is authenticated against its hash on entry; one bad
record refuses the whole frame and caches nothing from it. A branch's subtree
size is trusted from the store: a wrong size can only make the arena stop at
an unavailable frontier, never produce a wrong root.

The budget (bytes, from `Hello`) bounds an estimate of the cache's heap use;
the formula is beside `entry_bytes` in `src/owner/node_cache.rs`. Eviction
uses two generations: a hit in the old one moves the node to the young one,
and a trim over budget drops the old generation and makes the young one old.
Trims run only after an apply that built its arena, after
`PromotionCommitted` and after `SetRoot`, never between the rounds of one
apply; after each, the cache is within the budget, and with a budget below
one block's working set that may mean empty. `PromotionCommitted` puts the
block's new reachable nodes in the cache. Memory is the budget plus the open
generations' arenas; per-block limits on events, ops, arena nodes and
generations stay.

## Owner RPC (schema 2)

All integers are little-endian. A frame is `length:u32` (bytes after this
field), then `MGRP`, `schema:u16 = 2`, `kind:u16`, `request_id:u64`,
`owner_epoch[16]`, `payload_length:u32`, the payload, and a 32-byte
BLAKE2b-256 digest of `MIDGARD-MPF-OWNER-RPC-V2` followed by every frame byte
from the magic to the end of the payload. Frames are at most 256 MiB, and
`ProvideNodes` and `PromotionChunk` payloads at most 16 MiB. Any request may
be answered with
`Error = 23`, whose payload is a UTF-8 message.

| Request                   | Reply                                              |
| ------------------------- | -------------------------------------------------- |
| `Hello = 1`               | `HelloAck = 2`                                     |
| `SetRoot = 3`             | `Ready = 6`                                        |
| `Fork = 7`                | `Forked = 8`                                       |
| `ApplyEvents = 9`         | `NeedNodes = 24` or `Applied = 10`                 |
| `ApplyChild = 54`         | `Applied = 10` (KV append)                         |
| `ApplyIncremental = 37`   | `Applied = 10` (KV mode, atomic per-call rollback) |
| `ProvideNodes = 25`       | `NodesProvided = 26`                               |
| `Discard = 11`            | `Discarded = 12`                                   |
| `PreparePromotion = 13`   | `PromotionChunk = 14`..., then `PromotionEnd = 15` |
| `PromotionCommitted = 16` | `PromotionCommitted = 16`                          |
| `PromoteEpoch = 29`       | `EpochPromoted = 30` (KV mode)                     |
| `RewindToRoot = 31`       | `RootRewound = 32` (KV mode)                       |
| `PruneBeforeEpoch = 33`   | `EpochPruned = 34` (KV mode)                       |
| `RetainRoots = 35`        | `RootsRetained = 36` (KV mode)                     |
| `ProveWitness = 39`       | `WitnessProof = 40` (KV mode, Aiken Plutus CBOR)   |
| `ReadNodes = 41`          | `NodesRead = 42` (KV mode)                         |
| `AdoptRoot = 43`          | `RootAdopted = 44` (KV mode)                       |
| `UtxoOp = 45`             | `UtxoResult = 46` (KV mode)                        |
| `MetaOp = 47`             | `MetaResult = 48` (KV mode)                        |
| `AdoptRootChunk = 49`     | `RootAdopted = 44` (KV staging)                    |
| `ReadMembership = 50`     | `Membership = 51` (KV mode)                        |
| `ForkRetained = 52`       | `Forked = 8` (KV replay slot)                      |
| `AdoptRetained = 53`      | `RootAdopted = 44` (KV side root)                  |
| `BuildScratchRoot = 27`   | `ScratchRoot = 28` (Rayon-parallel PHAS root)      |
| `Diagnostics = 17`        | `DiagnosticsResult = 18`                           |
| `Ping = 19`               | `Pong = 20` (payload echoed)                       |
| `Shutdown = 21`           | `ShutdownAck = 22`                                 |

Payloads (offset: field):

- `Hello` (40 bytes): 0 `binary_sha256[32]`, 32 `cache_budget_bytes:u64`.
- `HelloAck` (86 bytes): 0 `schema:u16 = 2`, 2 `binary_sha256[32]`,
  34 `cache_budget_bytes:u64` (echoed), 42 `max_events:u32`,
  46 `max_ops:u32`, 50 `max_generations:u32 = 2`, 54 BLAKE2b-256 of
  `MIDGARD-MPF-OWNER-BLAKE2B-SELFTEST-V1` (32 bytes).
- `SetRoot` (32 bytes): `root[32]`; the empty root is allowed. Refused while
  any generation is open. The parent sends it once after `Hello` and again
  whenever it moves the durable root back. Until the first one, `Fork`,
  `ApplyEvents`, the promotion messages and `Diagnostics` answer
  "Architecture G owner is not ready".
- `Ready` (32 bytes): `root[32]`.
- `Fork` (32 bytes): `base_root[32]`. `Forked` (48): `id[16]`, `base_root[32]`.
- `ForkRetained` uses the `Fork` layout. The base must be retained.
  An open replay generation cannot move the marker.
- `ApplyChild` carries the same generation ID and event stream as
  `ApplyEvents`. It starts the next header on the preceding candidate root.
  Only a canonical worker fork can build an append, up to twenty headers.
  A refused child leaves the preceding candidate available for another
  attempt or promotion. `Discard` publishes nothing. `PromoteEpoch` with
  automatic epoch allocation (generation ID, then eight zero bytes) accepts
  an optional one-byte submitted header count. It discards any unsubmitted
  suffix. An absent count promotes the whole generation. Zero, a count
  larger than the built chain, or a count with an explicit epoch is refused
  before changing the marker. It writes each submitted root and retirement list
  with consecutive epochs in one synchronous batch. Only the final root
  becomes the durable marker. Ordinary `ApplyIncremental` chunks still
  belong to a single header.
- `AdoptRetained` carries `id[16]` followed by `candidate_root[32]`. On a
  match the owner verifies the reachable delta and returns the adopted
  root and its 64-bit epoch. For a chain of up to twenty fresh side roots
  starting at the durable tip, the child remembers the retirement hashes.
  Together these buffers are limited to one arena's node count. After
  checking each verified delta against the processed SQL row, the owner
  can finish the oldest reservation with `PromoteEpoch` using the same ID
  and exact returned epoch. The marker and retirement chunks commit
  atomically without releasing later reservations. A stale ID, a dropped
  root or an intervening write requires a fresh checked apply.
- `ReadMembership` takes `root[32]`, a 32-bit count and that many 32-bit
  length-prefixed keys. `Membership` returns one presence byte per key
  in request order.
- `ApplyEvents`: `id[16]`, then the `MEGO` event stream.
- `NeedNodes` (20 + 32n bytes): 0 `id[16]`, 16 `count:u32 = n`, 20 `n`
  hashes, sorted and unique, none of them cached. The generation is
  unchanged; resend the same `ApplyEvents` after providing them.
- `Applied` (100 + 32n bytes): 0 `id[16]`, 16 `candidate_root[32]`,
  48 BLAKE2b-256 of `MIDGARD-MPF-ARCH-G-EVENT-LOG-V1` and the event stream,
  80 `count:u32 = n`, 84 `n` event roots, then `proof_duration_ns:u64` (walk
  and arena build of the final round) and `mutation_duration_ns:u64`.
- `ProvideNodes` (1 byte to 16 MiB): one or more concatenated node records in
  the record format below. Already cached nodes are accepted.
- `NodesProvided` (4 bytes): `count:u32`, the records in the frame.
- `Discard` (16 bytes): `id[16]`; `Discarded` echoes it.
- `PreparePromotion` (16 bytes): `id[16]`. `PromotionChunk`: concatenated
  records of the generation's new reachable nodes, sorted by hash.
  `PromotionEnd` (116 bytes): `id[16]`, `base_root[32]`,
  `candidate_root[32]`, `record_count:u32`, BLAKE2b-256 of
  `MIDGARD-MPF-OWNER-PROMOTION-V1`, base, candidate and every record.
- `PromotionCommitted` (16 bytes): `id[16]`; the reply is `candidate_root[32]`.
  The marker moves to the candidate, the new nodes enter the cache, and every
  open generation is dropped.
- `Diagnostics`: empty. `DiagnosticsResult` (88 bytes): 0 `marker[32]`,
  32 `cached_nodes:u64`, 40 `cached_bytes:u64`, 48 `generations:u64`,
  56 `generated_nodes:u64`, 64 `generated_bytes:u64`, 72 `VmRSS_kib:u64`,
  80 `VmHWM_kib:u64`.

## Node records and events

All integers are little-endian. Hashes are canonical 32-byte BLAKE2b-256
values. Prefixes contain one nibble per byte so malformed digits can be rejected
without an ambiguous packed-tail representation.

Each node record is `kind:u8, hash[32], prefix_len:u8, prefix[prefix_len]`. A
leaf (kind 1) continues with `key_len:u16, value_len:u32, key, value`. A branch
(kind 2) continues with `size:u64, child_bitmap:u16`, then one 32-byte hash for
every set bit in ascending child order. In the event stream each event is
`op_count:u32` followed by its ops. An op is
`kind:u8, key_len:u16, value_len:u32, key, value`; insert is kind 1 (including
an empty value) and delete is kind 2 with a zero value length.

## Bounds

The event stream's own caps may only tighten the absolute limits: 250,000
events, 1,000,000 ops and 512 MiB per stream. An apply's arena holds at most
4,000,000 nodes. Every length uses checked parsing. Inserting a present key or
deleting an absent one fails the whole `ApplyEvents` (or rolls back the failed
`ApplyIncremental` batch atomically).
