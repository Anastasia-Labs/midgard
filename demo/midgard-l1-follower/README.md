# midgard-l1-follower

The shared L1 chain follower's store: the canonical L1 facts every role
(operator node, DA committee, watcher) reads, and the one rollback mechanism
they all use, "rewind the facts, then recompute".

This package owns:

- the `FactStore`, with a Postgres adapter (node, committee) and a SQLite
  adapter (`node:sqlite`, watcher only);
- the follower schema as namespaced schema sets, each created whole on an
  empty database and each table headed
  `-- class: <A|B|C|D-t|D-x>; retention: <rule>`;
- the sequential block writer: qualification, facts, the role's
  derivations and the cursor advance in one transaction per block;
- a raw CBOR block decoder that keeps the exact byte slices of each body,
  witness set, datum and redeemer (no dependency on the N2C transport);
- `rewind(target)`: one transaction that truncates every registered temporal
  (D-t) table, un-spends and deletes facts above the target (seed rows by
  their seed point), bumps the generation and logs the rollback;
- the temporal registry, which generates the rewind and prune SQL;
- invariants INV1–INV6, checked at start and (scoped) inside every rewind;
- views `(generation, point)` and their validity check;
- the read API, and budgeted retention pruning;
- the writer lease (one writing process per store) and
  `midgard-l1-follower reset --to-origin`;
- the heads module: the one definition of depth, the levels local, landed,
  safe, final and merged, and `slotNow`.

It also owns the bridge from the node transport's chain-sync events to the
store (`applyChainSyncEvent`, `intersectionPoints`, `startWhenFree`), the
role projection seam (`FollowerProjection`, `projectionStoreOptions`) and the
fork simulator (`./testing`). The live chain-sync client itself
(`@al-ft/l1-node-transport`) and the role wiring live elsewhere. The library entry points never open a connection to a Cardano
node: the origin gate and `find-origin` (below) read the chain through a
caller-supplied `L1NodeTransport`. Only the `find-origin` CLI and the
reward-account reader below open one.

Two subpaths read the node's ledger for the node, the watcher and the tools,
and stay out of the main entry point:

- `./native-reward-account`: a reward account's registration, rewards and
  delegation, queried over the process's shared node transport
  (`queryNativeRewardAccount`), and the node-config genesis identity that
  query is bound to (`readNativeLedgerGenesis`, which reads the node config and
  its Shelley genesis as strict JSON, refusing repeated keys);
- `./protocol-parameters`: the deployment manifest's protocol-parameter
  snapshot derived from the raw Conway `protocol_params` answer.

## Usage

```ts
import { decodeBlock, openPostgresFactStore } from "@al-ft/midgard-l1-follower";

const store = openPostgresFactStore({
  connection: { connectionString: process.env.DATABASE_URL! },
  securityParameter: 2160,
  trackedSet, // protocol addresses, payment credentials and policies (hex); recorded
  wallets, // own wallet addresses: tracked, seeded, never recorded
  temporalTables, // the role's D-t tables
  schemas: [roleSchema], // creates them, with class headers
  derivations: [roleDerivation], // writes them, in the block's transaction
});

const started = await store.start(); // lease, schema, INV1–INV6, load live outrefs
if (started.kind === "store_locked") retryWithBackoff(); // transient
if (started.kind === "intervention") markUnready(started.reason);
await store.initialize({ point: origin, height: originHeight });

// Roll forward / roll backward from chain-sync:
await store.applyBlock(decodeBlock(rawBlockBytes));
await store.rewind(intersectionPoint);
```

Every write returns a typed result and never throws for a chain or store
condition. `intervention` (R1 `rollback_beyond_k`, R2
`intersection_outside_history`, R5 `store_integrity`) means the role reports
unready and keeps running; `error` means the transaction rolled back with
nothing changed and the caller retries with backoff. R5 is sticky until a
restart passes `start()` again. `store_locked` is transient: see the writer
lease below.

## Writer lease

One process writes a store. `start()` takes the store's writer lease first
and holds it until `close()`:

- Postgres: a session advisory lock (one key per database and schema) on a
  dedicated connection outside the pool;
- SQLite: core's `SqliteProcessMutex` on the sidecar file
  `<database>.writer-lease` (an in-memory database needs none).

While another process holds it, `start()` returns `{ kind: "store_locked",
detail }`, never throws and never exits. The caller retries with backoff;
`followChain` (below) reports it as `l1_follower_waiting` with cause
`store_locked`, a transient reason. This is the committee's
active/passive pair: the passive member's follower waits, and takes over
within one retry once the active process dies, because its lock dies with its
session or process.

Each holder bumps a fencing epoch in `l1_follower_writer` at start, and every
write reads it under a share lock. A holder that lost its lease (its lease
connection dropped, or a newer holder bumped the epoch) gets `store_locked`
from its next write and changes nothing; it must call `start()` again, which
re-takes the lease or waits. Reads never need the lease.

A role can lend the store a lease held on its own instance lock's session
(`openPostgresFactStore`'s `writerLease`, from
`PostgresInstanceLock.followerWriterLease`). While that lock is suspended or
passive, the `store_locked` detail is the lock's own refusal, so readiness
names it. The lock is suspended when its session ends, and when
`assertHeldAtServer` finds the server no longer holds it (the session ended
at the server while this side's connection stayed open). It then destroys
that connection and takes the lock again with backoff. The lock's session
sends TCP keepalives after 10 s idle.

A seed write (`insertSeedOutputs`) that fails during its COMMIT has an
unknown outcome: the store reads the requested outrefs back and tracks the
live ones. If it cannot read them back, every write returns `store_locked`
until `start()` reloads the tracked-outref set.

## Origin

The origin is where a role's follower starts. The deployment records it:
before it signs the hub-oracle nonce, the nonce command reads the local
node's tip T, and the finalized manifest carries T as its optional root key
`l1Origin` (`{ slot, blockHash }`). Finalization refuses unless T is on the
local node's chain and before the block holding the deployment's
`prepareHubOracleNonce` tx. Each role starts at T unless the operator
overrides it: `L1_ORIGIN` (`<slot>.<block hash>`) for the node and the
committee, `$.l1.origin` in the watcher config. The override never enters a
profile or manifest. A role whose manifest records `l1Origin` passes it as
`recordedOrigin`, and a store whose origin is after it is R3 (below). A
manifest without `l1Origin` leaves the override as the only origin, and
the role is unconfigured without one; the documented value is then O, the
point immediately before the `prepareHubOracleNonce` block. `parseL1Origin`,
`formatL1Origin` and `checkL1OriginBeforeHubOracleNonceBlock` live in
`@al-ft/midgard-core/l1-origin`; `find-origin` applies that invariant to its
own result.

```ts
startFromOrigin({ store, transport, origin, credit }): Promise<OriginStart>
protocolInitStatus(store, { origin, hubOracleOneShot }, tip): Promise<ProtocolInitStatus>
```

`startFromOrigin` opens chain-sync at `[O]` on a fresh store, takes O's height
from the first block after it (its block number minus one; that block must
extend O) and initializes the store there. It returns `initialized` or
`already_initialized` with `{ cursor, stream, first }` (the runner applies
`first`, acks it and follows the stream), `resume` when the store already has
a cursor at O, an intervention (R4, or `origin_mismatch` below) or a
`StoreError`. It closes the stream on every other path.

- R4 `origin_not_on_chain`: on a fresh start (no cursor, not resuming) the
  node cannot intersect O, or the first block after O does not extend it. A
  failed intersection with a stored cursor, or on a resume, stays R2
  (`intersectionFailure` classifies it).
- R3 `origin_after_protocol_init`: `protocolInitStatus` at the node tip finds
  no stored valid tx spending `hubOracleOneShot` (the protocol-init tx). It is
  `pending` before the cursor reaches the tip and `seen` once the spend is
  stored. It is not sticky. It needs the role's tracked set to qualify the
  init tx (the hub oracle policy), and relies on the init tx staying stored
  while an output it created is live; it can be wrong only after the hub
  oracle NFT is burned and the init tx pruned. With a `recordedOrigin`, a
  store whose origin is after it (a later slot, or another block at the same
  slot) is R3 from the loop's first status, restarts included, so no status
  reads at the tip without it, the protocol-init spend seen or not: it may
  lack outputs created between the two points. Its detail names both
  points and the recovery: set `l1Origin` at or before the recorded one and
  `reset --to-origin`. An origin at or before the recorded one is checked as
  without it.
- `origin_mismatch`: the store was initialized at another origin than the
  configured one, for example after the operator corrected `l1Origin` to
  clear R3. The store is never reset silently; it stays as it is until the
  operator resets the follower store (`reset --to-origin`, below) or restores
  the old origin. A cursor
  that another writer initializes between the check and `initialize` gives
  the same intervention. (`FactStore.initialize` itself still reports the
  case as `{ kind: "origin_mismatch", cursor }`.)

All three are unready reasons: the role fails `/readyz`, stays live on `/healthz`
and keeps running.

`FactStore.txSpending(outRef)` returns the earliest stored valid tx listing
`outRef` as an input (`{ txHash, slot } | null`). It scans `l1_txs`; it is
meant for rare checks such as R3.

### `midgard-l1-follower find-origin`

```sh
midgard-l1-follower find-origin --tx <prepareHubOracleNonce tx id> \
  --network-magic <n> [--socket <node socket>] [--sidecar <binary>] \
  [--from <slot>.<block hash> | --recorded <slot>.<block hash>]
```

Scans the node's chain from `--from` (default genesis) for the tx and prints
`{ l1Origin, origin, prepareHubOracleNonceBlock, txIndex, depth }` as JSON,
where `l1Origin` is the point immediately before the tx's block.

`--recorded` takes the origin the deployment recorded before it signed the tx
(the nonce command's `L1_ORIGIN`, run state `identity.l1Origin`). The scan
starts there, so finding the tx proves the recorded origin is on the node's
chain and precedes the tx's block; the JSON then carries the recorded origin
as `l1Origin` and `origin`. It excludes `--from`.

`--socket` defaults to `L1_NODE_SOCKET_PATH`, `--sidecar` to
`L1_NODE_TRANSPORT_BINARY_PATH`. Exit codes: 0 found, 1 failed, 2 usage, 3
not found (absent after the start point, the start point not on the chain, or
the tx in the chain's first block), 5 not ready (the node transport was not
ready within 60 s; stderr names the reason: `sidecar_unavailable`, the
`--sidecar` binary does not start, or `node_unreachable`, the `--socket` does
not accept). The same scan is
`findOrigin({ transport, txHash, from? })`.

### `midgard-l1-follower reset --to-origin`

```sh
midgard-l1-follower reset --to-origin --postgres <connection string>
midgard-l1-follower reset --to-origin --sqlite <database file>
```

The recovery for R1, R2, R5 and `origin_mismatch`: the next start
initializes at the configured `l1Origin` and replays from it. It needs only
the connection; it reads which tables to clear from the catalog. In one
transaction it:

- deletes every row of every catalog table of class A, D-t or D-x: the
  facts, the seeds, the cursor, the rollback log, and every such role table
  created through the follower;
- never deletes a class B row (own signed material), a class C row, the
  schema ledger, the catalog or the writer row. Class C rows (`l1_scripts`,
  foreign payloads) are immutable and content-addressed, so they are correct
  for any chain and are kept while referenced: the next `prune()`
  removes the `l1_scripts` rows no retained output references, and a role's
  own retention removes its class C rows;
- raises the next generation above every generation the store used, so no
  view taken before the reset validates by generation after it;
- bumps the fencing epoch.

It refuses while a follower holds the writer lease (stop the follower
first), and refuses, deleting nothing, when a table outside the catalog has a
foreign key into a table it would clear. It is idempotent: a second reset
deletes nothing and leaves the next generation as it was. D-x rows are
deleted; the external stores they version (MPF roots, Level nodes) are not.
Exit codes: 0 reset, 1 failed, 2 usage, 4 refused (writer lease held). The
JSON on stdout is `{ reset, nextGeneration, tables }`. A Postgres password may
come from `PGPASSWORD` rather than the connection string. The same operation
is `resetToOrigin(backend)`, which returns
`{ kind: "reset", tables, nextGeneration } | StoreLocked`.

### The tracked-set record

The facts are complete from the origin only for the tracked set they were
applied under. The store records the role's protocol tracked set
(`FactStoreOptions.trackedSet`: addresses, payment credentials and policies,
as sorted lowercase hex) in the bookkeeping table `l1_follower_tracked_set`,
which reset keeps. `initialize` writes it. Own wallets
(`FactStoreOptions.wallets`) are tracked by address but never recorded: the
wallet seed (below) covers them, and adding one never resets the store.

Each `start()` that finds a cursor compares the configured protocol set with
the record (`StartResult.trackedSet`):

- `equal`: nothing happens;
- `removed` (removals only): the record is rewritten; rows for the removed
  items stay until their own retention rule removes them;
- `reset` (any addition, `cause: "added"`, or no record on a store built
  before the record existed, `cause: "unrecorded"`): in one transaction the
  start deletes what `reset --to-origin` deletes (classes A, D-t and D-x;
  class B and class C rows are kept), rewrites the record with its
  `replaying` flag set, and raises the next generation. After the commit the
  generation listeners hear it as a rewind from the old cursor to the origin
  (a reset marker, `reset: true`, with `deleted` empty), and the follow loop
  initializes at the configured origin and replays. The loop logs the added
  items once.

While `replaying` is set the loop's status has `replaying: true` and the
role is unready with `tracked_set_changed` (transient). The loop clears the
flag in the store the first time it reports the cursor at the node tip with
the node available, once the cursor is back at the height it held before
the reset. The process never exits and no operator step is needed. A role
reads the flag with `trackedSetRecord()`, for work that must wait out the
replay. Prune
runs no `retention` prune hook while it is set; `record` hooks run with the
deletes they record (`PruneHook` in `store/context.ts`).

## API

Value types (`Point`, `BlockSummary`, `TxSummary`, `OutputSummary`, `OutRef`,
`StoredOutput`, `StoredTx`, `StoredBlock`, `Cursor`, `View`, `TrackedSet`,
`Intervention`) are in `src/types.ts`. Byte fields are `Buffer`s with the
exact on-chain bytes; slots, heights and indexes are numbers; quantities are
`bigint`s.

### Opening a store

```ts
openPostgresFactStore(options: FactStoreOptions & { connection: PostgresConnection }): FactStore
openSqliteFactStore(options: FactStoreOptions & { path: string }): FactStore
createFactStore(backend: SqlBackend, options: FactStoreOptions): FactStore

type PostgresConnection =
  | { pool: pg.Pool } // caller-owned; close() leaves it open; caller listens for 'error'
  | {
      connectionString: string;
      maxConnections?: number;
      onConnectionError?: (error: Error) => void; // a connection Postgres dropped
    };

type FactStoreOptions = {
  securityParameter: number; // k in blocks
  trackedSet: TrackedSet; // the protocol set, recorded (above)
  wallets?: readonly Buffer[]; // own wallet addresses, tracked but never recorded
  temporalTables?: readonly TemporalTableSpec[];
  schemas?: readonly SchemaSet[];
  derivations?: readonly DerivationHook[];
  retentionPins?: RetentionPins; // columns that keep txs/blocks from pruning
};
```

### `FactStore`

Writers are serialised on one lane. `start()` must succeed before any write,
and every write below can also return `StoreLocked` (the lease was lost).

| Member                                                | Result                                                                                                                                                                                    |
| ----------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `start()`                                             | `{ kind: "ready", cursor, liveOutRefs, trackedSet, replaying } \| Intervention \| StoreLocked` (`trackedSet`: `unchecked`, `equal`, `removed` or `reset`, above)                          |
| `initialize({ point, height })`                       | `initialized \| already_initialized \| origin_mismatch` (with `cursor`), or `StoreError`                                                                                                  |
| `applyBlock(block)`                                   | `BlockApplied { cursor, qualified, created, spent } \| ApplyRejection { reason: "not_initialized" \| "not_on_cursor" } \| Intervention \| StoreError`                                     |
| `rewind(target: Point)`                               | `Rewound { generation, from, to, depth, cursor, unspent, deleted } \| RewindNoop \| Intervention \| StoreError`                                                                           |
| `insertSeedOutputs(at: Point, outputs: SeedOutput[])` | `SeedResult { cursor, inserted, skipped } \| SeedCursorMoved \| StoreError \| StoreLocked \| null` (null: not initialized; `cursor_moved`: `at` is no longer the cursor, nothing written) |
| `seedWallets(addresses, read: WalletSeedRead)`        | `WalletSeedWrite { cursor, seeds, read, inserted, skipped } \| WalletSeedReadFailed \| StoreError \| StoreLocked \| null` (the wallet seed below, in the writer lane)                     |
| `prune(budget = 5000)`                                | `PruneResult { deleted, done, prunedThroughSlot, floorLags } \| StoreError`                                                                                                               |
| `checkInvariants()`                                   | `InvariantReport { ok, violations }` (full INV1–INV6)                                                                                                                                     |
| `cursor()`                                            | `Cursor \| null`                                                                                                                                                                          |
| `currentView()` / `viewValid(view)`                   | `View \| null` / `boolean`                                                                                                                                                                |
| `onGeneration(listener)`                              | unsubscribe function; called after each committed rewind, and after a tracked-set reset (as a rewind to the origin)                                                                       |
| `setTrackedSet(set)` / `trackedSet()`                 | replaces / returns the in-memory tracked set (the protocol set plus wallets); the record is unchanged                                                                                     |
| `trackedSetRecord()` / `endTrackedSetReplay()`        | the recorded protocol set and its `replaying` flag (null before `initialize`) / clears the flag (the follow loop does, at the first tip)                                                  |
| `isTrackedLive(outRef)` / `liveOutRefCount()`         | the in-memory live tracked-outref set                                                                                                                                                     |
| `transaction(mode, run)`                              | a raw `SqlTx` on the store's backend (`"read"` snapshot or `"write"`)                                                                                                                     |
| `close()`                                             | releases the writer lease and the backend after queued writes                                                                                                                             |

Reads (each a consistent snapshot):

| Member                                                              | Result                                                                          |
| ------------------------------------------------------------------- | ------------------------------------------------------------------------------- |
| `liveUtxos(filter: UtxoFilter, at?: Point)`                         | `{ kind: "ok", utxos: StoredOutput[] } \| PointRefusal`                         |
| `output(outRef)`                                                    | `StoredOutput \| null`                                                          |
| `spenderOf(outRef)`                                                 | `{ kind: "unspent" } \| { kind: "spent", txHash, slot } \| { kind: "unknown" }` |
| `txByHash(hash)`                                                    | `StoredTx \| null` (with exact body, witness and aux CBOR)                      |
| `isCanonical(blockHash)`                                            | `boolean`                                                                       |
| `pointStatus(point)`                                                | `{ kind: "canonical", height, depth } \| PointRefusal`                          |
| `blockByHash(hash)` / `blockAtHeight(h)` / `blockAtOrBeforeSlot(s)` | `StoredBlock \| null`                                                           |

`UtxoFilter` is `{ by: "address", address }`, `{ by: "payment_credential",
hash }`, `{ by: "unit", policyId, assetName? }` or `{ by: "outref", outRefs }`.
`PointRefusal.kind` is `point_not_canonical`, `point_beyond_retention` (below
`cursor.prunedThroughSlot`) or `not_initialized`. `pointStatus` reports
`depth` as the heads module counts it: 1 at the cursor.

A backend that owns its pool listens for every connection's `'error'` (an
idle pooled one, and one checked out for a transaction): Postgres dropping a
connection (a restart, a failover, an idle reaper, `pg_terminate_backend`)
never reaches the process as an uncaught exception. The pool discards the
client; a transaction on it rejects, which the follow loop backs off from.

### Views

A view is `(generation, point, height)`. `viewValid(view)` is true while no
rewind happened since it was read, or its point is still stored. To guard a
write in the role's own transaction, run `viewValidIn(tx, dialect, view)` in
it (on Postgres it takes `FOR SHARE` on the cursor row, so no rewind commits
between the check and the write; on SQLite the writer's `BEGIN IMMEDIATE`
does). Intents bind to views too: `recordIntentIn` takes the planner's view
(`builtAt`) and records a stale one with a `stale_at_write` event, and
`decideSubmitIn` is a role's own send decision, taken with the view
check in one transaction. Generations never repeat: `initialize`
starts at the writer row's next generation (0 on a new store), and a reset
raises it above every generation used before.

### Temporal tables and derivations

```ts
type TemporalTableSpec =
  | { name; shape: "versioned"; startColumn; endColumn; parents?; retention }
  | { name; shape: "append_only"; slotColumn; parents?; retention };
type RetentionRule =
  | { kind: "closed_k_deep" } | { kind: "created_k_deep" }
  | { kind: "owner"; description: string };
type DerivationHook = {
  name: string;
  writes: readonly string[]; // every name must be registered
  apply(ctx: { tx; dialect; block; qualified: QualifiedTx[]; previous: Cursor }): Promise<void>;
};
createTemporalRegistry(specs): TemporalRegistry // throws RegistryError
```

A derivation must be a pure function of the block, the facts and the role's
own class B/C content: no clock, randomness or network. It may also insert
class C content, which no rewind or reset removes and a retention prune hook
of the role deletes. A rewind deletes rows
whose start or slot is above the target and reopens versioned rows closed above
it, children before parents. Pruning deletes rows k deep per their
`retention`. A role may also insert
`l1_event_keys` rows (`kind`, `key`, `origin_outref`, `first_canonical_slot`);
the rewind removes keys first seen above its target.

### Decoding and codecs

`decodeLedgerUtxos(answer)` decodes an LSQ UTxO answer (`utxo_by_address`,
`utxo_by_txin`) into `{ outRef, output }` pairs.

`decodeBlock(raw: Uint8Array): BlockSummary` (throws `BlockDecodeError`) takes
one bare Shelley-family block (Alonzo and later: five elements), as the N2C
transport delivers it after the era tag, and returns every transaction, valid
or phase-2-failed. `encodeOutRef` / `decodeOutRef` use the
34-byte form (tx hash, then a big-endian u16 index); `outRefKey` is the hex
form used for maps.

### Heads

```ts
depth(tipHeight, pointHeight): number          // tip − point + 1; the tip is depth 1
heightAtDepth(tipHeight, atDepth): number
levelAtDepth(atDepth, { confirmationDepth, securityParameter }): "landed" | "safe" | "final" | null
levelOf(atDepth | null, parameters, own): "local" | "landed" | "safe" | "final" | null
isSafe(atDepth, parameters) / isFinal(atDepth, parameters)
mergedStatus(mergeTxLevel): { merged: true, level } | { merged: false, level: "local" | null }
createSlotClock({ slotLengthMs, monotonicNowMs? }): { observeTipSlot, tipSlot, slotNow }
createHeads({ confirmationDepth, securityParameter, slotLengthMs, monotonicNowMs? }): Heads
```

The levels: `local` (own, not on the chain), `landed` (depth ≥ 1), `safe`
(depth ≥ cd; liveness only, never a reason to delete, release or retire),
`final` (depth > k) and `merged` (an L2 header whose merge tx has landed,
always reported with that tx's level). Final is strictly deeper than k: a
rollback of k blocks is legal (`rewind` refuses only deeper ones) and
removes depths 1..k.

`slotNow()` is the newest tip slot plus the slots elapsed since that tip
arrived, with elapsed time from `performance.now()`, and it never decreases.
Every tip with a slot above every earlier one re-anchors it at its arrival,
so a monotonic clock that runs fast or slow against the chain errs only
across one gap between blocks, not across the process's uptime. A wall clock
that runs fast or jumps does not move it, and a tip at or below the newest
one (a re-read, a rollback, a stale source) neither re-anchors it nor moves
it back. It is null until the first tip observation; a caller then takes no
L1 decision and retries. It is the only "now" for an L1 validity decision.

No module outside `src/heads.ts` compares a value against
`confirmationDepth` or `automaticRecoveryMaxDepth`; the ESLint rule
`midgard/depth-through-heads` enforces it (see
`docs/agents/lint-rules.md`).

### Lints (`@al-ft/midgard-l1-follower/lint`)

```ts
lintSchema(sets: readonly SchemaSet[], registry?: TemporalRegistry): SchemaLintProblem[]
declaredTables(sets: readonly SchemaSet[]): DeclaredTable[]
```

`lintSchema` fails a `CREATE TABLE` without a class and retention header, an
unknown class, an empty rule, a D-t table that is not registered, a
registered table not declared D-t or D-x, and a class B table with a foreign
key (inline or by `ALTER TABLE`) into a table that is not class B, or that no
schema declares: a reset or a rewind must never be blocked by, or cascade
into, class B rows.

`applySchemas` creates each schema set the database does not hold yet,
records its checksum in `l1_follower_schemas`, and records every table it
declares, with its class, in the catalog `l1_follower_tables`. It refuses a
set whose table lacks its header, and a set the database holds under a
different checksum: that database was created by a different schema and is
recreated (dropped and created empty), never altered. The bookkeeping tables
(`l1_follower_schemas`, `l1_follower_tables`, `l1_follower_writer`,
`l1_follower_tracked_set`, in `FOLLOWER_BOOKKEEPING_DDL`) are created before
any schema set and are not in the catalog. Only tests use
the lint, so it is kept out of the runtime entry point.

### Wallet seed

```ts
seedWallets(store, ledger: WalletLedger, addresses: Buffer[]): Promise<WalletSeedResult>
createWalletSeeder({ store, ledger, wallets }): WalletSeeder
// WalletLedger = Pick<L1NodeTransport, "withLedgerState">
```

The role passes its own wallets to the store as `FactStoreOptions.wallets`
(tracked by address, never in the tracked-set record) and to the seeder.

Own wallets can hold UTxOs the follower never stored: created before the
origin, or paid to a wallet after the origin while it was not tracked (also
by a stored tx whose output to it got no row). `seedWallets` seeds each
wallet once: one with a stored seed point (`l1_wallet_seeds`, class A) is
not read again, across restarts too. For the others it acquires LSQ at the
store's cursor P, reads `utxo_by_address` for them and writes every outref
the store holds no row for as a seed row (`created_slot NULL`,
`seed_slot = P`), and records each wallet as seeded at P, one with no
outputs included. The read and the write run as one task in the store's
writer lane (`FactStore.seedWallets`), so no block, rewind or prune lands
between them: blocks wait for the seed. The read is a scan of the node's
whole UTxO set (tens of seconds on a public network), so its query is sent
with no request deadline (`{ deadline: "none" }`, see the transport's
"Request deadline"); it ends with the node's answer or the node
connection. LSQ acquires only volatile points, so the seed succeeds once
the cursor is within k of the node's tip. It never throws: a `pending`
result names the transient reason (`not_initialized`,
`cursor_not_acquirable`, `ledger_unavailable`, `ledger_answer_invalid`,
`store_error`, `store_locked`).

A seed row is a fact observed at P. A rewind to a target T deletes, in the
same transaction, every seed row with `seed_slot > T` (and un-spends the
rest like any row); rows seeded at or below T observed a state that is still
canonical and stay. The wallet seed points above T go with them. A store
start deletes the seed point of every wallet it does not track: blocks
applied without it hold none of its outputs. INV6: no seed row and no seed
point lies above the cursor, and no stored creator contradicts a seed row
(created after the seed point, or not creating that index).

`createWalletSeeder` owes the seed of each wallet and settles it with
`step()`. The role reports `/readyz` unready with `wallet_seed_pending`
(`WALLET_SEED_PENDING`, detail from `status()`) while `ready()` is false
and calls `step()` after follower steps; a call while a step runs joins
it. `addWallets(addresses)` adds the wallets to the store's tracked set and
owes their seed, and only theirs. After a committed rewind below a
wallet's seed point (which deleted its seed rows and seed point) or a
store reset, the wallet is owed again and is read at a later cursor: the
fresh answer holds a pre-origin UTxO the rollback made live again and drops
an output whose creating tx the fork orphaned. Bootstrap and added wallets take the
same path, with no wait. `wallet_seed_pending` is transient: the role keeps
running and raises no intervention. While a step runs, `status()` reports
`in_flight` with `inFlight` (`at`: the cursor point the ledger read is at,
null while the seed waits for the writer lane; `sinceMs`), so a seed read
in flight shows apart from one never started (`not_initialized`) or the
last attempt's failure. Every wallet starts owed until the
first `step()` finds its stored seed point, so a restart reads nothing from
the ledger for a wallet seeded before.

The role wiring composes it with the origin start: start the store,
initialize at the origin and follow chain-sync; create the seeder once the
store is initialized and call `step()` after each settled follower step
until it is ready (the first steps return `cursor_not_acquirable` while
the follower replays from an origin more than k blocks deep).

### Following chain-sync

```ts
followChain(options: FollowChainOptions): Promise<FollowStatus>
applyChainSyncEvent(store, event: ChainSyncEvent): Promise<FollowStep>
stepSettled(step: FollowStep): boolean // applied, rewound or noop
intersectionPoints(store): Promise<BlockPoint[]>
storePoint(point: BlockPoint): Point; transportPoint(point: Point): BlockPoint
startWhenFree(store, { signal?, backoffMs?, log?, onLocked? }): Promise<StartResult | undefined>
classifyFailure(error): "transient" | "deterministic" | "unknown"
```

`followChain` is every role's follow loop. It starts the store (waiting out
the writer lease), starts from the configured origin or resumes from the
store's own intersection points, applies each event and acknowledges it
once the store settled it, checks `protocolInitStatus` at every tip, and
prunes. It never throws and never exits the process: transient failures
back off (capped exponential, default 500 ms to 30 s) and start again; an
intervention stops the loop and stays in its status until the operator acts
and the process restarts. It resolves with the final status once stopped by
an intervention or by `signal`.

```ts
type FollowChainOptions = {
  store: FactStore;
  transport: Pick<L1NodeTransport, "openChainSync">;
  origin: OriginConfig;
  signal: AbortSignal;
  credit?: number | CreditPolicy; // default FOLLOW_CREDIT_POLICY: 50 while more than 10 blocks behind the tip, 1 at it
  backoffMs?: { initial: number; max: number };
  log?: (line: string) => void;
  onStatus?: (status: FollowStatus) => void | Promise<void>; // awaited; a throw is logged
  stuckAfter?: number; // default 5
  prune?: { budget?: number; everyEvents?: number }; // default 500 rows, every 100 events
  nodeBehind?: {
    slotTime: (slot: number, settled: () => void) => number | undefined; // the slot's start, ms since the epoch; undefined while the role is still reading the slot configuration (lag unknown), and the role calls `settled` when that read ends; a throw skips the check
    boundMs?: number; // default DEFAULT_NODE_BEHIND_MS, 300 000 (5 min)
    checkEveryMs?: number; // the timer while no event arrives; default 10 000
    now?: () => number; // default Date.now
  };
};

type FollowStatus = {
  state: "starting" | "following" | "waiting" | "intervention" | "stopped";
  readiness: { reason: FollowReadinessReason; detail: string }[]; // empty: ready
  interventions: { reason: InterventionReason; detail: string }[];
  waiting: {
    cause: "store_locked" | "stream" | "store" | "apply";
    detail: string;
  } | null;
  stuck: { at: string; failures: number; detail: string } | null;
  protocolInit: "seen" | "pending" | "unknown";
  cursor: { slot: number; height: number; generation: number } | null;
  node: { reason: TransportUnreadyReason; detail: string } | null; // set while the transport is not ready
  tip: { slot: number; height: number } | null; // the node tip of the last applied event
  nodeBehind: { tipSlot: number; lagMs: number | null; boundMs: number } | null; // set while that tip is past the bound, or its lag is unknown (null); derived from tip at every publish
  atTip: boolean; // the cursor is that tip
  replaying: boolean; // a tracked-set reset is replaying; cleared at the first atTip
  events: number; // events applied by this loop
  lastError: string | null; // cleared by the next applied event
  prune: {
    steps: number;
    prunedThroughSlot: number | null;
    lastError: string | null;
    failures: number; // prune passes failed in a row; reset by the next success
    // each role prune floor holding the boundary back, named by the floor
    // (`PruneFloor.name`), with its lag in slots; empty when none does
    floorLags: readonly { floor: string; lagSlots: number }[];
  };
};
```

`readiness` is what the role's `/readyz` reports; `/healthz` is the role's
own concern (the loop never makes the process unhealthy). Its reasons:

| Reason                              | When                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| ----------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `rollback_beyond_k` (R1)            | a rewind deeper than k or below `prunedThroughSlot`, or a roll-backward to the genesis. Stops the loop.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         |
| `intersection_outside_history` (R2) | the node has none of a resumed store's intersection points. Stops the loop.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     |
| `origin_after_protocol_init` (R3)   | at the tip without the protocol-init spend, or a store origin after the deployment's recorded `l1Origin`. The loop keeps following; cleared once the spend is stored, except for a store origin after the recorded one, which needs `reset --to-origin`.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        |
| `origin_not_on_chain` (R4)          | a fresh store's origin is not on the node's chain. Stops the loop.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              |
| `store_integrity` (R5)              | the store fails INV1–INV6 at start or after a rewind. Stops the loop.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           |
| `origin_mismatch`                   | the store was initialized at another origin. Stops the loop.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| `l1_follower_apply_stuck`           | one event failed to apply `stuckAfter` times in a row, or once with a deterministic failure (an undecodable block, a constraint or data error, or an L1 node transport that failed for good, such as a refused handshake). Stops the loop: the process stays up and unready under it until the operator fixes the cause and restarts it.                                                                                                                                                                                                                                                                                                                                                                                                                                        |
| `l1_follower_schema_refused`        | the store refused its schema at start: the store was created by a different schema, or a schema set the schema lint refuses. A schema whose SQL fails to run is not this reason: it is a failed start like any other, sorted by `classifyFailure` (`l1_follower_waiting`, or `l1_follower_apply_stuck` once stuck). Stops the loop: the process stays up and unready under it until the store is recreated (dropped and created empty) and the process restarted.                                                                                                                                                                                                                                                                                                               |
| `l1_follower_waiting`               | backing off from a transient failure: the writer lease (`store_locked`; with a lent lease, the instance lock's refusal), a stream failure or end, or a stream that failed and reopened `STREAM_INTERRUPTED_AFTER` (3) times in a row with no event between (`stream`), a failed start or read (`store`), an apply failure below the stuck threshold (`apply`). Cleared by the next applied event.                                                                                                                                                                                                                                                                                                                                                                               |
| `l1_follower_transient_exhausted`   | a store that does not answer (a transient failure) outlasted `transientBudgetMs` (15 min) with no event settled. Stops the loop `exhausted`; its host logs one named line and exits non-zero, the supervisor's restart being the backoff.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| `tracked_set_changed`               | a start found an addition to the protocol tracked set (or no record) and reset the store; the loop replays from the origin. Transient; cleared, in the store too, at the first report at the node tip.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          |
| `l1_follower_catching_up`           | the cursor is not at the node tip of the last applied event (and before the first one). A role whose decisions stay safe on a lagging view may ignore it.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| `l1_follower_prune_failing`         | `PRUNE_FAILING_AFTER` (3) prune passes in a row failed (a prune hook threw, or the store did): facts past retention stay. One failure is not a reason; the next successful pass clears it.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      |
| `l1_node_unavailable`               | the L1 node transport is not ready (the sidecar or the node is down or restarting); the detail carries the transport's reason. Not bounded: the loop keeps retrying, cleared once the transport is ready. A transport that failed for good stops the loop under `l1_follower_apply_stuck` instead.                                                                                                                                                                                                                                                                                                                                                                                                                                                                              |
| `l1_node_behind`                    | the node tip of the last applied event is more than `nodeBehind.boundMs` behind wall-clock time (only with the `nodeBehind` option); the detail carries the lag. The node is reachable but its chain is stale (syncing, or cut off from its peers), so a role does not submit while it holds. Also set, with the lag unknown, while the role is still reading the slot configuration (`slotTime` answers undefined): the loop never waits on it. Judged from the tip each time a status is published, when that read ends, and by a timer while no status is published; cleared by the first one within the bound. A failed slot time (a throw, or a failed read) is logged and skips that check: the last judged result stands, and the next check reads again. Never an exit. |

`classifyFailure` sorts a failed write: `transient` (Postgres SQLSTATE
classes 08, 40, 53, 55, 57, network errno codes, pg's own connection errors,
SQLite BUSY and LOCKED) never counts toward `stuckAfter`; `deterministic`
(SQLSTATE 22, 23, 42, SQLite CONSTRAINT and MISMATCH) escalates at once;
`unknown` (anything else, and an `ApplyRejection`) counts toward
`stuckAfter`. A failure to start or resume escalates only when
deterministic.

Pruning runs inside the loop, under its error handling: after each applied
event at the tip, and every `everyEvents` applied events while catching up
(then after every event until a step reports `done`), one `prune(budget)`
step. The default budget is 500 rows per table per step, which keeps every
table at its plateau with one step per block; each step is one
write transaction deleting at most 500 rows from each table, so it holds the
writer for a bounded time between two events. A failed step is logged and
reported in `prune.lastError`, and the next one retries.

`applyChainSyncEvent` decodes a roll-forward and applies it, or rewinds to a
roll-backward's point. A rollback to the genesis is R1 `rollback_beyond_k`
without touching the store; an undecodable block is `block_undecodable`.
`intersectionPoints` offers the 64 newest stored blocks, then blocks 128,
256, 512, ... below the cursor, then the store's origin (at most 256 points,
the transport's limit). `startWhenFree` starts the store and waits out
`store_locked` (another process holds the writer lease) with backoff instead
of exiting, telling `onLocked` each time; it returns the first other start
result, or `undefined` once `signal` aborts.

### Role projections

A role's `FollowerProjection` (main entry) bundles its tracked set, D-t
tables, schemas, derivations and retention pins, plus the fork
simulator's optional `traffic`, `protects` and `check`.
`projectionStoreOptions(projections, { securityParameter, trackedSet },
dialect)` merges them into the `FactStoreOptions` the role opens its store
with (`mergeTrackedSets` unions tracked sets). The role's production store
and its fork-simulator cases use the same projection.

## Fork simulator (`@al-ft/midgard-l1-follower/testing`)

Seeded fork scenarios, emitted as the transport's `ChainSyncEvent`s and fed
to the sequential writer. Each episode builds an old branch, rolls back
1..k blocks and builds a new one, in one of five shapes: `reland` (the
subject transaction lands again on the new branch), `never_reland` (it never
does, sometimes because a conflicting spend took its input), `changed_valid_to`
(it lands again with a different upper validity bound), `new_fork_only`
(a transaction only the new branch has) and `phase2_failed` (a failed
transaction whose collateral is spent, re-landed failed, replaced by a valid
one, or absent).

```ts
runForkScenario(scenario, { open, k, projections?, source?, prepare?, walletSeed? }): Promise<ForkRunOutcome>
forkScenarioArbitrary(k, maxEpisodes?, { prune? }): fc.Arbitrary<ForkScenario> // fast-check
forkCorpus(k, { prune? }): NamedScenario[] // every shape and variant at depths 1, k/2, k, and the prune cases
```

An episode with `prune` prunes the store to completion (in budget-2 steps)
after its old branch's last block and again after its rollback: the
rollback rewinds over pruned rows, and its cursor drop leaves rows pruned
before within k of the new cursor. The corpus adds every shape
pruned around a depth-k rollback and the chain of every shape pruned;
`{ prune: false }` leaves prune cases out.

After every event `runForkScenario` checks that the store equals a store
rebuilt from scratch from the canonical chain (every fact and temporal
table), that INV1–INV6 hold, that the tracked outputs and spenders at each
episode's checkpoints match the simulator's own ledger model, and every
plugged projection's `check`. Once the store has pruned
(`prunedThroughSlot` above the origin), "equals" becomes two checks against
the unpruned rebuild: every row the store holds is a row of the rebuild, and
every row the rebuild holds that retention keeps at
`prunedThroughSlot` is in the store (`retainedQueries`, `diffPruned`;
live and recently spent outputs, rows a projection's `retentionPins` pin,
checkpoint blocks, D-t rows by their retention rule). Until then the check is
plain equality. `source` replaces the
in-memory event list with a real one (the transport test serves it through a
fake sidecar and the real frame client).

`walletSeed` (`{ wallets, preOrigin, startAfter, added? }`) runs the wallet
seeder against the simulated node's LSQ from event `startAfter` on, with the
wallets tracked and `preOrigin` UTxOs in the ledger at the origin; `added`
wallets join through `addWallets` after event `atEvent`. After every event
the store's seed rows must be exactly the rows seeded and not rewound (new
rows only at the cursor), the fresh replay tracks and seeds where the store
did, and once the seeder is ready the store's live rows at every wallet must
be exactly the ledger's UTxOs there (no phantom, none missing).

A role adds cases by passing a `FollowerProjection`: its tracked set,
D-t tables, schemas, derivations and retention pins, optional `traffic`
(transactions the simulator mixes into blocks, so the role's own outputs
appear on both branches) and an optional `check` run after every event. Role
packages run their cases from a `test:fork-sim` script; CI runs every
package's `test:fork-sim` (see below).

## Fresh-replay gate

The follower's correctness gate is the fork simulator. After every operation of every scenario (each
roll-forward, rollback, prune and wallet seed), every fact table and every
projection's D-t table must equal a fresh forward-only replay of the
current canonical chain (once pruned: hold only its rows and every row
retention keeps), INV1–INV6 must hold and each projection's `check` must
pass. Role packages plug their projections into the same runner from
their own `test:fork-sim` script. The devnet journeys then run the follower
against real node CBOR, with no Kupo or Ogmios.

## Tests

```sh
pnpm test          # needs the test Postgres on 127.0.0.1:5433
pnpm test:fork-sim # fork simulator and its fresh-replay gate (also Postgres)
```

Set `MIDGARD_TEST_DATABASE_PREFIX` per worktree. `L1_FOLLOWER_PROPERTY_OPS`
sets the property-test length (default 10^4); `L1_FORK_SIM_RUNS` and
`L1_FORK_SIM_POSTGRES_RUNS` set the fast-check run counts (default 200 on
SQLite, 20 on Postgres).

CI runs `test:fork-sim` in the `l1-fork-simulator` job. On a pull request it
runs only when the change touches one of its inputs, which
`scripts/ci/fork-simulator-inputs.mjs` derives from the workspace: every
package that defines `test:fork-sim`, their workspace dependencies, the
follower, the transport and the install pins.
