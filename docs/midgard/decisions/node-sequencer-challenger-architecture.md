# Separate Midgard into mg-sequencer, mg-node, and mg-challenger

Status: Implemented (2026-11-30). Tracking issue: #999 (`#1000`–`#1009`).

Related:
- [Architecture G is the only MPF engine](architecture-g-sole-mpf-engine.md)
- [Keep watcher verification independent and recoverable](watcher-verification-boundaries.md)
- [Midgard L1 architecture plan](../../exec-plans/l1-architecture-plan.md)
- [Production L2 principles](../../agents/production-l2.md)

## Context

Midgard currently fuses conflicting runtime concerns into two monoliths:

1. `midgard-node` combines block sequencing, L1 commitment, and DA publication with public Blockfrost/Kupo read RPC (`GET /utxos`, `GET /utxo`, `POST /utxos`, `GET /blocks`, `GET /block`, `GET /tx`, `GET /tx-status`, `GET /deposit-status`), unbounded explorer indexing (`address_history` / `GET /txs`), public Plutus evaluation (`POST /tx/evaluate`), and HTTP operator mempool gossip (`POST /peer/txs`, `POST /peer/inventory`). Public read load, explorer write amplification, and user script evaluation share the sequencer's event loop, UPLC pool, and Postgres WAL.
2. `midgard-watcher` fuses keyless L1+DA derivation (`midgard-l1-follower`, retained DA, snapshot bootstrap, and `ReplayedLedger`) with keyed L1 actuation (fault-proof workflows, availability challenges, and funded prover/availability wallets), while running pure-JS MPF over SQLite JSON trie storage and only checkpointing its replayed ledger at `automaticRecoveryMaxDepth + 2`.

At the same time, the underlying primitives—`@al-ft/midgard-l1-follower`, `replayBlockEvents`, `LedgerStore`, and the zero-dependency Rust `architecture-g-owner` MPF engine—already exist and can be composed cleanly across separate roles.

## Decision

Split Midgard's runtime into four role-named processes supported by two shared workspace libraries:

### 1. Processes and shared packages

| Package / Binary | Role | Keys / Bond | Storage & Engine |
| --- | --- | --- | --- |
| **`mg-sequencer`** *(slimmed `midgard-node`)* | Ordering, Phase A/B validation, block building, L1 header commits, DA publication, ledger-snapshot serving, validation-trace defense, operator L1 duties, soft-confirmation publishing, and operator mempool gossip. | Operator key + bond | Lean sequencer DB + `@al-ft/midgard-mpf-native`. No public read RPC, no explorer tables, no `/tx/evaluate`. |
| **`mg-node`** *(new keyless replica / RPC)* | Permissionless L1+DA derivation to the landed tip, bounded read projections, public wallet/dApp RPC, local `POST /tx/evaluate`, multi-operator `POST /submit` forwarding, libp2p snapshot/DA peer serving, optional soft-confirmation overlay, and opt-in archive indexing. | None | `@al-ft/midgard-replica` + `@al-ft/midgard-mpf-native` + SQLite read projection (`live_utxos`, `block_undo`, `landed_blocks`, bounded `tx_inclusions`). |
| **`mg-challenger`** *(replaces `midgard-watcher`)* | Fraud classification (`fault-decision-bridge`), fault-proof execution & supervision, own-thread sweep, and DA availability challenges. | Prover + availability wallets | `@al-ft/midgard-replica` + `@al-ft/midgard-mpf-native` + minimal local decision/proof state. No public RPC, no explorer tables, never consumes soft-confirmation state. |
| **`da-committee-node`** | DA retention, retrieval, and attestation. | Committee key | Unchanged. |
| **`@al-ft/midgard-mpf-native`** *(shared library)* | Extracted `architecture-g-owner` Rust MPF engine, TS RPC client, and native `LedgerStore` batch `apply`/`adopt` adapter. | None | Shared by `mg-sequencer`, `mg-node`, and `mg-challenger`. |
| **`@al-ft/midgard-replica`** *(shared library)* | Keyless L1 follower host, libp2p retained-DA client, ledger snapshot bootstrap, `ReplayedLedger`, and eager landed-tip replay driver. | None | Shared in-process by `mg-node` and `mg-challenger`. |

### 2. Shared derivation library instead of a custom challenger IPC

`mg-node` and `mg-challenger` ship as separate binaries and processes, both composing `@al-ft/midgard-replica` in-process rather than communicating over a bespoke `mg-challenger -> mg-node` network RPC.

Midgard's fault-proof workflows require atomic L1 rollback generation fencing (`store.onGeneration` / `rewindsSince`), active raw-block retention pinning (`follower.proofRetention`), full predecessor MPF `Ledger` access (`replayedLedger.ledgerAt`), and direct local Cardano-node wallet tracking. Composing `@al-ft/midgard-replica` in-process avoids inventing distributed pinning/fencing glue and preserves the self-verifying rule in [watcher-verification-boundaries.md](watcher-verification-boundaries.md). An operator running both roles on one host can point `mg-challenger`'s DA/snapshot peer at its local `mg-node` over libp2p.

### 3. Shared native Rust MPF verification

Pure-JS MPF + SQLite `JSON.stringify` trie storage stalls the event loop on multi-thousand-tx blocks and cannot keep pace with high-TPS L2 traffic.

<!-- doc-links:historical -->
- Extract `demo/midgard-node/native/mpf-event-flat-wasm` and its client into `@al-ft/midgard-mpf-native`.
- Wire a native-backed batch `apply` + `adopt` adapter into `@al-ft/midgard-fault-proofs/ledger-store` using the existing `NeedNodes` / `ProvideNodes` / `PromotionChunk` protocol so MPF verification runs in Rust off the JS event loop.
- Replace JSON trie node encoding in `SqliteLedgerStorage` with compact binary encoding while keeping `witness.ts` inclusion/non-inclusion proofs unchanged.

### 4. Transport boundaries: HTTP for clients, libp2p for nodes

- **HTTP (client plane only):**
  - `mg-node` serves the public wallet/dApp RPC: `GET /utxos`, `GET /utxo`, `POST /utxos?by-outrefs`, `GET /blocks`, `GET /block`, `GET /tx`, `GET/POST /tx-status`, `GET /deposits`, `GET /deposit-status`, `GET /withdrawals`, `GET /withdrawal-status`, `GET /forced-transactions`, `GET /bridged-policies`, `GET /protocol-info`, `GET /healthz`, `GET /readyz`, `GET /sync-status`, local `POST /tx/evaluate`, `POST /submit` forwarding, and `GET /txs` under `--archive`.
  - `mg-node`'s `POST /submit` router accepts multiple `mg-sequencer` endpoints, prefers the currently scheduled active operator (read from its own L1 follower), and fails over if unreachable. Operator-run `mg-node` proxies can be listed in `mg-sequencer`'s `HTTP_TRUSTED_PROXY_PEERS` to forward `X-Midgard-Client-IP`; third-party clients or high-volume callers may also configure separate `readEndpoint` (`mg-node`) and `submitEndpoint` (`mg-sequencer`) URLs in `lucid-midgard`. `mg-node` keeps no per-replica ephemeral `tx-status` cache that breaks behind a load balancer.
  - `mg-sequencer`'s HTTP surface is restricted to `POST /submit`, `GET /protocol-info`, `GET /healthz`, `GET /readyz`, and admin routes.
- **Libp2p (all node-to-node traffic on one host):**
  - DA payload publication and retained-payload serving.
  - Ledger snapshot bootstrap serving (on both `mg-sequencer` and `mg-node`).
  - Signed soft-confirmation feed (`mg-sequencer -> mg-node`).
  - Operator-to-operator mempool gossip and inventory catch-up (replacing HTTP `POST /peer/txs` and `POST /peer/inventory`).

### 5. Head levels, verification modes, and soft-confirmation rules

- **Explicit head levels (`U1`):** `mg-node` eagerly advances its landed tip on every L1 state-queue append and classifies state with explicit head levels: `soft` -> `landed` -> `safe` -> `merged` -> `final`. Read/status/evaluate endpoints accept explicit head selection (`?head=...`) and report the head level served.
- **Script verification modes on `mg-node`:** Every `mg-node` always verifies L1 state-queue authenticity, DA commitments, UTxO transitions, and `post_utxos_root === header.utxosRoot`. Plutus verification supports:
  - `--verify-scripts=full` (default): parallel Rust UPLC verification (`block-replay.parallel-scripts.ts`).
  - `--verify-scripts=optimistic`: uses `block-replay.ts`'s `committedVerdicts` hook to skip Plutus re-execution on landed blocks for high-load RPC tiers relying on `mg-challenger` for Plutus fraud proofs.
- **Client-side UTxO chaining on `POST /tx/evaluate`:** `mg-node` evaluates redeemers locally via the native Rust UPLC pool and accepts an optional `additionalUtxos` parameter (Ogmios pattern) so wallets and DeFi scoopers can evaluate chained intra-block transactions without querying the sequencer.
- **Commit pacing.** The sequencer starts a size-triggered commit when the estimated backlog fills the number of headers that fit on L1, up to 20. A ledger-limited prefix lowers the size target. When more work is already pending the builder may try one extra header and raise the target if that fits. Refused submissions leave accepted transactions in place. Scheduling, building and soft replay include unmarked rows from both pending tables in the same queue. Each header is bounded by the retrieval page, transaction count, ledger operations, transition steps and payload size. A scheduler tick below the target returns before acquiring the L1 permit. The production time ceiling remains 15 minutes, capped at 10 minutes for pending L1 user events. Fuller commits reduce operator L1 expenses at high throughput by reducing submission frequency. The merge worker already batches mature headers.
- **Signed soft-confirmation feed.** Wallets can request `?head=soft` to see accepted transactions and spend their outputs before L1 publication. The active operator can still revise this view.
  - `mg-sequencer` publishes batched (50–100 ms), Ed25519-signed accepted-tx deltas (`parentHeaderHash`, `seq`, `operatorKey`, `txId`, `txCbor`, `spentOutRefs`, `producedOutputs`) on `/midgard/<hubOraclePolicyId>/soft-feed/v1` over libp2p GossipSub.
  - `mg-node` subscribes by default, as an OP Stack node follows unsafe blocks unless `p2p.disable` is set; `--no-soft-feed` (or `softFeed: false` in `--config`) turns it off. It accepts a delta only if its signature is valid for `hubOraclePolicyId`, `operatorKey` matches the currently scheduled active operator from L1, and `parentHeaderHash` matches `mg-node`'s landed tip.
  - The operator signs a live cursor on startup and after a rebuild or landing, then every five seconds, including when the pool is empty. The cursor announces the last signed batch without consuming a sequence number. A subscriber needs a contiguous prefix through the highest cursor it has seen and a live announcement less than 15 seconds old for the current operator, parent and sequence range. A gossiped cursor or batch is dropped when the operator signed it more than 60 seconds before, or 5 seconds after, the subscriber's clock, the bounds the OP Stack applies to gossiped unsafe blocks. Batches fetched from a peer are exempt, and a subscriber that has heard no live cursor for 15 seconds asks its peers, so a subscriber with a wrong clock still follows the stream, a few seconds late. While the next batch cannot be applied, the subscriber retries it only on that check and after a landing.
  - Unless the feed is off, wallet reads and evaluation default to the soft head. The soft head is the last view the operator signed over the landed tip, however old, and the landed tip itself when the node holds none. A silent, restarting or unreachable operator never makes a read fail and never makes `/readyz` fail: every node hears the same operator, so refusing would take all of them out of rotation together. Each response carries `X-Midgard-Soft-Head`: `current` when the node holds every batch a signed live cursor has announced, `behind` otherwise, `none` without a view, followed by `age-ms`, the time since the last live cursor arrived by the node's own clock. `/readyz` reports the same as `softHead`, with the reason when the next batch cannot be applied. A view that is behind may still show a transaction the operator has since rejected. An unexpected sync worker exit stops the CLI with an error so its supervisor can restart it. Explicit `?head=landed` and deeper reads remain available. With the feed disabled, explicit soft requests return 409.
  - Configure one or more `--soft-feed-peer` addresses for live updates and recovery. The subscriber applies consecutive signed batches. On a gap, reconnect or restart it requests missing batches from a peer in pages of up to 64. Relays use a dedicated peer identity stored under `--data-dir`. Persist that directory across restarts and use a different directory per relay. A relay can recover a missing page from the sequencer. A subscriber missing an unavailable prefix waits for a recoverable stream before advancing.
  - After a clean landing of the operator’s own prefix, both sides remove the landed batches and keep the remaining batches in order, starting at one within the same sequence range. The sequencer holds transactions admitted while it switches parent, up to 16,384, and publishes them after the surviving batches. It refreshes replay signatures in the background. A subscriber that held every announced batch stays current across the landing, including when the landing takes its whole view or the block is empty, and asks a peer for batches already signed on the new parent. A subscriber that was missing a batch keeps serving its view as behind until the next live cursor. Only a batch split by the landing needs re-encoding. A commit-stage rejection can also remove accepted transactions and descendants before their parent changes. On rejection, startup, interrupted publication or a complex landing, the sequencer announces a new range of 2²⁴ sequence numbers and rebuilds from the remaining pending rows in admission order. A subscriber keeps serving the old view until it holds the whole replacement, then switches, even if the replacement is empty. A landing in between drops the old view. `soft_feed_stream_restarts_total` counts these restarts on the sequencer. Rollback or operator rotation clears soft state.
  - Provision disk-backed temporary storage for SQLite. Each node uses a private temporary index with a 128 MiB page cache. The defaults allow 6 million transactions, 18 million live outputs and 12,288,000,000 estimated bytes of soft data. Actual disk usage depends on indexes, transaction shapes and space awaiting reuse. Relays cache up to 4 GiB of signed replay data plus database overhead. The sequencer retains the signed frames for the entire pending stream. Size its temporary disk for the unlanded backlog plus the previous stream while re-signing a surviving suffix. A prolonged L1 outage increases this disk requirement. These temporary files are independent of the landed ledger and discarded on close.
  - The operator also signs each refusal (`txId`, code, detail) into the feed. It announces every accepted transaction that a commit or a rebuild drops, after the batch that held it. Of the transactions refused at admission it announces at most 1,024 a second. A subscriber remembers the last 50,000 in memory. `/tx-status` answers `rejected` with the reason unless the transaction is in a block or in the soft view: a refusal is the operator's word, so a later acceptance or commit overrides it.
  - `mg-challenger` never subscribes to or reads soft-confirmation state.
- **Landed-chain health.** When `mg-node` refuses a landed block it keeps serving the last valid state, and `/readyz` stays green: every honest node refuses the same block, so failing would take all of them out of rotation together. The refusal is logged, reported in `/readyz` as `disputed`, exported as `mg_node_disputed`, and named in the `X-Midgard-Landed-Head` header every response carries (`lag=<seconds>`, then `disputed` and `reason`). It clears when the chain drops the block, not when L1 merges it. Falling behind the landed chain for any other reason fails `/readyz` after ten minutes. After a start the lag is `unknown` and `/readyz` fails until the node first catches up, so a restart with old state is never served as current.

### 6. Bounded default storage on `mg-node`

- Default `mg-node` stores only live/retention-bounded read projections:
  - `live_utxos` indexed by `(address, outref)` and `outref`;
  - `block_undo` (per-header spent/produced delta for $O(\text{block size})$ rewind on L1 reorgs or fraud-proof header removals);
  - `landed_blocks` indexed by `(end_time DESC, header_hash DESC)`;
  - `tx_inclusions`, the small status index, retained for at least `2 * block_maturity_ms` and never pruned before its block is final (unbounded under `--archive`). A `not_found` answer carries `recordsFrom`, the time the node's records start;
  - `tx_bodies`, the transaction bytes, dropped once their block is final unless the node runs with `--archive`. Without them `GET /tx` answers `410` with the block that holds the transaction;
  - `block_deposits` and `block_withdrawals` retained for at least `2 * block_maturity_ms` (unbounded under `--archive`) so `GET /deposit-status` reports deposit inclusion status and `GET /withdrawal-status` generates on-demand counted-MPF + `ConfirmedState` MMR membership proofs against each merged block's `withdrawals_root` for permissionless direct settlement (`midgard-user claim-payout`). Each row carries its L2 owner, the address a deposit pays or the key hash that signed a withdrawal, so `GET /deposits` and `GET /withdrawals` read one address's moves from an index. The follower stores the same owner with each L1 event for the moves no block holds yet.
  - `block_forced_transactions`, one row for each forced order a block judged, retained exactly as `tx_inclusions`. An applied one is also stored as an ordinary transaction (`tx_inclusions`, `tx_bodies`, `address_history`), which outweighs every rejection of the same transaction in `GET /tx-status`.
- Spendable-UTxO pending-withdrawal exclusions, `/deposit-status`, and `/withdrawal-status` combine `mg-node`'s `midgard-l1-follower` event tables with its SQLite event projections.
- Settlement in `mg-sequencer` is completely stateless over live L1 chain state (no `settlement_jobs`/`settlement_attempts` tables, up to `MAX_IN_FLIGHT_SETTLEMENT_TXS = 4` concurrent batched `AbsorbDeposits` / `SettleWithdrawals` / `ConsolidateReserve` transactions).
- `address_history`, written only under `--archive`, is keyed by `(address, seq, tx_id)`, so a page of `GET /txs?address=` costs the same however long the history is. It holds landed transactions; `GET /txs` without an address also lists the soft ones.

### 7. Explicit deletion list from `mg-sequencer`

Once `mg-node` and libp2p operator gossip are in place (#1004, #1006, #1007), the following are deleted from `midgard-node` as part of renaming it to `mg-sequencer` (#1008):

<!-- doc-links:historical -->
- Public read/evaluate HTTP routes: `GET /utxos`, `GET /utxo`, `POST /utxos`, `GET /txs`, `GET /tx`, `GET /block`, `GET /blocks`, `GET /deposit-status`, `POST /tx/evaluate`, `GET /tx-status`, `POST /tx-status`.
<!-- doc-links:historical -->
- Explorer/read storage & plumbing: `address_history` table and write-behind path, `HttpReadSql` pool, `database/http-read-pages.ts`, `database/http-read-lookups.ts`, `database/http-tx-status-facts.ts`, `commands/http/utxo-reads.ts`, `commands/http/evaluate.ts`, and `commands/http/transaction-status.ts`.
<!-- doc-links:historical -->
- HTTP peer gossip routes: `POST /peer/txs`, `POST /peer/inventory`, `commands/http/peer-routes.ts`, and peer HTTP ingress permit/rate-limit classes.
- `merge-to-confirmed-state`'s dependency on `BlocksDB`/`ImmutableDB` (replaced with retained `da_payloads` lookup).

## Consequences and rollout

Work proceeds in 10 ordered, CI-green slices tracked under #999:

- **Workstream A (Foundation):** #1000 (this ADR), #1001 (`@al-ft/midgard-mpf-native` + native `LedgerStore`).
- **Workstream B (Derivation, `mg-node`, `mg-challenger`):** #1002 (`@al-ft/midgard-replica`), #1003 (`mg-node` SQLite projection), #1004 (`mg-node` HTTP RPC, `/tx/evaluate`, `/submit` router), #1005 (`mg-challenger` migration).
- **Workstream C (Unified libp2p plane):** #1006 (signed soft-confirmation feed), #1007 (libp2p operator mempool gossip).
- **Workstream D (Cutover):** #1008 (strip & rename `mg-sequencer`), #1009 (devnet, compose, tooling, CI, and E2E verification).
