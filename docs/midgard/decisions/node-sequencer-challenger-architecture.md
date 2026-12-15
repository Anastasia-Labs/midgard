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
  - `mg-node` serves the public wallet/dApp RPC: `GET /utxos`, `GET /utxo`, `POST /utxos?by-outrefs`, `GET /blocks`, `GET /block`, `GET /tx`, `GET/POST /tx-status`, `GET /deposit-status`, `GET /bridged-policies`, `GET /protocol-info`, `GET /healthz`, `GET /readyz`, local `POST /tx/evaluate`, `POST /submit` forwarding, and opt-in `GET /txs` (`--index-history` / `--archive`).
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
- **Signed soft-confirmation feed (sub-second UX at $O(1)$ sequencer cost):**
  - `mg-sequencer` publishes batched (50–100 ms), Ed25519-signed accepted-tx deltas (`parentHeaderHash`, `seq`, `operatorKey`, `txId`, `txCbor`, `spentOutRefs`, `producedOutputs`) on `/midgard/<hubOraclePolicyId>/soft-feed/v1` over libp2p GossipSub.
  - `mg-node` (when `--soft-feed` is enabled) accepts a delta only if its signature is valid for `hubOraclePolicyId`, `operatorKey` matches the currently scheduled active operator from L1, and `parentHeaderHash` matches `mg-node`'s landed tip.
  - Soft deltas live strictly in an ephemeral in-memory overlay (`spent`, `produced`, `softTxStatus`), are never persisted to disk, and are automatically discarded/rebased whenever a new L1 block lands, an L1 reorg occurs, or the operator shift rotates.
  - `mg-challenger` never subscribes to or reads soft-confirmation state.

### 6. Bounded default storage on `mg-node`

- Default `mg-node` stores only live/retention-bounded read projections:
  - `live_utxos` indexed by `(address, outref)` and `outref`;
  - `block_undo` (per-header spent/produced delta for $O(\text{block size})$ rewind on L1 reorgs or fraud-proof header removals);
  - `landed_blocks` indexed by `(end_time DESC, header_hash DESC)`;
  - `tx_inclusions` pruned past the retention window unless `--archive` is set;
  - `block_deposits` and `block_withdrawals` retained for at least `2 * block_maturity_ms` (unbounded under `--archive`) so `GET /deposit-status` reports deposit inclusion status and `GET /withdrawal-status` generates on-demand counted-MPF + `ConfirmedState` MMR membership proofs against each merged block's `withdrawals_root` for permissionless direct settlement (`midgard-user claim-payout`).
- Spendable-UTxO pending-withdrawal exclusions, `/deposit-status`, and `/withdrawal-status` combine `mg-node`'s `midgard-l1-follower` event tables with its SQLite event projections.
- Settlement in `mg-sequencer` is completely stateless over live L1 chain state (no `settlement_jobs`/`settlement_attempts` tables, up to `MAX_IN_FLIGHT_SETTLEMENT_TXS = 4` concurrent batched `AbsorbDeposits` / `SettleWithdrawals` / `ConsolidateReserve` transactions).
- Unbounded `address_history` (`GET /txs`) is strictly opt-in via `--index-history` / `--archive`.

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
