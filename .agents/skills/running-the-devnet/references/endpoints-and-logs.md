# Endpoints, readiness reasons and logs

Ports are defaults. A linked worktree or an explicit Ogmios port shifts them;
`devnet-stack status` and the run's `run.env` have the real ones.

## Endpoints

| Service                    | Default port                    | Paths                                                                                                          |
| -------------------------- | ------------------------------- | -------------------------------------------------------------------------------------------------------------- |
| Sequencer (`mg-sequencer`) | `PORT`, 3000                    | `/healthz` live, `/readyz` ready, `/pipeline-status` commit, confirmation and merge progress                   |
| Sequencer metrics          | `PROM_METRICS_PORT`, 9464       | `/metrics`, only with `listen --with-monitoring`                                                               |
| `mg-node` in a devnet      | 3001                            | `/readyz`                                                                                                      |
| DA committee member        | `DA_COMMITTEE_API_PORT`, 8787   | `/healthz`, `/readyz` (with `counts` and `l1Source.status`), `/v1/manifest`; a second devnet member is on 8788 |
| Watcher                    | `WATCHER_OPERATIONS_PORT`, 7402 | `/readyz`, `/v1/status` (answers 200 even when not ready), `/v1/metrics`                                       |
| Retained DA reader         | 7406 in a devnet                | `/readyz`                                                                                                      |
| Kupo                       | 2442 devnet, 1442 Docker stack  | `/health`: 202 while catching up, 200 once caught up                                                           |
| Ogmios                     | 2337 devnet, 1337 Docker stack  | `/health`                                                                                                      |

## How to read a reason

- "Wait" means the service clears the reason itself once the cause is gone.
- A name before a `:` carries parameters. A public profile may show the name
  alone.
- An entry under `details` leaves the service ready.
- A temporary failure (connection, timeout, busy database) is retried on a
  timer. Anything else is read again only when the L1 view changes, or not until
  a restart, so fix the cause.
- A sequencer exits only when a restart could help: a temporary failure that
  lasted past its limit (15 minutes for the database, 10 for the L1 node at
  startup). It then logs `node_transient_budget_exhausted source=... reason=...`.
  Otherwise it stays up and unready.

## Node `/readyz` reasons

`scripts/ci/check-readiness-reasons-doc.mjs` fails when a reason in the
sequencer's catalogue (`demo/mg-sequencer/src/services/readiness-catalogue*.ts`)
is not named here. Keep each entry to what it means and what to do.

Starting up:

- `startup_incomplete`: still starting. `stage` and the reasons after it say
  where.
- `startup_failed`: a step failed for good; read `failedStage`, `failedStep` and
  `failedReason`, fix the cause and restart. "This database serves deployment X,
  not the configured deployment Y" means the database belongs to another
  deployment: use a fresh one.
- `lucid_initialization_pending`, `l1_slot_mapping_pending`,
  `reward_account_status_unavailable`, `da_provider_assertions_unavailable`: an
  L1 read failed. Check the L1 node and its transport.
- `l1_node_config_pending`: the cardano-node configuration files do not exist
  yet. Check the configured paths.
- `role_non_follower_l1_config`: a setting names a Kupo, Ogmios or Blockfrost
  source. Unset it (the log names it) and restart.
- `l1_node_unconfigured`: set `L1_NODE_SOCKET_PATH`, `L1_NODE_CONFIG_PATH` and
  `L1_NODE_TRANSPORT_BINARY_PATH`.
- `l1_index_unconfigured`: the addresses to follow cannot be built. Check the
  deployment manifest and the node keys.
- `l1_slot_config_mismatch`: the L1 node is on another network than the
  deployment.
- `database_unreachable`: restore Postgres.
- `database_connection_failed`: wrong credentials or a missing database.
- `database_schema_incompatible`: another schema created this database. Drop it
  and create it empty.
- `deployment_manifest_missing`, `deployment_manifest_mismatch`,
  `deployment_manifest_unverifiable`: the manifest is not configured, does not
  match the deployment, or cannot be read. The sequencer never deploys; deploy
  first, then fix the path or configuration.
- `availability_reward_account_unregistered`,
  `reserve_observer_reward_account_unregistered`: register that reward account.
- `ledger_signature_verifier_unavailable`: the Ed25519 verifier did not start.
  Read its error in the log.
- `validation_worker_unresponsive`, `validation_worker_crashed`: a validation
  worker timed out or died; the pool is restarted three times. Check machine load
  and the worker's error.
- `validation_worker_load_failed`, `validation_worker_start_failed`: the build is
  incomplete or the worker cannot load. Rebuild and read the log.
- `l1_driver_transient_failure`: the L1 driver used up its retries. Read the
  `node_transient_budget_exhausted` line.

Running checks:

- `operator_not_yet_active`: wait for the operator's activation.
- `db_unhealthy`: check Postgres and its connection settings.
- `stale_heartbeat:<worker>:<age>`: that worker stopped reporting. Read its log
  lines.
- `queue_depth_exceeded`, `pending_pool_age_exceeded`: transactions arrive faster
  than they are processed. If it does not drain, look for a stale worker.
- `pending_pool_stopping`: shutting down. Send no new traffic.
- `validation_worker_pool_degraded`, `validation_worker_job_timeout`: a worker is
  missing or hung; the pool restarts it. Read its error if it repeats.
- `unresolved_block_submission`: a submitted block is neither confirmed nor
  dropped. Check that the L1 node is synced.
- `state_queue_lease_held_long:<holder>:<ms>`: the holder has blocked commits for
  over ten minutes. Check that it is progressing (a large `mpf-audit` is slow but
  normal) and stop it if not.
- `settlement_worker_failing:<count>:<error>`: read the named error.
- `native_mpf_owner_unavailable`, `native_mpf_owner_unhealthy`: the native ledger
  process is not up yet. Wait, then read its log.
- `native_mpf_owner_stuck`: it failed the same way repeatedly, or the binary is
  not the pinned one. Fix the cause and restart.
- `native_mpf_owner_recovery_pending`: wait.
- `provider_query_degraded` (detail), `provider_query_unhealthy`: the L1 provider
  is not answering. Check cardano-node and its sync.
- `pending_finalization_age` (detail): the oldest commit is overdue. Read the
  commit log lines for its header.
- `operator_membership_unavailable` (detail): the operator has not appeared in
  the operator set yet.
- `l1_transport_unready:<reason>`: the transport is not connected. Check
  cardano-node and its socket; reasons are in `demo/l1-node-transport/README.md`.

Committing blocks:

- `commit_base_pending`, `commit_window_pending`: wait.
- `commit_scheduler_alignment_failed`: the operator cannot take or pass its turn.
  Read the "Pre-lease scheduler alignment" warning; an empty wallet is common.
- `commit_worker_failed`: read the commit worker's error.
- `commit_submit_refused:<code>`: the commit was refused before it was sent and
  is retried. `COMMIT_ANCHOR_NOT_CANONICAL` waits for the follower,
  `SIGNING_FAILED` is the operator key, `INTENT_JOURNAL_REFUSED` has its own
  reason, `UNCLASSIFIED` is anything else.
- `commit_worker_verifier_unavailable`: check the libsodium install if it survives
  a restart.
- `commit_worker_withdrawal_unclassifiable`: a due withdrawal cannot be read. The
  detail names its event; compare the row with L1.
- `commit_build_held:<stage>`: that stage failed and nothing was committed. Read
  the "Holding the block build" error.
- `commit_stage_breaker:<stage>` (detail): too many transactions failed that stage
  in one build; the rest wait. See `tx_rejections`.
- `commit_da_frame_pressure:<kind>:<percent>` (detail): blocks are nearing the DA
  size limit.
- `commit_da_frame_events_overflow`: a block's events alone exceed the DA size
  limit. Report it.
- `commit_anchor_unavailable`: wait for the follower to advance.

The operator:

- `operator_removed`: the operator retired or was slashed. The process exits by
  design; recover the bond and register again.
- `operator_watchdog_manifest_mismatch`, `operator_watchdog_manifest_unverified`:
  the watchdog strikes nobody until the manifest matches and can be read.
- `operator_watchdog_takeover_failing`: a due strike or retirement keeps failing.
  `insufficient_funds` or `wallet_inputs_empty` means fund the wallet.
- `operator_set_unhealthy`, `operator_set_unavailable`: the operator directory is
  malformed, or not published yet. Read the detail.
- `operator_activity_record_prune_floor` (detail): see
  `landed_frontier_prune_floor`.

Defending a disputed block. Each entry carries its deadline:

- `validation-trace-defense-awaiting`, `validation-trace-defense-one-step`,
  `validation-trace-defense-won-pending-expiry`,
  `validation-trace-defense-funding-pending`: wait.
- `validation-trace-defense-thread-lost`,
  `validation-trace-defense-operator-fault`,
  `validation-trace-defense-history-pruned`: nothing left to do here. For a lost
  thread, read the defender's log to learn why it was not answered.
- `validation-trace-defense-trace-disagrees`,
  `validation-trace-defense-material-unavailable`,
  `validation-trace-defense-references-unresolved`: the next move cannot be built.
  Check the defender's log, the follower and the published references.
- `validation-trace-defense-underfunded`: fund the operator wallet now.
- `validation-trace-defense-not-active`: check the operator's registration.
- `validation-trace-defense-late`, `validation-trace-defense-stalled`: the defence
  is failing close to its deadline. Read the defender's last error at once.

The instance lock:

- `node_instance_lock_held_elsewhere`: another process uses this database. Stop
  it; this one then takes over.
- `node_instance_lock_unavailable`, `node_instance_lock_suspended`: check
  Postgres. Usually clears itself.
- `node_instance_lock_failed`: fix Postgres, then restart.

The L1 follower. Its README, `demo/midgard-l1-follower/README.md`, explains each:

- `l1_follower_catching_up`, `l1_follower_waiting`, `l1_follower_view_unapplied`,
  `l1_follower_view_stale`, `l1_driver_recompute_pending`, `tracked_set_changed`:
  wait.
- `l1_node_unavailable`, `l1_node_behind`: check that cardano-node runs and is
  synced.
- `l1_follower_apply_stuck`: one L1 event cannot be applied. Fix the cause in the
  detail and restart.
- `rollback_beyond_k`, `intersection_outside_history`, `origin_not_on_chain`,
  `store_integrity`, `origin_mismatch`: following has stopped. Find out why, then
  run `midgard-l1-follower reset --to-origin`.
- `origin_after_protocol_init`: `l1Origin` is later than the deployment. Set it at
  or before the manifest's and reset to the origin.
- `l1_follower_schema_refused`: drop the follower store, create it empty, restart.
- `l1_follower_transient_exhausted`: restore Postgres; the process restarts.
- `l1_follower_prune_failing`: the store grows. Read the prune error.
- `l1_follower_unconfigured`: set what the detail names.
- `l1_node_config_unreadable`, `l1_node_config_failed`: check the configured
  cardano-node config paths; the second needs a restart.
- `retention_l1_view_stale`: no L1 view for too long, so old data is not swept.
  Check the L1 node.
- `l1_control_plane_wedged`, `l1_control_plane_hold_timeouts`: an L1 task holds
  the lock too long. Read the named task's log lines; restart if it never ends.

Events and forced orders:

- `startup_preparation_failed`, `l1_driver_recompute_failed`,
  `l1_events_ingestion_failed`, `l1_events_hook_failed`: read the detail; it
  repeats until the cause is fixed.
- `ledger_snapshot_pending`: no peer in `LEDGER_SNAPSHOT_PEERS` served the ledger.
  The detail says why for each peer.
- `l1_events_ingestion_waiting`: wait.
- `l1_events_orphan_recovery`: an event left L1. Wait; if the detail names a
  foreign block, check that a fault proof against it is running.
- `l1_own_block_event_orphaned`: one of our blocks includes an event that left L1.
  Commits stop until that block is removed. Wait.
- `l1_event_identity_conflict`: two rows claim one event. Inspect the named rows.
- `l1_event_undecodable:<count>` (detail): those events are left out; `refused`
  names them.
- `l1_own_block_forced_order_orphaned` (detail): clears when the block leaves the
  queue.
- `forced_admission_divergence:<order>:<code>` (detail): L1 admitted an order this
  process would refuse. Report it.
- `forced_order_carriage_pending`: retried. If it says no content source is
  configured, set `L1_TX_CONTENT_SOURCES`.
- `forced_order_ingestion_failed`: read the detail.
- `landed_frontier_prune_floor`, `intent_journal_replay_prune_floor` (details):
  old data is kept because it is still needed. Look into one that keeps growing.

Our own L1 transactions:

- `state_queue_unhealthy`, `state_queue_unavailable`: the landed queue is
  malformed or could not be read. Read the detail.
- `wallet_seed_pending`, `intent_reconcile_failed`, `intent_reconcile_transient`,
  `intent_commit_anchor_not_deep`, `intent_journal_no_view`,
  `intent_journal_unavailable`: wait; check Postgres if it stays.
- `intent_resubmit_rejected`: the L1 node keeps refusing a resend. Read its
  rejection.
- `intent_input_untracked`, `intent_bytes_mismatch`, `intent_undecodable`,
  `intent_content_ref_missing`, `intent_gate_unjournaled`,
  `intent_unbounded_validity`: nothing was sent. Each is a bug; report it.

Landed blocks and the confirmed ledger:

- `landed_block_awaiting_da`, `landed_block_da_refetch_pending`: wait; check the DA
  committee if it stays.
- `landed_blocks_waiting`, `landed_block_rebase_pending`: wait.
- `landed_block_invalid`: another operator's block is wrong and is never adopted.
  Check that the watcher is proving it.
- `landed_block_own_journal_mismatch`: our block disagrees with our records.
  Processing stops. Report it, then wipe and rejoin.
- `landed_block_event_unknown`, `landed_block_forced_order_pending`: the follower
  store lacks facts the block needs. Reset it with
  `midgard-l1-follower reset --to-origin`, or rejoin.
- `landed_block_origin_after_frontier`: the store starts too late. Use an earlier
  `l1Origin`; `midgard-l1-follower find-origin --tx <hash> --network-magic <n>`
  finds one for an output the detail names. Then reset to the origin.
- `landed_block_local_fault`, `landed_block_verifier_unavailable`: this machine
  failed, not the block. Check libsodium, disk and memory if it survives a
  restart.
- `landed_block_replay_held`, `landed_block_replay_stuck`: re-running a block
  failed locally and is retried. When stuck, check memory and report the detail.
- `landed_block_rebase_failed`, `landed_block_replay_incomplete`,
  `landed_block_replay_failed`: read the detail.
- `mpf_closure_missing`: the ledger store at `LEDGER_MPF_DB_PATH` lacks a root it
  needs. Wipe and rejoin.
- `native_mpf_restore_read_transient`: check the ledger store's disk.
- `confirmed_ledger_base_mismatch`, `confirmed_ledger_behind`: should not occur
  with an intact store. Report it, then wipe and rejoin.

"Wipe and rejoin" is the procedure in
[state-reset](../../../../docs/agents/state-reset.md).

## Watcher `/readyz` reasons

The complete list is `WATCHER_OPERATIONS_READINESS_REASONS` in
`demo/mg-challenger/src/runtime/operations-observability.watcher-operations-readiness-reasons.ts`,
plus the L1 follower reasons above. A local failure never stops the watcher, and
none of these is a verdict on a block. `detail` names the block or proof.

Wait, or fix the L1 connection:

- `startup:<stage>`, `recovery_incomplete`, `l1_source_unavailable`,
  `l1_source_stale`: check the node and follower if it lasts.
- `classification_l1_refused:<reason>`: blocks are not being checked. See
  `MidgardWatcherChecksStopped` in `docs/operations/alerts.md`.
- `retained_da_transport_failed`: retried. See the watcher README.
- `validation-trace-case-contested`, `validation-trace-thread-lost`,
  `validation-trace-defender-won`: no move of ours is left.

Act on these:

- `startup_failed`, `l1_follower_loop_failed`: fix the cause in the detail and
  restart.
- `prover_funding_unavailable`, `validation-trace-wallet-move-unfunded`: send plain
  ada to the prover wallet; the second has a deadline.
- `deadline_at_risk`, `deadline_unsafe`: a proof is running out of time. See
  `deadlineHealth` in `/v1/metrics`.
- `journal_integrity`, `journal_unavailable`, `journal_capacity`,
  `fault_proof_objective_cleanup_failed`: a journal cannot be written. Check the
  disk, and read the journal section of the watcher README before moving a file.
- `launch_scope_incomplete`: not every proof family is installed.
- `active_alert`: read `activeAlerts` in `/v1/status`.
- `supervisor_not_accepting`: shutting down, or blocked by a failure in the log.

Retried on a timer; if it stays, check memory and report the detail:

- `validation_trace_replay_held`, `validation_trace_replay_stuck`,
  `replayed_ledger_local_fault`, `replayed_ledger_local_fault_stuck`,
  `validation-trace-claim-build-held`: re-running a transaction or block failed on
  this machine.
- `fault_proof_objective_quarantined`, `fault_proof_l1_refused:store_inconsistent`:
  one proof is held; the others continue.

Report at once, because a deadline is running or has passed:

- `fault_proof_start_deadline_passed`, `fault_proof_counterparty_deadline_passed`,
  `validation-trace-one-step-required`, `validation-trace-move-unbuilt`,
  `validation-trace-move-fee-over-cap`, `validation-trace-item-pending-hold`,
  `validation-trace-material-hold`, `validation-trace-thread-count-hold`.

## Logs

| Service                                    | Where                                                                                                                      |
| ------------------------------------------ | -------------------------------------------------------------------------------------------------------------------------- |
| `devnet-stack` services                    | `<run>/stack/logs/<service>.log`; a further node under `<run>/stack/node-<n>/`                                             |
| Private chain (cardano-node, Ogmios, Kupo) | `<run>/logs/<service>.log`                                                                                                 |
| Watcher journeys                           | `<run>/work/journeys/sessions/session-*/<command>.log`; appended, so find the start of the attempt you care about          |
| Docker stack                               | `docker compose logs --no-color midgard-node`. It keeps one 1 MB file, so copy it out before a restart. Grafana is on 3001 |
