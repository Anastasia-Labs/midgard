/**
 * Read-only state reconciliation.
 *
 * Compares the four places a node's view of the rollup lives:
 *
 * - L1, read through the node's configured Lucid provider (state queue and
 *   ConfirmedState MMR, deposit and withdrawal orders);
 * - SQL, read inside one `REPEATABLE READ, READ ONLY` transaction so every
 *   table is observed at the same database instant;
 * - the native ledger root, read from the owner or a private store copy;
 * - the SQL ledger cache (`mempool_ledger`) that serves L2 UTxO queries.
 *
 * Reconciliation takes no leases, writes no audit records and never opens
 * the live ledger store. The L1 and native-root
 * reads are repeated after the SQL snapshot and the whole collection retried
 * when either moved, so a comparison never mixes two different chain points.
 *
 * Every check reports PASS, FAIL or SKIPPED with a reason. Transient states the
 * reconciler can prove (a value equal to a recomputed later ledger point) PASS
 * with a note; transient states it cannot prove FAIL unless the operator passes
 * `allowInFlight`, in which case they are listed and accepted.
 */

export { formatStateReconciliationReport } from "./state-reconciliation.check-ledger-cache.js";
export { stateReconciliationProgram } from "./state-reconciliation.state-reconciliation-program.js";
