import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { PendingBlockFinalizationsDB } from "mg-sequencer/database/index";
import type { Database } from "mg-sequencer/services/database";

import {
  type CountRow,
  countValue,
} from "./e2e-finalize-summary.collector-step.js";

/**
 * The node's counts the finalizer gates on. Each is a fact this node holds
 * whichever operator committed the run's blocks:
 * - A dead journal (this node's block can no longer land, its txs went back
 *   to the mempool) can never finish, so it is neither unfinished nor
 *   tx-bearing. A finalized journal is applied or folded.
 * - `committed_l2_txs` is every tx in an applied/folded own block journal
 *   (`pending_block_finalization_txs` + `pending_block_finalizations`) or
 *   marked included by an active landed block. Historical cross-operator tx
 *   inclusions past finality pruning live on `mg-node`, not the sequencer.
 * - `accepted_l2_txs` is every tx this node holds as valid: the ones it
 *   accepted and has not committed (`mempool`, `processed_mempool`) and the
 *   ones in an applied/folded own block journal.
 * - `deposits_consumed` already counts foreign blocks: the fold consumes a
 *   foreign block's deposits as it does an own block's.
 */
export const collectDbCounts = (): Effect.Effect<
  ReadonlyMap<string, bigint>,
  never,
  Database
> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const dead = PendingBlockFinalizationsDB.deadHeadersOf(
      yield* PendingBlockFinalizationsDB.deadJournals,
    );
    const finalized = PendingBlockFinalizationsDB.appliedOrFolded(sql, "f");
    const notDead = sql`NOT ${PendingBlockFinalizationsDB.deadHeader(
      sql,
      "f.header_hash",
      dead,
    )}`;
    const rows = yield* sql<CountRow>`
      SELECT 'deposits_consumed' AS label, COUNT(*) AS count
        FROM deposits_utxos WHERE status = 'consumed'
      UNION ALL
      SELECT 'accepted_l2_txs' AS label, COUNT(*) AS count FROM (
        SELECT tx_id FROM mempool
        UNION SELECT tx_id FROM processed_mempool
        UNION SELECT t.member_id AS tx_id
        FROM pending_block_finalization_txs t
        JOIN pending_block_finalizations f USING (header_hash)
        WHERE ${finalized}
      ) accepted
      UNION ALL
      SELECT 'pending_finalizations_finalized' AS label, COUNT(*) AS count
        FROM pending_block_finalizations f WHERE ${finalized}
      UNION ALL
      SELECT 'pending_finalization_tx_headers' AS label, COUNT(DISTINCT f.header_hash) AS count
        FROM pending_block_finalizations f
        JOIN pending_block_finalization_txs t USING (header_hash)
        WHERE ${notDead}
      UNION ALL
      SELECT 'pending_finalizations_finalized_tx_headers' AS label, COUNT(DISTINCT f.header_hash) AS count
        FROM pending_block_finalizations f
        JOIN pending_block_finalization_txs t USING (header_hash)
        WHERE ${finalized}
      UNION ALL
      SELECT 'pending_finalizations_unfinished' AS label, COUNT(*) AS count
        FROM pending_block_finalizations f
        WHERE NOT ${finalized} AND ${notDead}
      UNION ALL
      SELECT 'mempool' AS label, COUNT(*) AS count FROM mempool
        WHERE included_by IS NULL
      UNION ALL
      SELECT 'processed_mempool' AS label, COUNT(*) AS count FROM processed_mempool
        WHERE included_by IS NULL
      UNION ALL
      SELECT 'committed_l2_txs' AS label, COUNT(*) AS count FROM (
        SELECT t.member_id AS tx_id
        FROM pending_block_finalization_txs t
        JOIN pending_block_finalizations f USING (header_hash)
        WHERE ${finalized}
        UNION SELECT tx_id FROM mempool WHERE included_by IS NOT NULL
        UNION SELECT tx_id FROM processed_mempool WHERE included_by IS NOT NULL
      ) committed
      UNION ALL
      SELECT 'confirmed_ledger' AS label, COUNT(*) AS count FROM confirmed_ledger
      UNION ALL
      SELECT 'finalized_da_manifests' AS label, COUNT(*) AS count
        FROM pending_block_finalizations f
        JOIN node_block_manifests m USING (header_hash)
        WHERE ${finalized}
    `;
    return new Map(
      rows.map((row) => [row.label, countValue(row.count)] as const),
    );
  }).pipe(Effect.orDie);
