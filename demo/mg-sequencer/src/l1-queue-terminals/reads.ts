/**
 * What the node reads from the queue-terminal projection, as SQL
 * fragments for the statements that act on it: retention, DA delivery and
 * the operator's reports. Each is re-read inside the statement that acts, so
 * a rollback between a caller's L1 view and its write cannot release a row
 * the rollback put back.
 */
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import {
  type DatabaseError,
  sqlErrorToDatabaseError,
} from "../database/utils/common.js";
import { STATE_QUEUE_OUTPUTS_TABLE } from "../l1-state-queue/schema.js";
import { Database } from "../services/database.js";
import { QUEUE_TERMINALS_TABLE } from "./schema.js";
import { newestTerminalOutcome } from "./terminal-outcome.js";

/**
 * True when `headerColumn` names a header that `node_l1_state_queue_outputs`
 * holds a live state-queue node for (`to_slot IS NULL AND kind = 'node'`).
 * Re-read in the statement that acts, via the `header_hash` index in O(1).
 */
export const liveQueueNodeHeader = (
  sql: SqlClient.SqlClient,
  headerColumn: string,
) => sql`EXISTS (
  SELECT 1 FROM ${sql(STATE_QUEUE_OUTPUTS_TABLE)} AS q
  WHERE q.to_slot IS NULL
    AND q.kind = 'node'
    AND q.header_hash = ${sql(headerColumn)})`;

/**
 * True when `headerColumn` names a header with a terminal row that is not
 * final: its tx is at a height above `finalThroughHeight` (the greatest
 * final height of the caller's view). With no height, every terminal row
 * counts as not final.
 */
export const nonFinalTerminalHeader = (
  sql: SqlClient.SqlClient,
  headerColumn: string,
  finalThroughHeight: number | undefined,
) => sql`EXISTS (
  SELECT 1 FROM ${sql(QUEUE_TERMINALS_TABLE)} AS terminal
  WHERE terminal.header_hash = ${sql(headerColumn)}
    AND ${finalThroughHeight === undefined ? sql`TRUE` : sql`terminal.height > ${finalThroughHeight}`})`;

/**
 * True when `headerColumn` names the merge boundary a reader at finality
 * sees: the newest merged header whose merge is at or below
 * `finalThroughHeight` (the newest merged header overall without one). A
 * rollback of every later merge makes it the confirmed head again; the later
 * merges are held as not final (`nonFinalTerminalHeader`).
 */
export const latestMergedHeader = (
  sql: SqlClient.SqlClient,
  headerColumn: string,
  finalThroughHeight?: number,
) => sql`${sql(headerColumn)} IN (
  SELECT latest.header_hash FROM (
    SELECT terminal.header_hash FROM ${sql(QUEUE_TERMINALS_TABLE)} AS terminal
    WHERE terminal.terminal_outcome = 'merged'
      AND ${finalThroughHeight === undefined ? sql`TRUE` : sql`terminal.height <= ${finalThroughHeight}`}
    ORDER BY terminal.height DESC, terminal.tx_index DESC
    LIMIT 1) AS latest)`;

/**
 * True when `headerColumn` names a header whose newest terminal row is a
 * removal.
 */
export const removedHeader = (sql: SqlClient.SqlClient, headerColumn: string) =>
  sql`COALESCE(${newestTerminalOutcome(sql, headerColumn)} = 'removed', FALSE)`;

/**
 * Deletes the terminal rows the node no longer reads: final (at or below
 * `finalThroughHeight`, so no legal rollback can remove them), and naming a
 * header with neither a DA payload nor a block journal. Returns how many.
 */
export const pruneFinalQueueTerminals = (
  finalThroughHeight: number,
): Effect.Effect<number, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ readonly header_hash: Buffer }>`
      DELETE FROM ${sql(QUEUE_TERMINALS_TABLE)} AS terminal
      WHERE terminal.height <= ${finalThroughHeight}
        AND NOT EXISTS (SELECT 1 FROM da_payloads AS payload
          WHERE payload.header_hash = terminal.header_hash)
        AND NOT EXISTS (SELECT 1 FROM pending_block_finalizations AS journal
          WHERE journal.header_hash = terminal.header_hash)
      RETURNING terminal.header_hash`;
    return rows.length;
  }).pipe(
    sqlErrorToDatabaseError(
      QUEUE_TERMINALS_TABLE,
      "Failed to prune final queue-terminal rows",
    ),
  );
