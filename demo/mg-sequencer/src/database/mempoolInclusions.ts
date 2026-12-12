/**
 * Inclusion marks on the pending tables (`mempool`, `processed_mempool`).
 * A block's included transactions keep their bytes and inclusion mark
 * (`included_by`) until the block's fold into `confirmed_ledger` is final.
 * A rollback clears the mark. Replay can then recover the delta from the
 * bytes if the retention sweeper already released it.
 *
 * - Marked: landed-block processing of any block, this node's own included
 *   (the processing insert, a reland, the rebase).
 * - Cleared: the rollback of a processed block, and the disposal of a dead
 *   own journal (`landed-blocks/own-journals.ts`).
 * - Deleted: once the block's fold is final, by the prune
 *   that releases it (`landed-blocks/final-folds.ts`), never at the fold
 *   itself, so an unfold has nothing to restore. Historical tx-inclusion
 *   queries across all operators live on `mg-node`, not the sequencer.
 *
 * A pending row is an unmarked one. Every reader that means "pending" reads
 * through the helpers here (or filters `included_by IS NULL` itself).
 */
import { SqlClient } from "@effect/sql";
import type { PgClient } from "@effect/sql-pg/PgClient";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";
import * as Tx from "./utils/tx.js";

export const INCLUDED_BY = "included_by";

/** The pending tables, which carry the mark. */
export const PENDING_TABLES = ["mempool", "processed_mempool"] as const;

export type PendingTable = (typeof PENDING_TABLES)[number];

const bytea = (values: readonly Buffer[]) =>
  values.map((value) => `\\x${value.toString("hex")}`);

const headerBuffer = (headerHash: string | Buffer) =>
  typeof headerHash === "string" ? Buffer.from(headerHash, "hex") : headerHash;

/** Every pending (unmarked) row of `tableName`, oldest first. */
export const retrievePendingEntries = (
  tableName: PendingTable,
): Effect.Effect<readonly Tx.EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<Tx.EntryWithTimeStamp>`
      SELECT ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TX)},
        ${sql(Tx.Columns.TIMESTAMPTZ)}
      FROM ${sql(tableName)}
      WHERE ${sql(INCLUDED_BY)} IS NULL
      ORDER BY ${sql(Tx.Columns.TIMESTAMPTZ)} ASC, ${sql(Tx.Columns.TX_ID)} ASC`;
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to retrieve the pending rows"),
  );

/** The bytes of the pending rows of `tableName` among `txIds`. */
export const retrievePendingValues = (
  tableName: PendingTable,
  txIds: readonly Buffer[],
): Effect.Effect<readonly Buffer[], DatabaseError, Database> =>
  Effect.gen(function* () {
    if (txIds.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<Pick<Tx.EntryNoTimeStamp, Tx.Columns.TX>>`
      SELECT ${sql(Tx.Columns.TX)} FROM ${sql(tableName)}
      WHERE ${sql(Tx.Columns.TX_ID)} = ANY(${byteaArray(sql, [...txIds])}::bytea[])
        AND ${sql(INCLUDED_BY)} IS NULL`;
    return rows.map((row) => row[Tx.Columns.TX]);
  }).pipe(
    sqlErrorToDatabaseError(
      tableName,
      "Failed to retrieve the given pending transactions",
    ),
  );

/** The bytes of the pending row `txId` of `tableName`; fails if there is none. */
export const retrievePendingValue = (tableName: PendingTable, txId: Buffer) =>
  retrievePendingValues(tableName, [txId]).pipe(
    Effect.flatMap((values) =>
      values.length === 0
        ? Effect.fail(
            new DatabaseError({
              table: tableName,
              message: "Failed to retrieve the given transaction",
              cause: `No pending value found for tx_id ${txId.toString("hex")}`,
            }),
          )
        : Effect.succeed(values[0]!),
    ),
  );

/** The number of pending rows of `tableName`. */
export const countPending = (
  tableName: PendingTable,
): Effect.Effect<bigint, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ count: string }>`
      SELECT COUNT(*) AS count FROM ${sql(tableName)}
      WHERE ${sql(INCLUDED_BY)} IS NULL`;
    return BigInt(rows[0]!.count);
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to count the pending rows"),
  );

/** Mark the members of this landed block, retaining pending bytes for rollback. */
export const markIncluded = (
  headerHash: string,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const header = headerBuffer(headerHash);
    for (const table of PENDING_TABLES)
      yield* sql`UPDATE ${sql(table)} p SET included_by = ${header}
        FROM node_landed_transactions b
        WHERE b.header_hash = ${header} AND p.tx_id = b.tx_id AND p.included_by IS DISTINCT FROM ${header}`;
  }).pipe(
    sqlErrorToDatabaseError(
      "mempool",
      "Failed to mark the transactions a block includes",
    ),
  );

/** The admission of a transaction an earlier block already included can
 * arrive after its landing. Take those transactions out of pending replay
 * and tell the rebuild to repair the keys their admission wrote. */
export const markLateArrivals = (prefix: readonly string[]) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const headers = byteaArray(sql, prefix.map(headerBuffer));
    const ids: Buffer[] = [];
    for (const table of PENDING_TABLES) {
      const updated = yield* sql<{ tx_id: Buffer }>`
        WITH late AS (
          SELECT p.tx_id, last.header_hash FROM ${sql(table)} p
          CROSS JOIN LATERAL (
            SELECT header_hash FROM node_landed_transactions b
            WHERE b.tx_id = p.tx_id AND b.header_hash = ANY(${headers}::bytea[])
            ORDER BY array_position(${headers}::bytea[], header_hash) DESC LIMIT 1
          ) last WHERE p.included_by IS NULL
        )
        UPDATE ${sql(table)} p SET included_by = late.header_hash
        FROM late WHERE p.tx_id = late.tx_id RETURNING p.tx_id`;
      for (const row of updated) ids.push(row.tx_id);
    }
    return ids;
  }).pipe(
    sqlErrorToDatabaseError("mempool", "Failed to settle late admissions"),
  );

/** Clears the marks the blocks `headerHashes` set: their rows are pending again. */
export const clearMarks = (
  headerHashes: readonly (string | Buffer)[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (headerHashes.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    const headers = pg.array(bytea(headerHashes.map(headerBuffer)));
    for (const table of PENDING_TABLES)
      yield* sql`UPDATE ${sql(table)} SET ${sql(INCLUDED_BY)} = NULL
        WHERE ${sql(INCLUDED_BY)} = ANY(${headers}::bytea[])`;
  }).pipe(
    sqlErrorToDatabaseError(
      "mempool",
      "Failed to clear the marks of blocks that left the landed chain",
    ),
  );

/** Releases the rows marked by a final fold. */
export const deleteIncluded = (
  headerHash: string | Buffer,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const header = headerBuffer(headerHash);
    for (const table of PENDING_TABLES)
      yield* sql`DELETE FROM ${sql(table)} WHERE ${sql(INCLUDED_BY)} = ${header}`;
  }).pipe(
    sqlErrorToDatabaseError(
      "mempool",
      "Failed to delete the transactions a folded block included",
    ),
  );

/** Every header hash (hex) that marks a row of either pending table. */
export const markingHeaders: Effect.Effect<
  readonly string[],
  DatabaseError,
  Database
> = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  // Seek past each header's transactions using the inclusion index.
  // PostgreSQL 17 rescans rows if the walk runs over the union.
  const marks = (table: PendingTable) => sql`
    (WITH RECURSIVE headers AS (
        (SELECT included_by FROM ${sql(table)}
         WHERE included_by IS NOT NULL ORDER BY included_by LIMIT 1)
        UNION ALL
        SELECT n.included_by FROM headers h
        CROSS JOIN LATERAL (
          SELECT included_by FROM ${sql(table)}
          WHERE included_by > h.included_by
          ORDER BY included_by LIMIT 1
        ) n
      )
      SELECT included_by FROM headers)`;
  const [first, second] = PENDING_TABLES;
  const rows = yield* sql<{ included_by: Buffer }>`
    ${marks(first)} UNION ${marks(second)}`;
  return rows.map((row) => Buffer.from(row.included_by).toString("hex"));
}).pipe(
  sqlErrorToDatabaseError("mempool", "Failed to read the inclusion marks"),
);
