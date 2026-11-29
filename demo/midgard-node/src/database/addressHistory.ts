import { SqlClient } from "@effect/sql";
import { Address } from "@lucid-evolution/lucid";
import { Duration, Effect, Metric } from "effect";

import { Database } from "../services/database.js";
import * as ImmutableDB from "./immutable.js";
import * as MempoolDB from "./mempool.js";
import * as ProcessedMempoolDB from "./processedMempool.js";
import {
  clearTable,
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";
import * as Ledger from "./utils/ledger.js";
import { insertableParts } from "./utils/statement-size.js";
import * as Tx from "./utils/tx.js";

const tableName = "address_history";

enum Columns {
  CREATED_AT = "created_at",
}

export type Entry = {
  [Ledger.Columns.TX_ID]: Buffer;
  [Ledger.Columns.ADDRESS]: Address;
};

export const addressHistoryInsertSqlDurationTimer = Metric.timer(
  "address_history_insert_sql_duration",
  "Duration of the address-history insert SQL statement",
);

export const insertEntries = (
  entries: Entry[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (entries.length <= 0) {
      return;
    }
    const sql = yield* SqlClient.SqlClient;
    const sqlStartedAt = performance.now();
    for (const part of insertableParts(entries))
      yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert(part)}
      ON CONFLICT (${sql(Ledger.Columns.TX_ID)}, ${sql(Ledger.Columns.ADDRESS)}) DO NOTHING`;
    yield* addressHistoryInsertSqlDurationTimer(
      Effect.succeed(Duration.millis(performance.now() - sqlStartedAt)),
    );
  }).pipe(
    Effect.withLogSpan(`entries ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "insert entries", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to insert given entries"),
  );

export const delTxHash = (
  tx_hash: Buffer,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* Effect.logDebug(
      `${tableName} db: attempt to delete all entries with tx_hash`,
    );
    const result = yield* sql`DELETE FROM ${sql(tableName)} WHERE ${sql(
      Ledger.Columns.TX_ID,
    )} = ${tx_hash}`;
    yield* Effect.logDebug(`${tableName} db: deleted ${result.length} rows`);
  }).pipe(
    Effect.withLogSpan(`delTxHash table ${tableName}`),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to delete entries with the given tx hash",
    ),
  );

/**
 * Retrieves all cbors from MempoolDB and ImmutableDB which mention provided
 * address.
 *
 * Works by performing an inner join with tables [tx_id | address] and
 * [tx_id | tx], getting [address | tx] as a result.
 */
export const retrieve = (
  address: Address,
): Effect.Effect<readonly Buffer[], DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* Effect.logInfo(
      `${tableName} db: attempt to retrieve value with address ${address}`,
    );

    const result = yield* sql<Pick<Tx.Entry, Tx.Columns.TX>>`SELECT ${sql(
      Tx.Columns.TX,
    )} FROM (
      SELECT ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TX)}
      FROM ${sql(MempoolDB.tableName)}
      UNION
      SELECT ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TX)}
      FROM ${sql(ImmutableDB.tableName)}
    ) AS tx_union
    INNER JOIN ${sql(
      tableName,
    )} ON tx_union.${sql(Tx.Columns.TX_ID)} = ${sql(tableName)}.${sql(Ledger.Columns.TX_ID)}
    WHERE ${sql(Ledger.Columns.ADDRESS)} = ${address};`;

    return result.map((r) => r[Tx.Columns.TX]);
  }).pipe(
    Effect.withLogSpan(`retrieve value ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieving value error", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to retrieve entries of the given address",
    ),
  );

/**
 * Deletes address-history entries created before `cutoff`, except those of a
 * transaction still in the mempool or the processed mempool: that transaction
 * is not yet in a block, and its entries are how it is found by address.
 * Returns the number removed.
 */
export const pruneOlderThan = (
  cutoff: Date,
): Effect.Effect<number, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const deleted = yield* sql`DELETE FROM ${sql(tableName)}
      WHERE ${sql(Columns.CREATED_AT)} < ${cutoff}
        AND NOT EXISTS (
          SELECT 1 FROM ${sql(MempoolDB.tableName)} AS pending
          WHERE pending.${sql(Tx.Columns.TX_ID)} =
            ${sql(tableName)}.${sql(Ledger.Columns.TX_ID)})
        AND NOT EXISTS (
          SELECT 1 FROM ${sql(ProcessedMempoolDB.tableName)} AS processed
          WHERE processed.${sql(Tx.Columns.TX_ID)} =
            ${sql(tableName)}.${sql(Ledger.Columns.TX_ID)})
      RETURNING ${sql(Ledger.Columns.TX_ID)}`;
    return deleted.length;
  }).pipe(
    Effect.withLogSpan(`pruneOlderThan ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to prune address history"),
  );

export const clear = clearTable(tableName);
