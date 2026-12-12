import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../../services/database.js";
import {
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./common.js";
import { byteaArray } from "./statement-size.js";

/**
 * Table adapter for transaction-by-id storage.
 *
 * Unlike ledger tables, these rows are keyed by transaction id and store the
 * serialized transaction bytes so later pipeline stages can replay, inspect, or
 * prune them deterministically.
 */
export enum Columns {
  TX_ID = "tx_id",
  TX = "tx",
  TIMESTAMPTZ = "time_stamp_tz",
}

export type EntryNoTimeStamp = {
  [Columns.TX_ID]: Buffer;
  [Columns.TX]: Buffer;
};

export type EntryWithTimeStamp = EntryNoTimeStamp & {
  [Columns.TIMESTAMPTZ]: Date;
};

export type Entry = EntryNoTimeStamp | EntryWithTimeStamp;

/**
 * Deletes multiple transactions by id and logs how many rows were actually
 * removed.
 */
export const delMultiple = (
  tableName: string,
  tx_ids: Buffer[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* Effect.logDebug(
      `${tableName} db: attempt to delete multiply entries`,
    );
    const result = yield* sql`DELETE FROM ${sql(tableName)} WHERE ${sql(
      Columns.TX_ID,
    )} = ANY(${byteaArray(sql, tx_ids)}::bytea[]) RETURNING ${sql(Columns.TX_ID)}`;
    yield* Effect.logDebug(`${tableName} db: deleted ${result.length} rows`);
  }).pipe(
    Effect.withLogSpan(`delMultiple table ${tableName}`),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to remove the given transactions",
    ),
  );

/**
 * Returns the full transaction table ordered deterministically oldest-first.
 */
export const retrieveAllEntries = (
  tableName: string,
): Effect.Effect<readonly EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(
      `${tableName} db: attempt to retrieve all tx entries`,
    );
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<EntryWithTimeStamp>`SELECT *
      FROM ${sql(tableName)}
      ORDER BY ${sql(Columns.TIMESTAMPTZ)} ASC, ${sql(Columns.TX_ID)} ASC`;
  }).pipe(
    Effect.withLogSpan(`retrieve ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieve", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to retrieve the whole table"),
  );
