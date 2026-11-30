import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../../services/database.js";
import {
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./common.js";

/**
 * Table adapter for time-indexed user events such as deposits and withdrawals.
 *
 * Event ids stay unique, while the inclusion timestamp lets callers query the
 * exact event slice relevant to a block or settlement window.
 */
export enum Columns {
  ID = "event_id",
  INFO = "event_info",
  INCLUSION_TIME = "inclusion_time",
}

export type Entry = {
  [Columns.ID]: Buffer;
  [Columns.INFO]: Buffer;
  [Columns.INCLUSION_TIME]: Date;
};

/**
 * Inserts one user event and ignores duplicate event ids.
 */
export const insertEntry = (
  tableName: string,
  entry: Entry,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to insert UTxO`);
    const sql = yield* SqlClient.SqlClient;
    yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert(entry)}
      ON CONFLICT (${sql(Columns.ID)}) DO NOTHING`;
  }).pipe(
    Effect.withLogSpan(`insertEntry ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "insertEntry", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to insert the given UTxO"),
  );

/**
 * Bulk-inserts user events, returning early when the batch is empty.
 */
export const insertEntries = (
  tableName: string,
  entries: Entry[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to insert UTxOs`);
    const sql = yield* SqlClient.SqlClient;
    if (entries.length <= 0) {
      yield* Effect.logDebug("No entries provided, skipping insertion.");
      return;
    }
    yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert(entries)}
      ON CONFLICT (${sql(Columns.ID)}) DO NOTHING`;
  }).pipe(
    Effect.withLogSpan(`insertEntries ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "insertEntries", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to insert given UTxOs"),
  );

/**
 * Returns every event with `startTime < inclusion_time <= endTime`.
 *
 * The half-open interval matches the usual block-window handling in the node
 * so adjacent windows do not double-count a boundary event.
 */
export const retrieveTimeBoundEntries = (
  tableName: string,
  startTime: Date,
  endTime: Date,
): Effect.Effect<readonly Entry[], DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(
      `${tableName} db: attempt to retrieveTimeBoundEntries`,
    );
    const sql = yield* SqlClient.SqlClient;
    const result = yield* sql<Entry>`SELECT * FROM ${sql(
      tableName,
    )} WHERE ${startTime} < ${sql(Columns.INCLUSION_TIME)} AND ${sql(Columns.INCLUSION_TIME)} <= ${endTime}`;
    return result;
  }).pipe(
    Effect.withLogSpan(`retrieveTimeBoundEntries ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveTimeBoundEntries", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to retrieve all UTxOs"),
  );

/**
 * Returns the entire user-event table without applying any time filtering.
 */
export const retrieveAllEntries = (
  tableName: string,
): Effect.Effect<readonly Entry[], DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to retrieveEntries`);
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<Entry>`SELECT * FROM ${sql(tableName)}`;
  }).pipe(
    Effect.withLogSpan(`retrieveEntries ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveEntries", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to retrieve all UTxOs"),
  );

/**
 * Deletes the user events identified by the given event ids.
 */
export const delEntries = (
  tableName: string,
  ids: Buffer[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* sql`DELETE FROM ${sql(tableName)} WHERE ${sql(
      Columns.ID,
    )} IN ${sql.in(ids)}`;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to delete given UTxOs"));

/**
 * Counts due deposits, forced transactions, and withdrawals eligible for block
 * commitment up to `effectiveEndTime` in a single SQL query without fetching
 * event CBOR payloads.
 */
export const countPendingUserEventsUpTo = (
  effectiveEndTime: Date,
): Effect.Effect<number, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [row] = yield* sql<{ readonly total: string }>`SELECT (
      (SELECT COUNT(*) FROM deposits_utxos
        WHERE status IN ('awaiting', 'projected')
          AND projected_header_hash IS NULL
          AND inclusion_time <= ${effectiveEndTime})
      + (SELECT COUNT(*) FROM forced_transaction_utxos
        WHERE status = 'awaiting'
          AND projected_header_hash IS NULL
          AND inclusion_time <= ${effectiveEndTime})
      + (SELECT COUNT(*) FROM withdrawal_utxos
        WHERE status IN ('awaiting', 'projected')
          AND projected_header_hash IS NULL
          AND inclusion_time <= ${effectiveEndTime})
    )::text AS total`;
    return Number(row?.total ?? "0");
  }).pipe(
    sqlErrorToDatabaseError(
      "deposits_utxos",
      "Failed to count pending user events up to cutoff",
    ),
  );
