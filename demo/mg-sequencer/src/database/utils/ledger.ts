import { readCborArrayHeader, readCborBytes } from "@al-ft/midgard-core/codec";
import { SqlClient } from "@effect/sql";
import { Address } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { Database } from "../../services/database.js";
import {
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./common.js";
import { byteaArray, insertableParts } from "./statement-size.js";

/**
 * Table adapter for ledger-style UTxO sets.
 *
 * The same shape is reused for confirmed, latest, and mempool-derived ledgers,
 * so the functions here operate on a caller-provided table name while enforcing
 * one row per outref.
 */
export enum Columns {
  TX_ID = "tx_id",
  OUTREF = "outref",
  OUTPUT = "output",
  ADDRESS = "address",
  TIMESTAMPTZ = "time_stamp_tz",
}

export type EntryNoTimeStamp = {
  [Columns.TX_ID]: Buffer; // for linking the tables
  [Columns.OUTREF]: Buffer; // for root calc and updating the ledger
  [Columns.OUTPUT]: Buffer; // for root calc and updating the ledger
  [Columns.ADDRESS]: Address; // for provider
};

export type EntryWithTimeStamp = EntryNoTimeStamp & {
  [Columns.TIMESTAMPTZ]: Date; // for provider
};

export type Entry = EntryNoTimeStamp | EntryWithTimeStamp;

export type MinimalEntry = {
  [Columns.OUTREF]: Buffer;
  [Columns.OUTPUT]: Buffer;
};

// The mempool stores these arrays in separate columns. The pending journal
// packs them into one pair. Each caller checks its own column boundaries.
export const readSpentCbor = (bytes: Buffer, offset: number) => {
  const array = readCborArrayHeader(bytes, offset, "spent_cbor");
  const spent: Buffer[] = [];
  let at = array.nextOffset;
  for (let i = 0; i < array.length; i++) {
    const item = readCborBytes(bytes, at);
    spent.push(item.value);
    at = item.nextOffset;
  }
  return { spent, nextOffset: at };
};

export const readProducedCbor = (bytes: Buffer, offset: number) => {
  const array = readCborArrayHeader(bytes, offset, "produced_cbor");
  const produced: MinimalEntry[] = [];
  let at = array.nextOffset;
  for (let i = 0; i < array.length; i++) {
    const pair = readCborArrayHeader(bytes, at, "produced_cbor item");
    if (pair.length !== 2) throw new Error("Expected [outref, output]");
    const outref = readCborBytes(bytes, pair.nextOffset);
    const output = readCborBytes(bytes, outref.nextOffset);
    produced.push({
      [Columns.OUTREF]: outref.value,
      [Columns.OUTPUT]: output.value,
    });
    at = output.nextOffset;
  }
  return { produced, nextOffset: at };
};

/**
 * Inserts one ledger entry, ignoring duplicates keyed by outref.
 */
export const insertEntry = (
  tableName: string,
  entry: Entry,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to insert Ledger UTxO`);
    const sql = yield* SqlClient.SqlClient;
    yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert(entry)}
      ON CONFLICT (${sql(Columns.OUTREF)}) DO NOTHING`;
  }).pipe(
    Effect.withLogSpan(`insertEntry ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "insertEntry", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to insert the given UTxO"),
  );

/**
 * Bulk-inserts ledger entries and skips rows that already exist.
 */
export const insertEntries = (
  tableName: string,
  entries: Entry[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to insert Ledger UTxOs`);
    const sql = yield* SqlClient.SqlClient;
    if (entries.length <= 0) {
      yield* Effect.logDebug("No entries provided, skipping insertion.");
      return;
    }
    for (const part of insertableParts(entries))
      yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert(part)}
      ON CONFLICT (${sql(Columns.OUTREF)}) DO NOTHING`;
  }).pipe(
    Effect.withLogSpan(`insertEntries ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "insertEntries", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to insert given UTxOs"),
  );

/**
 * Returns every ledger entry currently stored in the table.
 */
export const retrieveAllEntries = (
  tableName: string,
): Effect.Effect<readonly EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to retrieveEntries`);
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<EntryWithTimeStamp>`SELECT * FROM ${sql(tableName)}`;
  }).pipe(
    Effect.withLogSpan(`retrieveEntries ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveEntries", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to retrieve the whole ledger"),
  );

/**
 * Looks up all ledger entries controlled by a specific Cardano address.
 */
export const retrieveEntriesWithAddress = (
  tableName: string,
  address: Address,
): Effect.Effect<readonly EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to retrieve Ledger UTxOs`);
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<EntryWithTimeStamp>`SELECT * FROM ${sql(
      tableName,
    )} WHERE ${sql(Columns.ADDRESS)} = ${address}`;
  }).pipe(
    Effect.withLogSpan(`retrieveEntriesWithAddress ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveEntriesWithAddress", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      `Failed to retrieve UTxOs of address: ${address}`,
    ),
  );

/**
 * Looks up ledger entries identified by their raw TxOutRef CBOR bytes.
 */
export const retrieveEntriesByOutRefs = (
  tableName: string,
  outrefs: readonly Buffer[],
): Effect.Effect<readonly EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(
      `${tableName} db: attempt to retrieve Ledger UTxOs by outref`,
    );
    if (outrefs.length === 0) {
      return [];
    }
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<EntryWithTimeStamp>`SELECT * FROM ${sql(
      tableName,
    )} WHERE ${sql(Columns.OUTREF)} = ANY(${byteaArray(sql, outrefs)}::bytea[])`;
  }).pipe(
    Effect.withLogSpan(`retrieveEntriesByOutRefs ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveEntriesByOutRefs", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to retrieve UTxOs for the given outrefs",
    ),
  );

/**
 * Deletes the rows identified by the provided outrefs.
 */
export const delEntries = (
  tableName: string,
  outrefs: Buffer[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* sql`DELETE FROM ${sql(tableName)} WHERE ${sql(
      Columns.OUTREF,
    )} = ANY(${byteaArray(sql, outrefs)}::bytea[])`;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to delete given UTxOs"));
