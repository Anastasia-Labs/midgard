import { SqlClient, SqlError } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import {
  clearTable,
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";
import { byteaArray, insertableParts } from "./utils/statement-size.js";

export const tableName = "blocks";

export enum Columns {
  HEIGHT = "height",
  HEADER_HASH = "header_hash",
  TX_ID = "tx_id",
  TIMESTAMPTZ = "time_stamp_tz",
}

type EntryNoHeightAndTS = {
  [Columns.HEADER_HASH]: Buffer;
  [Columns.TX_ID]: Buffer;
};

type Entry = EntryNoHeightAndTS & {
  [Columns.HEIGHT]: number;
  [Columns.TIMESTAMPTZ]: Date;
};

const assertNoConflictingHeaderHashes = (
  headerHash: Buffer,
  txHashes: readonly Buffer[],
): Effect.Effect<void, SqlError.SqlError, SqlClient.SqlClient> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;

    const existingRows = yield* sql<
      Pick<Entry, Columns.TX_ID | Columns.HEADER_HASH>
    >`SELECT ${sql(Columns.TX_ID)}, ${sql(Columns.HEADER_HASH)} FROM ${sql(
      tableName,
    )} WHERE ${sql(Columns.TX_ID)} = ANY(${byteaArray(sql, txHashes)}::bytea[])`;

    for (const row of existingRows) {
      if (!row[Columns.HEADER_HASH].equals(headerHash)) {
        yield* Effect.fail(
          new SqlError.SqlError({
            cause: `${tableName} integrity violation: tx_id=${row[Columns.TX_ID].toString("hex")} is already linked to header=${row[Columns.HEADER_HASH].toString("hex")}`,
          }),
        );
      }
    }
  });

export const insert = (
  headerHash: Buffer,
  txHashes: Buffer[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    if (txHashes.length <= 0) {
      yield* Effect.logDebug("No txHashes provided, skipping block insertion.");
      return;
    }
    yield* assertNoConflictingHeaderHashes(headerHash, txHashes);

    const rowsToInsert: EntryNoHeightAndTS[] = txHashes.map((txHash) => ({
      [Columns.HEADER_HASH]: headerHash,
      [Columns.TX_ID]: txHash,
    }));
    for (const part of insertableParts(rowsToInsert))
      yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert(part)}
      ON CONFLICT (${sql(Columns.TX_ID)}) DO NOTHING`;
  }).pipe(
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "inserting error", e),
    ),
    Effect.withLogSpan(`insert ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to insert the given block"),
  );

export const retrieveTxHashesByHeaderHash = (
  headerHash: Buffer,
): Effect.Effect<readonly Buffer[], DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(
      `${tableName} db: attempt retrieve txHashes for block ${headerHash.toString("hex")}`,
    );
    const sql = yield* SqlClient.SqlClient;

    const result = yield* sql<
      Pick<Entry, Columns.TX_ID>
    >`SELECT ${sql(Columns.TX_ID)} FROM ${sql(
      tableName,
    )} WHERE ${sql(Columns.HEADER_HASH)} = ${headerHash}`;

    yield* Effect.logDebug(
      `${tableName} db: retrieved ${result.length} txHashes for block ${headerHash.toString("hex")}`,
    );
    return result.map((row) => row[Columns.TX_ID]);
  }).pipe(
    Effect.withLogSpan(`retrieveTxHashesByHeaderHash ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieving txHashes error", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to retrieve transactions of the given block",
    ),
  );

export const clearBlock = (
  headerHash: Buffer,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(
      `${tableName} db: attempt clear block ${headerHash.toString("hex")}`,
    );
    const sql = yield* SqlClient.SqlClient;
    yield* sql`DELETE FROM ${sql(
      tableName,
    )} WHERE ${sql(Columns.HEADER_HASH)} = ${headerHash}`;
  }).pipe(
    Effect.withLogSpan(`clearBlock ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "clearing block error", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to delete transactions of the given block",
    ),
  );

export const retrieve: Effect.Effect<
  readonly Entry[],
  DatabaseError,
  Database
> = Effect.gen(function* () {
  yield* Effect.logInfo(`${tableName} db: attempt to retrieve blocks`);
  const sql = yield* SqlClient.SqlClient;
  const result = yield* sql<Entry>`SELECT * FROM ${sql(tableName)}`;
  yield* Effect.logDebug(`${tableName} db: retrieved ${result.length} rows.`);
  return result;
}).pipe(
  Effect.withLogSpan(`retrieve ${tableName}`),
  Effect.tapErrorTag("SqlError", (e) =>
    logDatabaseError(tableName, "retrieving error", e),
  ),
  sqlErrorToDatabaseError(
    tableName,
    "Failed to retrieve transactions of all the blocks",
  ),
);

export const clear: Effect.Effect<void, DatabaseError, Database> =
  clearTable(tableName);
