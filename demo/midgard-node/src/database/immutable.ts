import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import {
  clearTable,
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";
import * as Tx from "./utils/tx.js";

export const tableName = "immutable";

export const insertTx = (
  tx: Tx.Entry,
): Effect.Effect<void, DatabaseError, Database> =>
  Tx.insertEntry(tableName, tx);

export const insertTxs = (
  txs: Tx.Entry[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (txs.length <= 0) {
      yield* Effect.logDebug("No txs provided, skipping immutable insertion.");
      return;
    }
    const sql = yield* SqlClient.SqlClient;
    yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert(txs)}
      ON CONFLICT (${sql(Tx.Columns.TX_ID)})
      DO NOTHING`;
  }).pipe(
    Effect.withLogSpan(`insertTXs ${tableName}`),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to insert the given transactions",
    ),
  );

export const retrieve = Tx.retrieveAllEntries(tableName);

/**
 * Retrieves immutable transaction CBOR by transaction hash.
 */
export const retrieveTxCborByHash = (txHash: Buffer) =>
  Tx.retrieveValue(tableName, txHash);

export const retrieveTxCborsByHashes = (
  txHashes: Buffer[] | readonly Buffer[],
) => Tx.retrieveValues(tableName, txHashes);

export const retrieveTxEntriesByHashes = (
  txHashes: Buffer[] | readonly Buffer[],
): Effect.Effect<
  readonly Pick<Tx.Entry, Tx.Columns.TX_ID | Tx.Columns.TX>[],
  DatabaseError,
  Database
> =>
  Effect.gen(function* () {
    if (txHashes.length <= 0) {
      return [];
    }
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<
      Pick<Tx.Entry, Tx.Columns.TX_ID | Tx.Columns.TX>
    >`SELECT ${sql(
      Tx.Columns.TX_ID,
    )}, ${sql(Tx.Columns.TX)} FROM ${sql(tableName)} WHERE ${sql.in(
      Tx.Columns.TX_ID,
      txHashes,
    )}`;
  }).pipe(
    Effect.withLogSpan(`retrieveTxEntriesByHashes ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieving tx entries error", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to retrieve tx entries for the given hashes",
    ),
  );

export const clearTxs = (
  txHashes: Buffer[],
): Effect.Effect<void, DatabaseError, Database> =>
  Tx.delMultiple(tableName, txHashes);

export const clear = clearTable(tableName);
