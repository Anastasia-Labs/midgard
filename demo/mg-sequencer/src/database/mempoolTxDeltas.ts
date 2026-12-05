import {
  asArray,
  asBytes,
  decodeSingleCbor,
  encodeCborArrayRaw,
  encodeCborBytes,
} from "@al-ft/midgard-core/codec";
import { SqlClient } from "@effect/sql";
import { Duration, Effect, Metric } from "effect";

import { Database } from "../services/database.js";
import {
  clearTable,
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";
import * as Ledger from "./utils/ledger.js";
import { byteaArray, insertableParts } from "./utils/statement-size.js";

export const tableName = "mempool_tx_deltas";

enum Columns {
  TX_ID = "tx_id",
  SPENT_CBOR = "spent_cbor",
  PRODUCED_CBOR = "produced_cbor",
  MATERIAL = "material",
}

type Entry = {
  [Columns.TX_ID]: Buffer;
  [Columns.SPENT_CBOR]: Buffer;
  [Columns.PRODUCED_CBOR]: Buffer;
  [Columns.MATERIAL]: Buffer | null;
};

export type TxDelta = {
  readonly txId: Buffer;
  readonly spent: readonly Buffer[];
  readonly produced: readonly Ledger.MinimalEntry[];
  /** Commit material (`mpf/commit-material.ts`), held only by a transaction
   * that passed Phase A in this node process. */
  readonly material?: Buffer;
};

export const mempoolTxDeltasPreparationDurationTimer = Metric.timer(
  "mempool_tx_deltas_preparation_duration",
  "Duration of deterministic tx-delta row preparation and CBOR encoding",
);

export const mempoolTxDeltasSqlDurationTimer = Metric.timer(
  "mempool_tx_deltas_sql_duration",
  "Duration of the tx-delta upsert SQL statement",
);

const encodeSpentCbor = (spent: readonly Buffer[]): Buffer =>
  encodeCborArrayRaw(spent.map(encodeCborBytes));

const decodeSpentCbor = (bytes: Uint8Array): Buffer[] => {
  const decoded = decodeSingleCbor(bytes);
  const arr = asArray(decoded, "spent_cbor");
  return arr.map((item, index) => asBytes(item, `spent_cbor[${index}]`));
};

const encodeProducedCbor = (produced: readonly Ledger.MinimalEntry[]): Buffer =>
  encodeCborArrayRaw(
    produced
      .map((entry) => [
        encodeCborBytes(entry[Ledger.Columns.OUTREF]),
        encodeCborBytes(entry[Ledger.Columns.OUTPUT]),
      ])
      .map(encodeCborArrayRaw),
  );

const decodeProducedCbor = (
  bytes: Uint8Array,
): readonly Ledger.MinimalEntry[] => {
  const decoded = decodeSingleCbor(bytes);
  const arr = asArray(decoded, "produced_cbor");
  return arr.map((item, index) => {
    const pair = asArray(item, `produced_cbor[${index}]`);
    if (pair.length !== 2) {
      throw new Error(`produced_cbor[${index}] must be [outref, output]`);
    }
    return {
      [Ledger.Columns.OUTREF]: asBytes(pair[0], `produced_cbor[${index}][0]`),
      [Ledger.Columns.OUTPUT]: asBytes(pair[1], `produced_cbor[${index}][1]`),
    };
  });
};

const toEntry = (delta: TxDelta): Entry => ({
  [Columns.TX_ID]: Buffer.from(delta.txId),
  [Columns.SPENT_CBOR]: encodeSpentCbor(delta.spent),
  [Columns.PRODUCED_CBOR]: encodeProducedCbor(delta.produced),
  [Columns.MATERIAL]: delta.material ?? null,
});

const fromEntry = (entry: Entry): TxDelta => ({
  txId: Buffer.from(entry[Columns.TX_ID]),
  spent: decodeSpentCbor(entry[Columns.SPENT_CBOR]),
  produced: decodeProducedCbor(entry[Columns.PRODUCED_CBOR]),
  ...(entry[Columns.MATERIAL] === null
    ? {}
    : { material: entry[Columns.MATERIAL] }),
});

export const upsertMany = (
  deltas: readonly TxDelta[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (deltas.length === 0) {
      return;
    }
    const sql = yield* SqlClient.SqlClient;
    const preparationStartedAt = performance.now();
    const entries = deltas.map(toEntry);
    yield* mempoolTxDeltasPreparationDurationTimer(
      Effect.succeed(Duration.millis(performance.now() - preparationStartedAt)),
    );
    const sqlStartedAt = performance.now();
    for (const part of insertableParts(entries))
      yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert(part)}
      ON CONFLICT (${sql(Columns.TX_ID)}) DO UPDATE SET
        ${sql(Columns.SPENT_CBOR)} = EXCLUDED.${sql(Columns.SPENT_CBOR)},
        ${sql(Columns.PRODUCED_CBOR)} = EXCLUDED.${sql(Columns.PRODUCED_CBOR)},
        ${sql(Columns.MATERIAL)} = EXCLUDED.${sql(Columns.MATERIAL)}`;
    yield* mempoolTxDeltasSqlDurationTimer(
      Effect.succeed(Duration.millis(performance.now() - sqlStartedAt)),
    );
  }).pipe(
    Effect.withLogSpan(`upsertMany ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "upsertMany", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to upsert tx deltas"),
  );

const retrieve = (
  txIds: readonly Buffer[],
  material: boolean,
): Effect.Effect<ReadonlyMap<string, TxDelta>, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (txIds.length === 0) {
      return new Map();
    }
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<Entry>`SELECT ${sql(
      Columns.TX_ID,
    )}, ${sql(Columns.SPENT_CBOR)}, ${sql(Columns.PRODUCED_CBOR)}, ${
      material ? sql(Columns.MATERIAL) : sql`NULL`
    } AS ${sql(Columns.MATERIAL)}
      FROM ${sql(tableName)}
      WHERE ${sql(Columns.TX_ID)} = ANY(${byteaArray(sql, txIds)}::bytea[])`;

    const decodedRows = yield* Effect.try({
      try: () => rows.map(fromEntry),
      catch: (cause) =>
        new DatabaseError({
          message: "Failed to decode tx deltas",
          table: tableName,
          cause,
        }),
    });

    return new Map(
      decodedRows.map((decoded) => [decoded.txId.toString("hex"), decoded]),
    );
  }).pipe(
    Effect.withLogSpan(`retrieveByTxIds ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveByTxIds", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to retrieve tx deltas"),
  );

/** The stored deltas of `txIds` by transaction id hex, without their
 * material. */
export const retrieveByTxIds = (txIds: readonly Buffer[]) =>
  retrieve(txIds, false);

/** The stored deltas of `txIds` by transaction id hex, each with the
 * material it holds. */
export const retrieveWithMaterial = (txIds: readonly Buffer[]) =>
  retrieve(txIds, true);

export const clearTxs = (
  txIds: readonly Buffer[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (txIds.length === 0) {
      return;
    }
    const sql = yield* SqlClient.SqlClient;
    yield* sql`DELETE FROM ${sql(tableName)} WHERE ${sql(
      Columns.TX_ID,
    )} = ANY(${byteaArray(sql, txIds)}::bytea[])`;
  }).pipe(
    Effect.withLogSpan(`clearTxs ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "clearTxs", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to clear tx deltas"),
  );

export const deleteOrphans: Effect.Effect<number, DatabaseError, Database> =
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const deleted = yield* sql<Pick<Entry, Columns.TX_ID>>`
      DELETE FROM ${sql(tableName)} AS delta
      WHERE NOT EXISTS (
        SELECT 1
        FROM ${sql("mempool")} AS mempool_tx
        WHERE mempool_tx.${sql(Columns.TX_ID)} = delta.${sql(Columns.TX_ID)}
      )
      RETURNING delta.${sql(Columns.TX_ID)}`;
    return deleted.length;
  }).pipe(
    Effect.withLogSpan(`deleteOrphans ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to delete orphan tx deltas"),
  );

export const clear = clearTable(tableName);

/**
 * Drops every row's commit material. Material is valid only for the node
 * process that wrote it, so node start clears it before any commit reads it.
 */
export const clearMaterial: Effect.Effect<void, DatabaseError, Database> =
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* sql`UPDATE ${sql(tableName)} SET ${sql(Columns.MATERIAL)} = NULL
      WHERE ${sql(Columns.MATERIAL)} IS NOT NULL`;
  }).pipe(
    Effect.withLogSpan(`clearMaterial ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to clear tx-delta material"),
  );
