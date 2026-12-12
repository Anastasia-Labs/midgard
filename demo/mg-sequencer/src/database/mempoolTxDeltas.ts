import {
  encodeCborArrayRaw,
  encodeCborBytes,
  readCborArrayHeader,
  readCborBytes,
} from "@al-ft/midgard-core/codec";
import { SqlClient } from "@effect/sql";
import type { Fragment } from "@effect/sql/Statement";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import {
  clearTable,
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";
import * as Ledger from "./utils/ledger.js";
import { byteaArray } from "./utils/statement-size.js";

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
   * that passed Phase A and Phase B in this node process. */
  readonly material?: Buffer;
};

export const encodeSpentCbor = (spent: readonly Buffer[]): Buffer =>
  encodeCborArrayRaw(spent.map(encodeCborBytes));

const decodeSpentCbor = (bytes: Buffer): Buffer[] => {
  const array = readCborArrayHeader(bytes, 0, "spent_cbor");
  const spent: Buffer[] = [];
  let at = array.nextOffset;
  for (let i = 0; i < array.length; i++) {
    const item = readCborBytes(bytes, at);
    spent.push(item.value);
    at = item.nextOffset;
  }
  if (at !== bytes.length) throw new Error("Invalid spent_cbor length");
  return spent;
};

export const encodeProducedCbor = (
  produced: readonly Ledger.MinimalEntry[],
): Buffer =>
  encodeCborArrayRaw(
    produced.map((entry) =>
      encodeCborArrayRaw([
        encodeCborBytes(entry[Ledger.Columns.OUTREF]),
        encodeCborBytes(entry[Ledger.Columns.OUTPUT]),
      ]),
    ),
  );

const decodeProducedCbor = (bytes: Buffer): readonly Ledger.MinimalEntry[] => {
  const array = readCborArrayHeader(bytes, 0, "produced_cbor");
  const produced: Ledger.MinimalEntry[] = [];
  let at = array.nextOffset;
  for (let i = 0; i < array.length; i++) {
    const pair = readCborArrayHeader(bytes, at, "produced_cbor item");
    if (pair.length !== 2) throw new Error("Expected [outref, output]");
    const outref = readCborBytes(bytes, pair.nextOffset);
    const output = readCborBytes(bytes, outref.nextOffset);
    produced.push({
      [Ledger.Columns.OUTREF]: outref.value,
      [Ledger.Columns.OUTPUT]: output.value,
    });
    at = output.nextOffset;
  }
  if (at !== bytes.length) throw new Error("Invalid produced_cbor length");
  return produced;
};

const fromEntry = (entry: Entry): TxDelta => ({
  txId: entry[Columns.TX_ID],
  spent: decodeSpentCbor(entry[Columns.SPENT_CBOR]),
  produced: decodeProducedCbor(entry[Columns.PRODUCED_CBOR]),
  ...(entry[Columns.MATERIAL] === null
    ? {}
    : { material: entry[Columns.MATERIAL] }),
});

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

    return yield* Effect.try({
      try: () => {
        const deltas = new Map<string, TxDelta>();
        for (const row of rows) {
          const delta = fromEntry(row);
          deltas.set(delta.txId.toString("hex"), delta);
        }
        return deltas;
      },
      catch: (cause) =>
        new DatabaseError({
          message: "Failed to decode tx deltas",
          table: tableName,
          cause,
        }),
    });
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

const SWEEP_PAGE_SIZE = 50_000;

/**
 * Release deltas of included and deleted transactions. After a rollback,
 * replay can decode reopened transactions from the bytes retained until
 * the final fold.
 *
 * Walk primary-key ranges in separate statements. The last, short page
 * ends at the highest id visible to its statement.
 */
export const deleteOrphans: Effect.Effect<number, DatabaseError, Database> =
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    let after: Buffer | null = null;
    let count = 0;
    do {
      const remaining: Fragment =
        after === null ? sql`TRUE` : sql`tx_id > ${after}`;
      const [page] = yield* sql<{ next_id: Buffer | null; removed: number }>`
        WITH boundary AS (
          SELECT tx_id FROM mempool_tx_deltas WHERE ${remaining}
          ORDER BY tx_id LIMIT 1 OFFSET ${SWEEP_PAGE_SIZE - 1}
        ), deleted AS (
          DELETE FROM mempool_tx_deltas AS delta
          WHERE ${remaining} AND tx_id <= COALESCE(
            (SELECT tx_id FROM boundary),
            (SELECT tx_id FROM mempool_tx_deltas ORDER BY tx_id DESC LIMIT 1)
          )
          AND NOT EXISTS (
            SELECT 1 FROM mempool
            WHERE tx_id = delta.tx_id AND included_by IS NULL
          )
          AND NOT EXISTS (
            SELECT 1 FROM processed_mempool
            WHERE tx_id = delta.tx_id AND included_by IS NULL
          )
          RETURNING 1
        )
        SELECT (SELECT tx_id FROM boundary) AS next_id,
               COUNT(*)::int AS removed FROM deleted`;
      after = page!.next_id;
      count += page!.removed;
    } while (after !== null);
    return count;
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
