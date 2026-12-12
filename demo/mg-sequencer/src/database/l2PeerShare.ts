/**
 * Reads behind sharing pending L2 transactions with the other operators.
 * Pending means accepted and not yet marked included by a landed block.
 */
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { INCLUDED_BY, PENDING_TABLES } from "./mempoolInclusions.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";
import * as Tx from "./utils/tx.js";

export type PendingTx = {
  readonly acceptSeq: bigint;
  readonly txId: Buffer;
  readonly tx: Buffer;
};

/**
 * Pending mempool txs this node accepted from its own users, after accept
 * sequence `afterSeq`, in accept order. A child always follows its parent,
 * because a native child validated first would have been rejected.
 */
export const nativePendingAfter = (
  afterSeq: bigint,
  limit: number,
): Effect.Effect<readonly PendingTx[], DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ seq: string; tx_id: Buffer; tx: Buffer }>`
      SELECT accept_seq AS seq, ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TX)}
      FROM mempool
      WHERE submit_source = 'native'
        AND accept_seq > ${afterSeq.toString()}::bigint
        AND ${sql(INCLUDED_BY)} IS NULL
      ORDER BY accept_seq ASC
      LIMIT ${Math.max(1, Math.floor(limit))}`;
    return rows.map((row) => ({
      acceptSeq: BigInt(row.seq),
      txId: row.tx_id,
      tx: row.tx,
    }));
  }).pipe(sqlErrorToDatabaseError("mempool", "Failed to read native txs"));

/**
 * Whether either pending table holds a pending row. Both are pruned once a
 * block's fold is final: an idle node's L1 advance costs this one bounded
 * read.
 */
export const hasPending: Effect.Effect<boolean, DatabaseError, Database> =
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [first, second] = PENDING_TABLES;
    const [row] = yield* sql<{ pending: boolean }>`
      SELECT EXISTS (
          SELECT 1 FROM ${sql(first)} WHERE ${sql(INCLUDED_BY)} IS NULL
        ) OR EXISTS (
          SELECT 1 FROM ${sql(second)} WHERE ${sql(INCLUDED_BY)} IS NULL
        ) AS pending`;
    return row?.pending === true;
  }).pipe(sqlErrorToDatabaseError("mempool", "Failed to read pending"));

/**
 * The accept sequence of the newest pending mempool row, else `null`. The
 * node accepts in one transaction at a time, in sequence order, so no row at
 * or below the mark appears later: a catch-up that offers every pending id
 * read after the mark covers it.
 */
export const catchUpMark: Effect.Effect<
  bigint | null,
  DatabaseError,
  Database
> = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const [row] = yield* sql<{ seq: string | null }>`
    SELECT MAX(accept_seq) AS seq FROM mempool
    WHERE ${sql(INCLUDED_BY)} IS NULL`;
  return row?.seq == null ? null : BigInt(row.seq);
}).pipe(sqlErrorToDatabaseError("mempool", "Failed to read the mark"));

/** Every pending tx id of either pending table, oldest first. */
export const pendingIds: Effect.Effect<
  readonly Buffer[],
  DatabaseError,
  Database
> = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const [first, second] = PENDING_TABLES;
  const rows = yield* sql<{ tx_id: Buffer }>`
    SELECT pending.tx_id FROM (
      SELECT ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TIMESTAMPTZ)}, accept_seq
      FROM ${sql(first)} WHERE ${sql(INCLUDED_BY)} IS NULL
      UNION ALL
      SELECT ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TIMESTAMPTZ)}, accept_seq
      FROM ${sql(second)} WHERE ${sql(INCLUDED_BY)} IS NULL
    ) AS pending
    ORDER BY pending.${sql(Tx.Columns.TIMESTAMPTZ)} ASC,
      pending.accept_seq ASC, pending.tx_id ASC`;
  return rows.map((row) => row.tx_id);
}).pipe(sqlErrorToDatabaseError("mempool", "Failed to read pending ids"));

/** The bytes of the still-pending txs among `txIds`, by hex id. */
export const pendingBytes = (
  txIds: readonly Buffer[],
): Effect.Effect<ReadonlyMap<string, Buffer>, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (txIds.length === 0) return new Map();
    const sql = yield* SqlClient.SqlClient;
    const [first, second] = PENDING_TABLES;
    const rows = yield* sql<{ tx_id: Buffer; tx: Buffer }>`
      SELECT ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TX)} FROM ${sql(first)}
      WHERE ${sql(Tx.Columns.TX_ID)} = ANY(${byteaArray(sql, [...txIds])}::bytea[]) AND ${sql(INCLUDED_BY)} IS NULL
      UNION ALL
      SELECT ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TX)} FROM ${sql(second)}
      WHERE ${sql(Tx.Columns.TX_ID)} = ANY(${byteaArray(sql, [...txIds])}::bytea[]) AND ${sql(INCLUDED_BY)} IS NULL`;
    return new Map(rows.map((row) => [row.tx_id.toString("hex"), row.tx]));
  }).pipe(sqlErrorToDatabaseError("mempool", "Failed to read pending bytes"));

type NonPendingOffer = { readonly tx_id: Buffer; readonly judged: boolean };

/**
 * Offered ids with no pending row, in offer order. Included and rejected
 * transactions still suppress a resend. A fully pending page returns no rows.
 */
export const nonPendingOffers = (
  txIds: readonly Buffer[],
): Effect.Effect<readonly NonPendingOffer[], DatabaseError, Database> =>
  Effect.gen(function* () {
    if (txIds.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const [first, second] = PENDING_TABLES;
    return yield* sql<NonPendingOffer>`
      SELECT offered.tx_id,
        (m.tx_id IS NOT NULL OR p.tx_id IS NOT NULL OR
          EXISTS (SELECT 1 FROM tx_rejections t WHERE t.tx_id = offered.tx_id)
        ) AS judged
      FROM unnest(${byteaArray(sql, txIds)}::bytea[])
        WITH ORDINALITY AS offered(tx_id, ordinal)
      LEFT JOIN ${sql(first)} m ON m.tx_id = offered.tx_id
      LEFT JOIN ${sql(second)} p ON p.tx_id = offered.tx_id
      WHERE (m.tx_id IS NULL OR m.${sql(INCLUDED_BY)} IS NOT NULL)
        AND (p.tx_id IS NULL OR p.${sql(INCLUDED_BY)} IS NOT NULL)
      ORDER BY offered.ordinal`;
  }).pipe(sqlErrorToDatabaseError("mempool", "Failed to read peer inventory"));
