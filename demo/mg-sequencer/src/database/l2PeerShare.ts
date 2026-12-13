/**
 * Reads behind sharing pending L2 transactions with the other operators.
 * Pending means accepted and not yet marked included by a landed block.
 */
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { type MempoolCursor, readPendingPage } from "./mempool.js";
import { INCLUDED_BY, PENDING_TABLES } from "./mempoolInclusions.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";
import * as Tx from "./utils/tx.js";

/**
 * Pending mempool txs this node accepted from its own users, after accept
 * sequence `afterSeq`, in accept order. A child always follows its parent,
 * because a native child validated first would have been rejected.
 */
export const nativePendingAfter = (
  afterSeq: bigint,
  limit: number,
): Effect.Effect<
  { readonly txs: readonly Buffer[]; readonly through: bigint },
  DatabaseError,
  Database
> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ seq: string; tx: Buffer }>`
      SELECT accept_seq AS seq, ${sql(Tx.Columns.TX)}
      FROM mempool
      WHERE submit_source = 'native'
        AND accept_seq > ${afterSeq.toString()}::bigint
        AND ${sql(INCLUDED_BY)} IS NULL
      ORDER BY accept_seq ASC
      LIMIT ${Math.max(1, Math.floor(limit))}`;
    const last = rows.at(-1);
    return {
      txs: rows.map((row) => row.tx),
      through: last === undefined ? afterSeq : BigInt(last.seq),
    };
  }).pipe(sqlErrorToDatabaseError("mempool", "Failed to read native txs"));

/**
 * Both tables use the same accept sequence, preserved on moves. Bound the
 * inventory before the first network request so ongoing admissions cannot
 * extend the walk. Later native arrivals go through the delta cursor.
 */
export const catchUpMark: Effect.Effect<
  bigint | null,
  DatabaseError,
  Database
> = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const [first, second] = PENDING_TABLES;
  const [row] = yield* sql<{ seq: string | null }>`
    SELECT greatest(
      (SELECT max(accept_seq) FROM ${sql(first)} WHERE included_by IS NULL),
      (SELECT max(accept_seq) FROM ${sql(second)} WHERE included_by IS NULL)
    ) AS seq`;
  return row?.seq == null ? null : BigInt(row.seq);
}).pipe(sqlErrorToDatabaseError("mempool", "Failed to read the mark"));

/** One repair page in the producer's order. Keep PostgreSQL timestamp
 * precision across pages. No transaction stays open while a peer responds. */
export const pendingIdPage = (
  through: bigint,
  limit: number,
  after?: MempoolCursor,
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [first, second] = PENDING_TABLES;
    const { rows, nextCursor } = yield* readPendingPage(
      sql,
      sql`SELECT tx_id, time_stamp_tz::text AS stamp, accept_seq FROM (
            SELECT tx_id, time_stamp_tz, accept_seq FROM ${sql(first)} WHERE included_by IS NULL
            UNION ALL
            SELECT tx_id, time_stamp_tz, accept_seq FROM ${sql(second)} WHERE included_by IS NULL
          ) pending WHERE accept_seq <= ${through.toString()}::bigint`,
      limit,
      after,
    );
    return { ids: rows.map((row) => row.tx_id), nextCursor };
  }).pipe(
    sqlErrorToDatabaseError("mempool", "Failed to read pending inventory"),
  );

/** The shift-end receipt check needs one snapshot, in any order. */
export const pendingIds = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const [first, second] = PENDING_TABLES;
  const rows = yield* sql<{ tx_id: Buffer }>`
    SELECT tx_id FROM ${sql(first)} WHERE included_by IS NULL
    UNION ALL
    SELECT tx_id FROM ${sql(second)} WHERE included_by IS NULL`;
  return rows.map((row) => row.tx_id);
}).pipe(sqlErrorToDatabaseError("mempool", "Failed to read pending ids"));

/** Still-pending bodies in local offer order, including across table moves. */
export const pendingBytes = (
  txIds: readonly Buffer[],
): Effect.Effect<readonly Buffer[], DatabaseError, Database> =>
  Effect.gen(function* () {
    if (txIds.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const [first, second] = PENDING_TABLES;
    // Bind the page once. PostgreSQL can push the filter into both tables.
    const rows = yield* sql<{ tx_id: Buffer; tx: Buffer }>`
      SELECT tx_id, tx FROM (
        SELECT tx_id, tx FROM ${sql(first)} WHERE ${sql(INCLUDED_BY)} IS NULL
        UNION ALL
        SELECT tx_id, tx FROM ${sql(second)} WHERE ${sql(INCLUDED_BY)} IS NULL
      ) AS pending
      WHERE tx_id = ANY(${byteaArray(txIds)}::bytea[])`;
    const byId = new Map<string, Buffer>();
    for (const row of rows) byId.set(row.tx_id.toString("hex"), row.tx);
    const bodies: Buffer[] = [];
    for (const id of txIds) {
      const tx = byId.get(id.toString("hex"));
      if (tx !== undefined) bodies.push(tx);
    }
    return bodies;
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
      FROM unnest(${byteaArray(txIds)}::bytea[])
        WITH ORDINALITY AS offered(tx_id, ordinal)
      LEFT JOIN ${sql(first)} m ON m.tx_id = offered.tx_id
      LEFT JOIN ${sql(second)} p ON p.tx_id = offered.tx_id
      WHERE (m.tx_id IS NULL OR m.${sql(INCLUDED_BY)} IS NOT NULL)
        AND (p.tx_id IS NULL OR p.${sql(INCLUDED_BY)} IS NOT NULL)
      ORDER BY offered.ordinal`;
  }).pipe(sqlErrorToDatabaseError("mempool", "Failed to read peer inventory"));
