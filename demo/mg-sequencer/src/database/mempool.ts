import { SqlClient } from "@effect/sql";
import type { Fragment } from "@effect/sql/Statement";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { ProcessedTx } from "../utils.js";
import * as MempoolInclusionsDB from "./mempoolInclusions.js";
import * as MempoolTxDeltasDB from "./mempoolTxDeltas.js";
import {
  clearTable,
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";
import * as Ledger from "./utils/ledger.js";
import * as Tx from "./utils/tx.js";

export const tableName = "mempool";

export const compactLedgerEffects = (
  processedTxs: readonly ProcessedTx[],
): {
  readonly produced: readonly Ledger.Entry[];
  readonly spent: readonly Buffer[];
} => {
  // Index spends once. A matching output was spent inside this batch and
  // belongs in its per-tx delta only. Keep external spends in encounter order.
  const spends = new Map<string, Buffer | null>();
  for (const tx of processedTxs)
    for (const input of tx.spent) spends.set(input.toString("hex"), input);
  const produced: Ledger.Entry[] = [];
  for (const tx of processedTxs) {
    for (const output of tx.produced) {
      const ref = output[Ledger.Columns.OUTREF].toString("hex");
      if (spends.has(ref)) spends.set(ref, null);
      else produced.push(output);
    }
  }
  const spent: Buffer[] = [];
  for (const input of spends.values()) if (input !== null) spent.push(input);
  return { produced, spent };
};

/**
 * Retrieves pending mempool transaction CBOR by transaction hash (a row a
 * block's inclusion mark holds is not pending).
 */
export const retrieveTxCborByHash = (txHash: Buffer) =>
  MempoolInclusionsDB.retrievePendingValue(tableName, txHash);

/**
 * Retrieves pending mempool transaction CBOR blobs for a batch of hashes.
 */
export const retrieveTxCborsByHashes = (
  txHashes: Buffer[] | readonly Buffer[],
) => MempoolInclusionsDB.retrievePendingValues(tableName, txHashes);

export type MempoolCursor = {
  /** PostgreSQL's full timestamp. A JS Date loses sub-millisecond order. */
  readonly timeStampTz: string;
  /** The row's `accept_seq`, as decimal text. */
  readonly acceptSeq: string;
  readonly txId: Buffer;
};

export type MempoolPage = {
  readonly entries: readonly Tx.EntryWithTimeStamp[];
  readonly nextCursor: MempoolCursor | null;
};

// Refused submissions now leave their admissions in place. Rows deferred
// by an earlier worker still participate in the same ordered queue, including
// after rollback. A re-admission in mempool owns its ID.
// Limit each side before merging. With only an outer LIMIT PostgreSQL
// sorts the full backlog even to fetch the next few hundred admissions.
const pendingAdmissions = (
  sql: SqlClient.SqlClient,
  window = sql``,
  filter = sql``,
) => sql`(
  (SELECT tx_id, tx, time_stamp_tz, accept_seq FROM mempool
   WHERE included_by IS NULL ${filter} ${window})
  UNION ALL
  (SELECT tx_id, tx, time_stamp_tz, accept_seq FROM processed_mempool p
   WHERE included_by IS NULL AND NOT EXISTS (
     SELECT 1 FROM mempool m WHERE m.tx_id = p.tx_id AND m.included_by IS NULL
   ) ${filter} ${window})
  ${window}
)`;

/** The producer, soft feed and peer repair all walk one parent-first order.
 * Bind the cursor as text so the driver never rounds it to a JS Date. */
export const readPendingPage = <Row extends { tx_id: Buffer }>(
  sql: SqlClient.SqlClient,
  select: (page: Fragment) => Fragment,
  limit: number,
  after?: MempoolCursor,
  filter = sql``,
) =>
  Effect.gen(function* () {
    const pageSize = Math.max(1, Math.floor(limit));
    const order = sql`ORDER BY time_stamp_tz, accept_seq, tx_id`;
    const page = pendingAdmissions(
      sql,
      sql`${order} LIMIT ${pageSize}`,
      after === undefined
        ? filter
        : sql`${filter} AND (time_stamp_tz, accept_seq, tx_id) >
          (${after.timeStampTz}::text::timestamptz, ${after.acceptSeq}::bigint, ${after.txId}::bytea)`,
    );
    const rows = yield* sql<Row & { stamp: string; accept_seq: string }>`
      ${select(page)} ${order}`;
    const last = rows.at(-1);
    // A live feed can resume even after a short page as more rows arrive.
    const lastCursor =
      last !== undefined
        ? {
            timeStampTz: last.stamp,
            acceptSeq: String(last.accept_seq),
            txId: last.tx_id,
          }
        : undefined;
    return {
      rows,
      lastCursor,
      nextCursor: rows.length === pageSize ? (lastCursor ?? null) : null,
    };
  });

/**
 * A page of pending mempool rows in accept order: the time stamp (each
 * accepted batch's insert time), then `accept_seq`, then the tx id. A
 * transaction is accepted only once its parents' outputs are in the working
 * ledger, at an earlier insert time or earlier in the same batch, whose rows
 * take their `accept_seq` in validation order: so a parent comes before its
 * child, and a page, or any prefix of the pages, never holds a child without
 * its pending parent.
 */
export const retrievePage = ({
  after,
  limit,
  upTo,
}: {
  readonly after?: MempoolCursor;
  readonly limit: number;
  readonly upTo?: Date;
}): Effect.Effect<MempoolPage, DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to retrieve page`);
    const sql = yield* SqlClient.SqlClient;
    const { rows, nextCursor } = yield* readPendingPage<Tx.EntryNoTimeStamp>(
      sql,
      (page) => sql`SELECT tx_id, tx, time_stamp_tz::text AS stamp, accept_seq
          FROM ${page} pending`,
      limit,
      after,
      upTo === undefined
        ? sql``
        : sql`AND time_stamp_tz <= ${upTo}::timestamptz`,
    );
    const entries: readonly Tx.EntryWithTimeStamp[] = rows.map((row) => ({
      [Tx.Columns.TX_ID]: row[Tx.Columns.TX_ID],
      [Tx.Columns.TX]: row[Tx.Columns.TX],
      [Tx.Columns.TIMESTAMPTZ]: new Date(row.stamp),
    }));
    return { entries, nextCursor };
  }).pipe(
    Effect.withLogSpan(`retrievePage ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrievePage", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to retrieve mempool page"),
  );

/** The number of pending (unmarked) mempool rows. */
export const retrieveTxCount: Effect.Effect<bigint, DatabaseError, Database> =
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [row] = yield* sql<{
      count: string;
    }>`SELECT count(*) AS count FROM ${pendingAdmissions(sql)} pending`;
    return BigInt(row!.count);
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to count pending admissions"),
  );

/** Sample at most 4,096 pending rows on each scheduling tick. A full
 * 150k-row page would reread tens of MiB every second. Beyond the sample
 * use the indexed acceptance span and mean transaction size. Gaps and
 * size skew affect pacing only. The worker enforces exact block limits. */
export const retrievePendingSummary = (
  maxL2TxCount: number,
): Effect.Effect<
  Readonly<{ count: bigint; totalBytes: number }>,
  DatabaseError,
  Database
> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const sampleSize = Math.min(4096, maxL2TxCount);
    const [row] = yield* sql<{
      count: string;
      total_bytes: string;
      span: string | null;
    }>`
      SELECT COUNT(*) AS count, COALESCE(SUM(octet_length(tx)), 0) AS total_bytes,
        (SELECT accept_seq FROM ${pendingAdmissions(sql, sql`ORDER BY accept_seq DESC LIMIT 1`)} latest)
          - MIN(accept_seq) + 1 AS span
      FROM ${pendingAdmissions(sql, sql`ORDER BY accept_seq LIMIT ${sampleSize}`)} sample`;
    const scanned = BigInt(row!.count);
    const scannedBytes = Number(row!.total_bytes);
    const span = BigInt(row!.span ?? "0");
    if (scanned < BigInt(sampleSize) || span <= scanned)
      return { count: scanned, totalBytes: scannedBytes };
    return {
      count: span,
      totalBytes: Math.round((scannedBytes / Number(scanned)) * Number(span)),
    };
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to summarize pending rows"),
  );

export const clearTxs = (
  txHashes: Buffer[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Tx.delMultiple(tableName, txHashes);
    yield* MempoolTxDeltasDB.clearTxs(txHashes);
  });

export const clear: Effect.Effect<void, DatabaseError, Database> = Effect.gen(
  function* () {
    yield* clearTable(tableName);
    yield* MempoolTxDeltasDB.clear;
  },
);
