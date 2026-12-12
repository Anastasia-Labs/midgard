import { SqlClient } from "@effect/sql";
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
  const produced = processedTxs.flatMap((tx) => tx.produced);
  const producedHexes = produced.map((entry) =>
    entry[Ledger.Columns.OUTREF].toString("hex"),
  );
  const producedOutRefs = new Set(producedHexes);
  const spentByOutRef = new Map<string, Buffer>();
  for (const tx of processedTxs)
    for (const spent of tx.spent)
      spentByOutRef.set(spent.toString("hex"), spent);
  return {
    produced: produced.filter(
      (_, index) => !spentByOutRef.has(producedHexes[index]!),
    ),
    spent: [...spentByOutRef].flatMap(([hex, spent]) =>
      producedOutRefs.has(hex) ? [] : [spent],
    ),
  };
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
    const pageLimit = Math.max(1, Math.floor(limit));
    // Bind as text too. The driver rounds timestamptz parameters to a JS Date.
    const afterTime = after?.timeStampTz ?? null;
    const afterSeq = after?.acceptSeq ?? null;
    const afterTxId = after?.txId ?? null;
    const upperTime = upTo ?? null;
    const rows = yield* sql<
      Tx.EntryNoTimeStamp & { stamp: string; accept_seq: string }
    >`
      SELECT ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TX)},
        ${sql(Tx.Columns.TIMESTAMPTZ)}::text AS stamp, accept_seq
      FROM ${sql(tableName)}
      WHERE ${sql(MempoolInclusionsDB.INCLUDED_BY)} IS NULL
        AND (${upperTime}::timestamptz IS NULL
          OR ${sql(Tx.Columns.TIMESTAMPTZ)} <= ${upperTime}::timestamptz)
        AND (${afterTime}::text IS NULL
          OR (${sql(Tx.Columns.TIMESTAMPTZ)}, accept_seq, ${sql(Tx.Columns.TX_ID)}) >
            (${afterTime}::text::timestamptz, ${afterSeq}::bigint, ${afterTxId}::bytea))
      ORDER BY ${sql(Tx.Columns.TIMESTAMPTZ)} ASC, accept_seq ASC,
        ${sql(Tx.Columns.TX_ID)} ASC
      LIMIT ${pageLimit}`;
    const entries: readonly Tx.EntryWithTimeStamp[] = rows.map((row) => ({
      [Tx.Columns.TX_ID]: row[Tx.Columns.TX_ID],
      [Tx.Columns.TX]: row[Tx.Columns.TX],
      [Tx.Columns.TIMESTAMPTZ]: new Date(row.stamp),
    }));
    const last = rows.at(-1);
    return {
      entries,
      nextCursor:
        rows.length === pageLimit && last !== undefined
          ? {
              timeStampTz: last.stamp,
              acceptSeq: String(last.accept_seq),
              txId: last[Tx.Columns.TX_ID],
            }
          : null,
    };
  }).pipe(
    Effect.withLogSpan(`retrievePage ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrievePage", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to retrieve mempool page"),
  );

/** The number of pending (unmarked) mempool rows. */
export const retrieveTxCount: Effect.Effect<bigint, DatabaseError, Database> =
  MempoolInclusionsDB.countPending(tableName);

/**
 * Both pacing and the build hold saturate at a single block. Bound the
 * once-per-second scan to that many live rows on the pending-only index.
 * Below that threshold the count and payload bytes are exact.
 */
export const retrievePendingSummary = (
  maxL2TxCount: number,
): Effect.Effect<
  Readonly<{ count: bigint; totalBytes: number }>,
  DatabaseError,
  Database
> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [row] = yield* sql<{ count: string; total_bytes: string }>`
      SELECT COUNT(*) AS count, COALESCE(SUM(octet_length(tx)), 0) AS total_bytes
      FROM (
        SELECT tx FROM mempool WHERE included_by IS NULL
        ORDER BY accept_seq LIMIT ${maxL2TxCount}
      ) pending`;
    return { count: BigInt(row!.count), totalBytes: Number(row!.total_bytes) };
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
