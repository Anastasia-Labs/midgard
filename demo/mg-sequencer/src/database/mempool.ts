import { SqlClient } from "@effect/sql";
import { Duration, Effect, Metric } from "effect";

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

const mempoolRetrievePageDurationTimer = Metric.timer(
  "mempool_retrieve_page_duration",
  "Duration of oldest-first mempool page retrieval",
);

const mempoolRetrievePageRowsGauge = Metric.gauge(
  "mempool_retrieve_page_rows",
  {
    description: "Rows returned by the latest mempool page retrieval",
    bigint: true,
  },
);

export const toTxDelta = (
  processedTx: ProcessedTx,
): MempoolTxDeltasDB.TxDelta => ({
  txId: processedTx.txId,
  spent: processedTx.spent.map((outRef) => Buffer.from(outRef)),
  produced: processedTx.produced.map((entry) => ({
    [Ledger.Columns.OUTREF]: Buffer.from(entry[Ledger.Columns.OUTREF]),
    [Ledger.Columns.OUTPUT]: Buffer.from(entry[Ledger.Columns.OUTPUT]),
  })),
});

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
  readonly timeStampTz: Date;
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
    const startedAt = Date.now();
    const sql = yield* SqlClient.SqlClient;
    const pageLimit = Math.max(1, Math.floor(limit));
    const afterTime = after?.timeStampTz ?? null;
    const afterSeq = after?.acceptSeq ?? null;
    const afterTxId = after?.txId ?? null;
    const upperTime = upTo ?? null;
    const rows = yield* sql<Tx.EntryWithTimeStamp & { accept_seq: string }>`
      SELECT ${sql(Tx.Columns.TX_ID)}, ${sql(Tx.Columns.TX)},
        ${sql(Tx.Columns.TIMESTAMPTZ)}, accept_seq
      FROM ${sql(tableName)}
      WHERE ${sql(MempoolInclusionsDB.INCLUDED_BY)} IS NULL
        AND (${upperTime}::timestamptz IS NULL
          OR ${sql(Tx.Columns.TIMESTAMPTZ)} <= ${upperTime}::timestamptz)
        AND (${afterTime}::timestamptz IS NULL
          OR (${sql(Tx.Columns.TIMESTAMPTZ)}, accept_seq, ${sql(Tx.Columns.TX_ID)}) >
            (${afterTime}::timestamptz, ${afterSeq}::bigint, ${afterTxId}::bytea))
      ORDER BY ${sql(Tx.Columns.TIMESTAMPTZ)} ASC, accept_seq ASC,
        ${sql(Tx.Columns.TX_ID)} ASC
      LIMIT ${pageLimit}`;
    const entries: readonly Tx.EntryWithTimeStamp[] = rows.map((row) => ({
      [Tx.Columns.TX_ID]: row[Tx.Columns.TX_ID],
      [Tx.Columns.TX]: row[Tx.Columns.TX],
      [Tx.Columns.TIMESTAMPTZ]: row[Tx.Columns.TIMESTAMPTZ],
    }));
    yield* mempoolRetrievePageDurationTimer(
      Effect.succeed(Duration.millis(Date.now() - startedAt)),
    );
    yield* mempoolRetrievePageRowsGauge(Effect.succeed(BigInt(entries.length)));
    const last = rows.at(-1);
    return {
      entries,
      nextCursor:
        rows.length === pageLimit && last !== undefined
          ? {
              timeStampTz: last[Tx.Columns.TIMESTAMPTZ],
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
