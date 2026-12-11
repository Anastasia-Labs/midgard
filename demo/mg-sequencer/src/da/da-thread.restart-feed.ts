import type { DaBlobClientTransaction } from "@al-ft/midgard-da/blob-client";
import { Effect } from "effect";

import { MempoolDB, ProcessedMempoolDB } from "../database/index.js";
import type { DatabaseError } from "../database/utils/common.js";
import * as Tx from "../database/utils/tx.js";
import type { Database } from "../services/database.js";

const transactions = (
  rows: readonly Tx.EntryWithTimeStamp[],
): readonly DaBlobClientTransaction[] =>
  rows.map((row) => ({
    id: row[Tx.Columns.TX_ID],
    bytes: row[Tx.Columns.TX],
  }));

/**
 * Gives a restarted DA client every transaction no block includes, in the
 * order a commit round takes them: the processed rows first, then the
 * mempool a page of `pageSize` rows at a time. Each batch is accepted before
 * the next is read. `accept` does not reject (`DaRestartFeed`).
 */
export const feedPendingTransactions = (
  accept: (batch: readonly DaBlobClientTransaction[]) => Promise<void>,
  pageSize: number,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const acceptBatch = (rows: readonly Tx.EntryWithTimeStamp[]) =>
      rows.length === 0
        ? Effect.void
        : Effect.promise(() => accept(transactions(rows)));
    yield* acceptBatch(yield* ProcessedMempoolDB.retrieve);
    let after: MempoolDB.MempoolCursor | undefined;
    for (;;) {
      const page = yield* MempoolDB.retrievePage({ after, limit: pageSize });
      yield* acceptBatch(page.entries);
      if (page.nextCursor === null) {
        return;
      }
      after = page.nextCursor;
    }
  });
