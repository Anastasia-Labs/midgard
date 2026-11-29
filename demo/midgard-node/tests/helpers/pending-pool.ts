/**
 * Test access to the pending pool, and to the verdicts the tx-queue
 * processor stores for the txs it took from it.
 */
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { admitCheckedTransactions } from "../../src/commands/http/checked-transaction-admission.js";
import {
  PendingPool,
  type SubmitSource,
} from "../../src/services/pending-pool.js";

/**
 * Admits signed txs into the pending pool, in order, past the checks
 * `/submit` runs first; fails with the first refusal. The txs take no input
 * claims.
 */
export const admitToPool = (
  txs: readonly { readonly txId: Buffer; readonly txCbor: Uint8Array }[],
  submitSource: SubmitSource = "native",
) =>
  admitCheckedTransactions({
    candidates: txs.map((tx) => ({
      txId: tx.txId,
      txIdHex: tx.txId.toString("hex"),
      txCanonicalCbor: Buffer.from(tx.txCbor),
      spentOutRefs: [],
      producedOutRefs: [],
    })),
    submitSource,
    wakeTxQueueProcessor: Effect.void,
  }).pipe(Effect.flatMap((results) => Effect.all(results)));

/** The ids among `txIds` the pool still holds, queued or validating. */
export const pendingAmong = (txIds: readonly Buffer[]) =>
  Effect.map(PendingPool, (pool) =>
    txIds.filter((txId) => {
      const status = pool.statusOf(txId)?.status;
      return status === "queued" || status === "validating";
    }),
  );

export type StoredVerdict = {
  readonly tx_id: Buffer;
  readonly status: "accepted" | "rejected";
  readonly reject_code: string | null;
  readonly reject_detail: string | null;
};

/**
 * The verdict the node stores for each of `txIds`, in order: `accepted` for
 * a pending or committed tx, `rejected` for one with a rejection, and
 * `undefined` for a tx it has not judged.
 */
export const storedVerdicts = (txIds: readonly Buffer[]) =>
  Effect.gen(function* () {
    if (txIds.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<StoredVerdict>`
      SELECT tx_id, 'rejected' AS status, reject_code, reject_detail
      FROM tx_rejections WHERE tx_id IN ${sql.in(txIds)}
      UNION ALL
      SELECT tx_id, 'accepted', NULL, NULL FROM (
        SELECT tx_id FROM mempool
        UNION SELECT tx_id FROM processed_mempool
        UNION SELECT tx_id FROM immutable
      ) AS accepted WHERE tx_id IN ${sql.in(txIds)}`;
    return txIds.map((txId) => rows.find((row) => row.tx_id.equals(txId)));
  });

/** {@link storedVerdicts} for one tx. */
export const storedVerdict = (txId: Buffer) =>
  Effect.map(storedVerdicts([txId]), ([verdict]) => verdict);

/**
 * Every tx the node took and still knows, with where it stands: the accepted
 * txs in accept order, the rejected ones in verdict order, then the pending
 * pool's in admission order. A rejection does not store who submitted the tx.
 */
export const knownTxs = Effect.gen(function* () {
  const pool = yield* PendingPool;
  const sql = yield* SqlClient.SqlClient;
  const stored = yield* sql<{
    tx_id: Buffer;
    status: string;
    submit_source: string | null;
    reject_code: string | null;
  }>`SELECT tx_id, status, submit_source, reject_code FROM (
      SELECT tx_id, 'accepted' AS status, submit_source,
        NULL AS reject_code, 0 AS verdict, time_stamp_tz AS at,
        accept_seq AS seq
      FROM mempool
      UNION ALL
      SELECT tx_id, 'accepted', submit_source, NULL, 0, time_stamp_tz,
        accept_seq
      FROM processed_mempool
      UNION ALL
      SELECT tx_id, 'rejected', NULL, reject_code, 1, created_at, 0
      FROM tx_rejections
    ) AS judged ORDER BY verdict, at, seq, tx_id`;
  return [
    ...stored,
    ...pool.held().map((tx) => ({
      tx_id: tx.txId,
      status: pool.statusOf(tx.txId)!.status as string,
      submit_source: tx.submitSource as string | null,
      reject_code: null as string | null,
    })),
  ];
});
