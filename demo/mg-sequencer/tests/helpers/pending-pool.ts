/**
 * Test access to the pending pool, and to the verdicts the tx-queue
 * processor stores for the txs it took from it.
 */
import {
  computeMidgardNativeTxFullHashFromCanonicalCbor,
  decodeMidgardNativeTxFullFromCanonicalCbor,
} from "@al-ft/midgard-core/codec";
import { validatePhaseASingle } from "@al-ft/midgard-validation/phase-a";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { admitCheckedTransactions } from "../../src/commands/http/checked-transaction-admission.js";
import { byteaArray } from "../../src/database/utils/statement-size.js";
import {
  deriveCommitMaterial,
  encodeCommitMaterial,
} from "../../src/mpf/commit-material.js";
import { NodeConfig } from "../../src/services/config.js";
import {
  PendingPool,
  type SubmitSource,
} from "../../src/services/pending-pool.js";

/**
 * Admits signed txs into the pending pool, in order, with the commit
 * material `/submit`'s checks would carry, under the node's network and fee
 * rules; fails with the first refusal. A tx Phase A rejects is a defect: the
 * node refuses it at ingress. The txs take no input claims.
 */
export const admitToPool = (
  txs: readonly { readonly txId: Buffer; readonly txCbor: Uint8Array }[],
  submitSource: SubmitSource = "native",
) =>
  Effect.gen(function* () {
    const config = yield* NodeConfig;
    const candidates = yield* Effect.forEach(txs, (tx) => {
      const txCbor = Buffer.from(tx.txCbor);
      const rules = {
        expectedNetworkId: config.NETWORK === "Mainnet" ? 1n : 0n,
        minFeeA: config.MIN_FEE_A,
        minFeeB: config.MIN_FEE_B,
      };
      const verdict = validatePhaseASingle(
        { txId: tx.txId, txCbor, arrivalSeq: 0n, createdAt: new Date(0) },
        rules,
      );
      return "code" in verdict
        ? Effect.dieMessage(
            `Phase A rejects ${tx.txId.toString("hex")}: ${verdict.code}`,
          )
        : Effect.succeed({
            txId: tx.txId,
            txIdHex: tx.txId.toString("hex"),
            txCanonicalCbor: txCbor,
            txFullHash: computeMidgardNativeTxFullHashFromCanonicalCbor(txCbor),
            spentOutRefs: [],
            producedOutRefs: [],
            material: encodeCommitMaterial(
              deriveCommitMaterial(
                verdict,
                decodeMidgardNativeTxFullFromCanonicalCbor(txCbor),
                rules,
              ),
            ),
          });
    });
    const results = yield* admitCheckedTransactions({
      candidates,
      submitSource,
      wakeTxQueueProcessor: Effect.void,
    });
    return yield* Effect.all(results);
  });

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
 * a tx in a pending table, `rejected` for one with a rejection, and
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

/** Pending rows left by a worker that deferred a submission before shutdown. */
export const deferAdmissions = (ids: readonly Buffer[]) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* sql`WITH moved AS (
      DELETE FROM mempool WHERE tx_id = ANY(${byteaArray(ids)}::bytea[])
      RETURNING tx_id, tx, time_stamp_tz, included_by, accept_seq, submit_source
    )
    INSERT INTO processed_mempool (tx_id, tx, time_stamp_tz, included_by, accept_seq, submit_source)
    SELECT * FROM moved`;
  });
