import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import type { Status } from "./txAdmissions.js";

export type HttpTxStatusFacts = {
  readonly tx_hash: string;
  readonly reject_code: string | null;
  readonly reject_detail: string | null;
  readonly created_at: Date | null;
  readonly admission_status: Status | null;
  readonly in_immutable: boolean;
  readonly in_mempool: boolean;
  readonly in_processed_mempool: boolean;
  readonly mempool_included_by_not_null: boolean;
  readonly processed_mempool_included_by_not_null: boolean;
  readonly in_foreign_inclusions: boolean;
};

/** Presence/status metadata only; never fetch transaction or proof-material blobs. */
export const readHttpTxStatusFactsBatch = (
  txIds: readonly Buffer[],
  includeDiagnostic: boolean,
) =>
  Effect.gen(function* () {
    if (txIds.length === 0) return [] as readonly HttpTxStatusFacts[];
    const sql = yield* SqlClient.SqlClient;
    const requested = txIds.map((txId) => sql`(${txId}::bytea)`);
    return yield* sql<HttpTxStatusFacts>`SELECT
      encode(requested.tx_id, 'hex') AS tx_hash,
      rejected.reject_code,
      CASE WHEN ${includeDiagnostic} THEN rejected.reject_detail END AS reject_detail,
      rejected.created_at,
      admitted.status AS admission_status,
      EXISTS (SELECT 1 FROM immutable WHERE tx_id = requested.tx_id) AS in_immutable,
      (mp.tx_id IS NOT NULL AND mp.included_by IS NULL) AS in_mempool,
      (pmp.tx_id IS NOT NULL AND pmp.included_by IS NULL) AS in_processed_mempool,
      (mp.included_by IS NOT NULL) AS mempool_included_by_not_null,
      (pmp.included_by IS NOT NULL) AS processed_mempool_included_by_not_null,
      EXISTS (SELECT 1 FROM node_foreign_tx_inclusions WHERE tx_id = requested.tx_id) AS in_foreign_inclusions
    FROM (VALUES ${sql.csv(requested)}) AS requested(tx_id)
    LEFT JOIN LATERAL (SELECT reject_code, reject_detail, created_at FROM tx_rejections
      WHERE tx_id = requested.tx_id ORDER BY created_at DESC LIMIT 1) rejected ON TRUE
    LEFT JOIN tx_admissions admitted ON admitted.tx_id = requested.tx_id
    LEFT JOIN mempool mp ON mp.tx_id = requested.tx_id
    LEFT JOIN processed_mempool pmp ON pmp.tx_id = requested.tx_id`;
  });

export const readHttpTxStatusFacts = (
  txId: Buffer,
  includeDiagnostic: boolean,
) =>
  Effect.map(
    readHttpTxStatusFactsBatch([txId], includeDiagnostic),
    (rows) => rows[0]!,
  );
