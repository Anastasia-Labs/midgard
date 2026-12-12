/**
 * Admission writes the mempool row, ledger effects and cached delta
 * together in one transaction.
 */
import { SqlClient } from "@effect/sql";
import type { PgClient } from "@effect/sql-pg/PgClient";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { withFollowerWrite } from "../services/follower-write-gate.js";
import { ProcessedTx } from "../utils.js";
import * as DepositsDB from "./deposits.js";
import * as MempoolDB from "./mempool.js";
import * as MempoolLedgerDB from "./mempoolLedger.js";
import * as MempoolTxDeltasDB from "./mempoolTxDeltas.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";

export type AcceptedTx = {
  readonly tx: ProcessedTx;
  /** `peer` for a tx another operator forwarded. */
  readonly submitSource: "native" | "peer";
  /** The accepted material (`mpf/commit-material.ts`) for block commit. */
  readonly material?: Buffer;
};

type AcceptCounts = {
  readonly spent_count: string;
  readonly consumed_deposit_count: string;
  readonly updated_deposit_count: string;
};

/**
 * Accepts `accepted`, in order: each tx gets a `mempool` row whose
 * `accept_seq` follows the previous one's, and the batch's net ledger effects
 * are applied. Fails, writing nothing, when a tx already has a `mempool` row,
 * when an input the batch spends is not in `mempool_ledger`, or when a
 * deposit a spent input came from is not consumable.
 */
export const acceptTxs = (
  accepted: readonly AcceptedTx[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (accepted.length === 0) return;
    const processedTxs = accepted.map(({ tx }) => tx);
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    const { produced, spent } = MempoolDB.compactLedgerEffects(processedTxs);
    // Keep each transaction's full delta even when the batch spends one
    // of its own outputs. Only the ledger write uses the net effects.
    const ids = byteaArray(
      sql,
      processedTxs.map((tx) => tx.txId),
    );
    const bodies = byteaArray(
      sql,
      processedTxs.map((tx) => tx.txCbor),
    );
    const sources = pg.array(accepted.map((entry) => entry.submitSource));
    const spentCbor = byteaArray(
      sql,
      processedTxs.map((tx) => MempoolTxDeltasDB.encodeSpentCbor(tx.spent)),
    );
    const producedCbor = byteaArray(
      sql,
      processedTxs.map((tx) =>
        MempoolTxDeltasDB.encodeProducedCbor(tx.produced),
      ),
    );
    const material = byteaArray(
      sql,
      accepted.map((entry) => entry.material ?? null),
    );
    yield* withFollowerWrite(
      Effect.gen(function* () {
        const [counts] = yield* sql<AcceptCounts>`
          WITH mempool_insert AS (
            INSERT INTO ${sql(MempoolDB.tableName)} (tx_id, tx, submit_source)
            SELECT tx_id, tx, submit_source
            FROM unnest(
              ${ids}::bytea[], ${bodies}::bytea[], ${sources}::text[]
            ) WITH ORDINALITY AS batch(tx_id, tx, submit_source, ordinal)
            ORDER BY ordinal
          ),
          delta_upsert AS (
            INSERT INTO ${sql(MempoolTxDeltasDB.tableName)}
              (tx_id, spent_cbor, produced_cbor, material)
            SELECT * FROM unnest(
              ${ids}::bytea[], ${spentCbor}::bytea[],
              ${producedCbor}::bytea[], ${material}::bytea[]
            )
            ON CONFLICT (tx_id) DO UPDATE SET
              spent_cbor = EXCLUDED.spent_cbor,
              produced_cbor = EXCLUDED.produced_cbor,
              material = EXCLUDED.material
          ),
          produced_insert AS (
            INSERT INTO ${sql(MempoolLedgerDB.tableName)} (
              ${sql(MempoolLedgerDB.Columns.TX_ID)},
              ${sql(MempoolLedgerDB.Columns.OUTREF)},
              ${sql(MempoolLedgerDB.Columns.OUTPUT)},
              ${sql(MempoolLedgerDB.Columns.ADDRESS)}
            )
            SELECT
              produced_input.tx_id,
              produced_input.outref,
              produced_input.output,
              produced_input.address
            FROM unnest(
              ${byteaArray(
                sql,
                produced.map((entry) => entry[MempoolLedgerDB.Columns.TX_ID]),
              )}::bytea[],
              ${byteaArray(
                sql,
                produced.map((entry) => entry[MempoolLedgerDB.Columns.OUTREF]),
              )}::bytea[],
              ${byteaArray(
                sql,
                produced.map((entry) => entry[MempoolLedgerDB.Columns.OUTPUT]),
              )}::bytea[],
              ${pg.array(
                produced.map((entry) => entry[MempoolLedgerDB.Columns.ADDRESS]),
              )}::text[]
            ) AS produced_input(tx_id, outref, output, address)
          ),
          spent_delete AS (
            DELETE FROM ${sql(MempoolLedgerDB.tableName)}
            WHERE ${sql(MempoolLedgerDB.Columns.OUTREF)} =
              ANY(${byteaArray(sql, spent)}::bytea[])
            RETURNING ${sql(MempoolLedgerDB.Columns.SOURCE_EVENT_ID)}
          ),
          deposit_update AS (
            UPDATE ${sql(DepositsDB.tableName)} deposits
            SET ${sql(DepositsDB.Columns.STATUS)} = ${DepositsDB.Status.Consumed}
            FROM spent_delete
            WHERE spent_delete.${sql(MempoolLedgerDB.Columns.SOURCE_EVENT_ID)}
                IS NOT NULL
              AND deposits.${sql(DepositsDB.Columns.ID)} =
                spent_delete.${sql(MempoolLedgerDB.Columns.SOURCE_EVENT_ID)}
              AND deposits.${sql(DepositsDB.Columns.STATUS)}
                IN (${DepositsDB.Status.Projected}, ${DepositsDB.Status.Consumed})
            RETURNING 1
          )
          SELECT
            (SELECT COUNT(*)::bigint FROM spent_delete) AS spent_count,
            (SELECT COUNT(*)::bigint FROM spent_delete
              WHERE ${sql(MempoolLedgerDB.Columns.SOURCE_EVENT_ID)} IS NOT NULL)
              AS consumed_deposit_count,
            (SELECT COUNT(*)::bigint FROM deposit_update)
              AS updated_deposit_count`;
        if (
          Number(counts?.spent_count ?? -1) !== spent.length ||
          counts?.consumed_deposit_count !== counts?.updated_deposit_count
        )
          return yield* Effect.fail(
            new DatabaseError({
              table: MempoolDB.tableName,
              message:
                "Failed to accept a validated batch: its ledger effects do not match the stored ledger",
              cause: `spent=${spent.length.toString()},actual=${JSON.stringify(counts)}`,
            }),
          );
      }),
    );
  }).pipe(
    sqlErrorToDatabaseError(
      MempoolDB.tableName,
      "Failed to accept validated transactions",
    ),
  );
