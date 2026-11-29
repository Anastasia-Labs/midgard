/**
 * The write that makes a validated transaction accepted: its `mempool` row
 * and its ledger effects, in one transaction.
 */
import { SqlClient } from "@effect/sql";
import type { PgClient } from "@effect/sql-pg/PgClient";
import { Duration, Effect, Metric } from "effect";

import { Database } from "../services/database.js";
import { withFollowerWrite } from "../services/follower-write-gate.js";
import { WriteBehind } from "../services/write-behind.summarize-write-behind-telemetry.js";
import { ProcessedTx } from "../utils.js";
import * as DepositsDB from "./deposits.js";
import * as MempoolDB from "./mempool.js";
import * as MempoolLedgerDB from "./mempoolLedger.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";

const mempoolAcceptDurationTimer = Metric.timer(
  "mempool_accept_duration",
  "Duration of the write that accepts a validated batch into the mempool",
);

// @effect/sql-pg binds an array of Buffers as text[]: each element goes in
// PostgreSQL's bytea text form and the statement casts the array to bytea[].
const byteaArray = (values: readonly Buffer[]): readonly string[] =>
  values.map((value) => `\\x${value.toString("hex")}`);

export type AcceptedTx = {
  readonly tx: ProcessedTx;
  /** `peer` for a tx another operator forwarded. */
  readonly submitSource: "native" | "peer";
};

type AcceptCounts = {
  readonly accepted_count: string;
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
): Effect.Effect<void, DatabaseError, Database | WriteBehind> =>
  Effect.gen(function* () {
    if (accepted.length === 0) return;
    const startedAt = Date.now();
    const processedTxs = accepted.map(({ tx }) => tx);
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    const { produced, spent } = MempoolDB.compactLedgerEffects(processedTxs);
    const acceptedRows = sql`
      SELECT accepted.tx_id, accepted.tx, accepted.submit_source
      FROM unnest(
        ${pg.array(byteaArray(processedTxs.map((tx) => tx.txId)))}::bytea[],
        ${pg.array(byteaArray(processedTxs.map((tx) => tx.txCbor)))}::bytea[],
        ${pg.array(accepted.map(({ submitSource }) => submitSource))}::text[]
      ) WITH ORDINALITY AS accepted(tx_id, tx, submit_source, ordinal)
      ORDER BY accepted.ordinal`;
    yield* withFollowerWrite(
      sql.withTransaction(
        Effect.gen(function* () {
          if (produced.length === 0 || spent.length === 0) {
            yield* sql`INSERT INTO ${sql(MempoolDB.tableName)}
              (tx_id, tx, submit_source) ${acceptedRows}`;
            yield* MempoolDB.applyLedgerEffectsCore(processedTxs);
            return;
          }
          const [counts] = yield* sql<AcceptCounts>`
            WITH mempool_insert AS (
              INSERT INTO ${sql(MempoolDB.tableName)}
                (tx_id, tx, submit_source) ${acceptedRows}
              RETURNING 1
            ),
            produced_insert AS (
              INSERT INTO ${sql(MempoolLedgerDB.tableName)} (
                ${sql(MempoolLedgerDB.Columns.TX_ID)},
                ${sql(MempoolLedgerDB.Columns.OUTREF)},
                ${sql(MempoolLedgerDB.Columns.OUTPUT)},
                ${sql(MempoolLedgerDB.Columns.ADDRESS)},
                ${sql(MempoolLedgerDB.Columns.TIMESTAMPTZ)}
              )
              SELECT
                produced_input.tx_id,
                produced_input.outref,
                produced_input.output,
                produced_input.address,
                COALESCE(produced_input.time_stamp_tz, NOW())
              FROM unnest(
                ${pg.array(
                  byteaArray(
                    produced.map(
                      (entry) => entry[MempoolLedgerDB.Columns.TX_ID],
                    ),
                  ),
                )}::bytea[],
                ${pg.array(
                  byteaArray(
                    produced.map(
                      (entry) => entry[MempoolLedgerDB.Columns.OUTREF],
                    ),
                  ),
                )}::bytea[],
                ${pg.array(
                  byteaArray(
                    produced.map(
                      (entry) => entry[MempoolLedgerDB.Columns.OUTPUT],
                    ),
                  ),
                )}::bytea[],
                ${pg.array(
                  produced.map(
                    (entry) => entry[MempoolLedgerDB.Columns.ADDRESS],
                  ),
                )}::text[],
                ${pg.array(
                  produced.map((entry) =>
                    "time_stamp_tz" in entry
                      ? entry.time_stamp_tz.toISOString()
                      : null,
                  ),
                )}::timestamptz[]
              ) AS produced_input(tx_id, outref, output, address, time_stamp_tz)
            ),
            spent_delete AS (
              DELETE FROM ${sql(MempoolLedgerDB.tableName)}
              WHERE ${sql(MempoolLedgerDB.Columns.OUTREF)} =
                ANY(${pg.array(byteaArray(spent))}::bytea[])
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
              (SELECT COUNT(*)::bigint FROM mempool_insert) AS accepted_count,
              (SELECT COUNT(*)::bigint FROM spent_delete) AS spent_count,
              (SELECT COUNT(*)::bigint FROM spent_delete
                WHERE ${sql(MempoolLedgerDB.Columns.SOURCE_EVENT_ID)} IS NOT NULL)
                AS consumed_deposit_count,
              (SELECT COUNT(*)::bigint FROM deposit_update)
                AS updated_deposit_count`;
          if (
            Number(counts?.accepted_count ?? -1) !== accepted.length ||
            Number(counts?.spent_count ?? -1) !== spent.length ||
            counts?.consumed_deposit_count !== counts?.updated_deposit_count
          )
            return yield* Effect.fail(
              new DatabaseError({
                table: MempoolDB.tableName,
                message:
                  "Failed to accept a validated batch: its ledger effects do not match the stored ledger",
                cause: `accepted=${accepted.length.toString()},spent=${spent.length.toString()},actual=${JSON.stringify(counts)}`,
              }),
            );
        }),
      ),
    );
    yield* MempoolDB.enqueueAcceptedWriteBehind(processedTxs);
    yield* mempoolAcceptDurationTimer(
      Effect.succeed(Duration.millis(Date.now() - startedAt)),
    );
  }).pipe(
    sqlErrorToDatabaseError(
      MempoolDB.tableName,
      "Failed to accept validated transactions",
    ),
  );
