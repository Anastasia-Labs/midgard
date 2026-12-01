import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { persistReservedAdmissionBatch } from "./txAdmissions.persist-reserved-admission-batch.js";
import {
  Columns,
  type Entry,
  normalizeRow,
  type RawEntry,
  type ReservedAdmissionOutcome,
  type ReservedAdmissionRequest,
  tableName,
} from "./txAdmissions.verify-claimed-payload-rows.js";
import {
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";

/**
 * Admits one batch of reserved requests in one transaction. The caller
 * reserved each request's backlog row and bytes in memory beforehand, so the
 * batch takes no lock and reads no backlog total: shards write in parallel.
 *
 * The transaction commits asynchronously: a
 * PostgreSQL crash can lose the last few hundred milliseconds of admissions,
 * which the submitter recovers by resubmitting. Terminal marks stay
 * synchronous, and their commit flushes these earlier records in WAL order.
 */
export const admitReservedBatch = (
  requests: readonly ReservedAdmissionRequest[],
): Effect.Effect<
  readonly ReservedAdmissionOutcome[],
  DatabaseError,
  Database
> =>
  Effect.gen(function* () {
    if (requests.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    return yield* sql.withTransaction(
      sql`SET LOCAL synchronous_commit = off`.pipe(
        Effect.zipRight(persistReservedAdmissionBatch(requests)),
      ),
    );
  }).pipe(
    Effect.tapErrorTag("SqlError", (error) =>
      logDatabaseError(tableName, "admitReservedBatch", error),
    ),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to durably admit reserved transaction batch",
    ),
  );

export const requeueExpiredLeases: Effect.Effect<
  number,
  DatabaseError,
  Database
> = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const rows = yield* sql<
    Pick<RawEntry, Columns.TX_ID>
  >`UPDATE ${sql(tableName)}
    SET
      ${sql(Columns.STATUS)} = 'queued',
      ${sql(Columns.LEASE_OWNER)} = NULL,
      ${sql(Columns.LEASE_EXPIRES_AT)} = NULL,
      ${sql(Columns.NEXT_ATTEMPT_AT)} = NOW(),
      ${sql(Columns.UPDATED_AT)} = GREATEST(
        NOW(),
        ${sql(Columns.FIRST_SEEN_AT)},
        ${sql(Columns.LAST_SEEN_AT)},
        ${sql(Columns.UPDATED_AT)}
      )
    WHERE ${sql(Columns.STATUS)} = 'validating'
      AND ${sql(Columns.LEASE_EXPIRES_AT)} < NOW()
    RETURNING ${sql(Columns.TX_ID)}`;
  return rows.length;
}).pipe(
  sqlErrorToDatabaseError(tableName, "Failed to requeue expired admissions"),
);

export const getByTxId = (
  txId: Buffer,
): Effect.Effect<Entry | null, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<RawEntry>`SELECT *
      FROM ${sql(tableName)}
      WHERE ${sql(Columns.TX_ID)} = ${txId}`;
    return rows.length === 0 ? null : normalizeRow(rows[0]!);
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to retrieve tx admission"),
  );
