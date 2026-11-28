import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import {
  Columns,
  type Entry,
  normalizeRow,
  type RawEntry,
  tableName,
} from "./txAdmissions.verify-claimed-payload-rows.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";

/**
 * Counts `requestCount` more submissions of an admitted tx whose stored full
 * hash equals `txFullHashV1`. The full hash covers the witnesses, so a match
 * means the same canonical bytes; the payload row is never read, and may
 * already be gone for a terminal row.
 */
export const touchDuplicateCount = ({
  txId,
  txFullHashV1: txFullHash,
  requestCount,
}: {
  readonly txId: Buffer;
  readonly txFullHashV1: Buffer;
  readonly requestCount: number;
}): Effect.Effect<Entry | null, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const updated = yield* sql<RawEntry>`UPDATE ${sql(tableName)} AS admission
      SET
        ${sql(Columns.LAST_SEEN_AT)} = GREATEST(
          NOW(),
          admission.${sql(Columns.FIRST_SEEN_AT)},
          admission.${sql(Columns.LAST_SEEN_AT)}
        ),
        ${sql(Columns.UPDATED_AT)} = GREATEST(
          NOW(),
          admission.${sql(Columns.FIRST_SEEN_AT)},
          admission.${sql(Columns.LAST_SEEN_AT)},
          admission.${sql(Columns.UPDATED_AT)}
        ),
        ${sql(Columns.REQUEST_COUNT)} =
          admission.${sql(Columns.REQUEST_COUNT)} + ${requestCount}
      WHERE admission.${sql(Columns.TX_ID)} = ${txId}
        AND admission.${sql(Columns.TX_FULL_HASH_V1)} = ${txFullHash}
      RETURNING admission.*`;
    return updated.length === 0 ? null : normalizeRow(updated[0]!);
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to touch duplicate admission"),
  );
