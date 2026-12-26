import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { withFollowerWrite } from "../services/follower-write-gate.js";
import {
  clearTable,
  DatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";
import { decodeWithdrawalLedgerOutRef } from "./withdrawal-ledger-outref.decode.js";
import {
  Columns,
  type Entry,
  Status,
  tableName,
} from "./withdrawals.insert-entries.js";

let pendingWithdrawalsVersion = 0;

/** Monotone process-local counter bumped on every withdrawal table mutation. */
export const getPendingWithdrawalsVersion = (): number =>
  pendingWithdrawalsVersion;

export const invalidatePendingWithdrawalsCache = (): void => {
  pendingWithdrawalsVersion += 1;
};

export const markFinalizedByEventIds = (
  ids: readonly Buffer[],
  projectedHeaderHash: Buffer,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (ids.length <= 0) {
      return;
    }
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ [Columns.ID]: Buffer }>`UPDATE ${sql(tableName)}
      SET ${sql(Columns.STATUS)} = ${Status.Finalized},
          ${sql(Columns.PROJECTED_HEADER_HASH)} = ${projectedHeaderHash},
          updated_at = NOW()
      WHERE ${sql(Columns.ID)} = ANY(${byteaArray(ids)}::bytea[])
        AND ${sql(Columns.STATUS)} IN (${Status.Projected}, ${Status.Finalized})
        AND ${sql(Columns.PROJECTED_HEADER_HASH)} = ${projectedHeaderHash}
      RETURNING ${sql(Columns.ID)}`;
    if (rows.length !== ids.length) {
      return yield* Effect.fail(
        new DatabaseError({
          table: tableName,
          message:
            "Failed to finalize withdrawals because at least one row is missing, unprojected, or assigned to a different header",
          cause: `requested=${ids.length},finalized=${rows.length},header_hash=${projectedHeaderHash.toString("hex")}`,
        }),
      );
    }
  }).pipe(
    withFollowerWrite,
    Effect.tap(() => Effect.sync(invalidatePendingWithdrawalsCache)),
    Effect.withLogSpan(`markFinalizedByEventIds ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to mark withdrawals finalized"),
  );

export const toRootKeyValue = (
  entry: Entry,
): Effect.Effect<
  { readonly key: Buffer; readonly value: Buffer },
  DatabaseError,
  never
> =>
  Effect.gen(function* () {
    const settlementEventInfo = entry[Columns.SETTLEMENT_EVENT_INFO];
    if (settlementEventInfo === null) {
      return yield* Effect.fail(
        new DatabaseError({
          table: tableName,
          message:
            "Failed to convert withdrawal to root key/value because it has not been classified",
          cause: `event_id=${entry[Columns.ID].toString("hex")}`,
        }),
      );
    }
    return {
      key: Buffer.from(entry[Columns.ID]),
      value: Buffer.from(settlementEventInfo),
    };
  });

export const toLedgerOutRef = (
  entry: Pick<Entry, Columns.L2_OUTREF>,
): Effect.Effect<Buffer, DatabaseError, never> =>
  Effect.try({
    try: () => decodeWithdrawalLedgerOutRef(entry[Columns.L2_OUTREF]),
    catch: (cause) =>
      new DatabaseError({
        table: tableName,
        message: "Failed to convert withdrawal l2_outref into ledger outref",
        cause,
      }),
  });

export const clear = clearTable(tableName).pipe(
  Effect.tap(() => Effect.sync(invalidatePendingWithdrawalsCache)),
);
