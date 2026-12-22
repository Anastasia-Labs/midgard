import * as SDK from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { IdentityColumns } from "./l1-admission-identity.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";
import {
  Columns,
  type Entry,
  Status,
  tableName,
  Validity,
} from "./withdrawals.insert-entries.js";

/** The orders that may still take an L2 output, and what they hold back. */
export type PendingWithdrawals = {
  /** By event id and admission output, which fix the order's content. */
  readonly orders: ReadonlyMap<string, SDK.PendingWithdrawal | null>;
  readonly reservations: SDK.WithdrawalReservations;
};

type KeyRow = Pick<Entry, Columns.ID> & {
  readonly [IdentityColumns.ORIGIN_OUTREF]: Buffer | null;
};

const keyOf = (row: KeyRow): string =>
  `${row[Columns.ID].toString("hex")}@${row[IdentityColumns.ORIGIN_OUTREF]?.toString("hex") ?? ""}`;

const readOrder = (eventInfo: Buffer): SDK.PendingWithdrawal | null => {
  try {
    return { order: SDK.withdrawalOrderOfEventInfo(eventInfo.toString("hex")) };
  } catch {
    return null;
  }
};

/**
 * Reads the undecided and the valid withdrawal orders. Those in `known`, an
 * earlier result, keep their verdicts and are not read again.
 */
export const retrievePendingWithdrawals = (
  known?: PendingWithdrawals,
): Effect.Effect<PendingWithdrawals, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const live = yield* sql<KeyRow>`SELECT ${sql(Columns.ID)},
        ${sql(IdentityColumns.ORIGIN_OUTREF)}
      FROM ${sql(tableName)}
      WHERE ${sql(Columns.STATUS)} IN (${Status.Awaiting}, ${Status.Projected})
        AND (${sql(Columns.VALIDITY)} IS NULL
          OR ${sql(Columns.VALIDITY)} = ${Validity.WithdrawalIsValid})`;
    const orders = new Map<string, SDK.PendingWithdrawal | null>();
    const unread: Buffer[] = [];
    for (const row of live) {
      const order = known?.orders.get(keyOf(row));
      if (order === undefined) unread.push(row[Columns.ID]);
      else orders.set(keyOf(row), order);
    }
    if (unread.length > 0) {
      const rows = yield* sql<
        KeyRow & Pick<Entry, Columns.RAW_EVENT_INFO>
      >`SELECT ${sql(Columns.ID)}, ${sql(IdentityColumns.ORIGIN_OUTREF)},
          ${sql(Columns.RAW_EVENT_INFO)}
        FROM ${sql(tableName)}
        WHERE ${sql(Columns.ID)} = ANY(${byteaArray(unread)}::bytea[])`;
      for (const row of rows)
        orders.set(keyOf(row), readOrder(row[Columns.RAW_EVENT_INFO]));
    }
    return {
      orders,
      reservations: SDK.withdrawalReservations(orders.values()),
    };
  }).pipe(
    Effect.withLogSpan(`retrievePendingWithdrawals ${tableName}`),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to retrieve pending withdrawals",
    ),
  );
