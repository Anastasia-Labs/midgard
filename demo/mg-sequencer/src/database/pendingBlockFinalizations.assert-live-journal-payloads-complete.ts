import { Effect, Option } from "effect";

import { Database } from "../services/database.js";
import {
  Columns,
  depositsTableName,
  forcedTransactionsTableName,
  MemberColumns,
  type MemberRecord,
  tableName,
  txsTableName,
  withdrawalsTableName,
} from "./pendingBlockFinalizations.columns.js";
import { retrieveLive } from "./pendingBlockFinalizations.retrieve-record.js";
import { clearTable, DatabaseError } from "./utils/common.js";

/** The live journal retains transaction ids and the L1 event payloads. */
export const assertLiveJournalPayloadsComplete: Effect.Effect<
  void,
  DatabaseError,
  Database
> = Effect.gen(function* () {
  const live = yield* retrieveLive();
  if (Option.isNone(live)) {
    return;
  }
  const record = live.value;
  const hasIncompletePayload = (members: readonly MemberRecord[]): boolean =>
    members.some(
      (member) =>
        member[MemberColumns.PAYLOAD_CBOR].length <= 0 ||
        member[MemberColumns.PAYLOAD_SHA256].length !== 32,
    );
  if (
    record[Columns.HEADER_CBOR].length <= 0 ||
    [
      record.depositMembers,
      record.forcedTransactionMembers,
      record.withdrawalMembers,
    ].some(hasIncompletePayload) ||
    BigInt(record.mempoolTxIds.length) !==
      record[Columns.EXPECTED_L2_TRANSACTION_COUNT] ||
    BigInt(record.forcedTransactionMembers.length) !==
      record[Columns.EXPECTED_FORCED_TRANSACTION_COUNT]
  ) {
    return yield* Effect.fail(
      new DatabaseError({
        table: tableName,
        message:
          "Live own-block journal has incomplete durable payload members",
        cause: `header_hash=${record[Columns.HEADER_HASH].toString("hex")}`,
      }),
    );
  }
}).pipe(Effect.withLogSpan(`assertLiveJournalPayloadsComplete ${tableName}`));

export const clear = Effect.all(
  [
    clearTable(depositsTableName),
    clearTable(forcedTransactionsTableName),
    clearTable(withdrawalsTableName),
    clearTable(txsTableName),
    clearTable(tableName),
  ],
  { discard: true },
);
