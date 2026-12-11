/**
 * A block's DA content as the DA client takes it at seal, and what each
 * entry weighs before it is built.
 *
 * The content is the block's ordinary transactions, each with its id and
 * bytes, and its other entries in kind order: withdrawals, deposits, forced
 * transactions, transition steps, event-to-step members, each kind in the
 * order the commit step holds it. A forced transaction's bytes travel once,
 * in its own entry. Nothing carries a transaction root value or a
 * validation-trace member: a committee member rebuilds the header's six
 * roots from the entries alone.
 */
import { type DaEntry, DaEntryKind } from "@al-ft/midgard-core/da-blob";
import {
  canonicalCborArgumentSize,
  canonicalCborByteStringSize,
} from "@al-ft/midgard-core/da-payload-sizing";
import type { DaBlobClientBlock } from "@al-ft/midgard-da/blob-client";
import { Effect } from "effect";

import {
  DepositsDB,
  ForcedTransactionsDB,
  PendingBlockFinalizationsDB,
  WithdrawalsDB,
} from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import { Columns as TxColumns } from "../../database/utils/tx.js";
import type { DaPayloadBlockContent } from "../commit-block-header/submission.assert-pre-submit-da-payload-size.js";

export type CommitDaEntries = Pick<
  DaBlobClientBlock,
  "transactions" | "entries"
>;

type RetainedMember = {
  readonly keyCbor: Buffer;
  readonly valueCbor: Buffer;
};

const memberEntries = (
  kind: "transitionStep" | "eventToStep",
  members: readonly RetainedMember[],
): DaEntry[] =>
  members.map((member) => ({
    kind,
    key: member.keyCbor,
    value: member.valueCbor,
  }));

/** The DA client's content of the block the commit step built from
 * `content`. A withdrawal with no settlement event info fails it. */
export const commitDaEntries = ({
  includedDepositEntries,
  includedForcedTransactionEntries,
  includedWithdrawalEntries,
  processedMempoolTxs,
  transitionTraceMembers,
  eventToStepMembers,
}: DaPayloadBlockContent): Effect.Effect<CommitDaEntries, DatabaseError> =>
  Effect.gen(function* () {
    const withdrawals = yield* Effect.forEach(
      includedWithdrawalEntries,
      (entry): Effect.Effect<DaEntry, DatabaseError> => {
        const value = entry[WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO];
        return value === null
          ? Effect.fail(
              new DatabaseError({
                table: PendingBlockFinalizationsDB.tableName,
                message:
                  "Cannot build the DA payload of an unclassified withdrawal",
                cause: `withdrawal_event_id=${entry[
                  WithdrawalsDB.Columns.ID
                ].toString("hex")}`,
              }),
            )
          : Effect.succeed({
              kind: "withdrawal",
              key: entry[WithdrawalsDB.Columns.ID],
              value,
            });
      },
    );
    return {
      transactions: processedMempoolTxs.map((entry) => ({
        id: entry[TxColumns.TX_ID],
        bytes: entry[TxColumns.TX],
      })),
      entries: [
        ...withdrawals,
        ...includedDepositEntries.map(
          (entry): DaEntry => ({
            kind: "deposit",
            key: entry[DepositsDB.Columns.ID],
            value: entry[DepositsDB.Columns.INFO],
          }),
        ),
        ...includedForcedTransactionEntries.map(
          (entry): DaEntry => ({
            kind: "forcedTransaction",
            key: entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
            value: entry[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE],
            tx: entry[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR],
          }),
        ),
        ...memberEntries("transitionStep", transitionTraceMembers),
        ...memberEntries("eventToStep", eventToStepMembers),
      ],
    };
  });

/** The kinds whose entry is `[kind, key, value]`. */
export type DaKeyedEntryKind =
  | "withdrawal"
  | "deposit"
  | "transitionStep"
  | "eventToStep";

/** The encoded length of an entry of `kind` whose byte-string fields are
 * `fieldBytes` long, in order. */
const entryBytes = (kind: DaEntryKind, fieldBytes: readonly number[]) =>
  canonicalCborArgumentSize(1 + fieldBytes.length) +
  canonicalCborArgumentSize(DaEntryKind[kind]) +
  fieldBytes.reduce(
    (sum, length) => sum + canonicalCborByteStringSize(length),
    0,
  );

/** The encoded length of an ordinary transaction's entry (kind 0). */
export const daTransactionEntryBytes = (txBytes: number): number =>
  entryBytes("transaction", [txBytes]);

/** The encoded length of a withdrawal, deposit, transition-step or
 * event-to-step entry (kinds 1, 2, 4 and 5). */
export const daKeyedEntryBytes = (
  kind: DaKeyedEntryKind,
  keyBytes: number,
  valueBytes: number,
): number => entryBytes(kind, [keyBytes, valueBytes]);

/** The encoded length of a forced transaction's entry (kind 3). */
export const daForcedTransactionEntryBytes = (
  keyBytes: number,
  valueBytes: number,
  txBytes: number,
): number => entryBytes("forcedTransaction", [keyBytes, valueBytes, txBytes]);
