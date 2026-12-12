/**
 * A block's DA content as the DA client takes it at seal, and what each
 * entry weighs before it is built.
 *
 * The content is the block's ordinary transactions, each with its id and
 * bytes, followed by withdrawals, deposits, forced transactions and the
 * trace. A forced transaction's bytes travel once,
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
import type { SubmitTxBackedCommitInput } from "../commit-block-header/submission.tx-backed-input.js";

export type DaPayloadBlockContent = Pick<
  SubmitTxBackedCommitInput,
  | "includedDepositEntries"
  | "includedForcedTransactionEntries"
  | "includedWithdrawalEntries"
  | "processedMempoolTxs"
  | "transitionTraceMembers"
  | "eventToStepMembers"
>;

export type CommitDaEntries = Pick<
  DaBlobClientBlock,
  "transactions" | "entries"
>;

export const selectedDaTransactions = (
  rows: DaPayloadBlockContent["processedMempoolTxs"],
) =>
  rows.map((entry) => ({
    id: entry[TxColumns.TX_ID],
    bytes: entry[TxColumns.TX],
  }));

/** Put the repeated event id next to its transition, within zstd's window.
 * Native execution emits pairs in step order. Retained data can arrive in
 * event-key order, so use the recorded step index for that case. */
export const pairedTraceEntries = (
  steps: DaPayloadBlockContent["transitionTraceMembers"],
  events: DaPayloadBlockContent["eventToStepMembers"],
): DaEntry[] => {
  const aligned = events.every(
    (event, i) => event.value.step_index === steps[i]?.stepIndex,
  );
  const byStep = aligned
    ? undefined
    : new Map(events.map((event) => [event.value.step_index, event]));
  const entries: DaEntry[] = [];
  for (const [index, step] of steps.entries()) {
    entries.push({
      kind: "transitionStep",
      key: step.keyCbor,
      value: step.valueCbor,
    });
    const event =
      byStep === undefined ? events[index] : byStep.get(step.stepIndex);
    if (event !== undefined)
      entries.push({
        kind: "eventToStep",
        key: event.keyCbor,
        value: event.valueCbor,
      });
  }
  // Preserve unpaired entries so the committee still checks the entire input.
  if (entries.length !== steps.length + events.length) {
    return [
      ...steps.map(
        (step): DaEntry => ({
          kind: "transitionStep",
          key: step.keyCbor,
          value: step.valueCbor,
        }),
      ),
      ...events.map(
        (event): DaEntry => ({
          kind: "eventToStep",
          key: event.keyCbor,
          value: event.valueCbor,
        }),
      ),
    ];
  }
  return entries;
};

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
      transactions: selectedDaTransactions(processedMempoolTxs),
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
        ...pairedTraceEntries(transitionTraceMembers, eventToStepMembers),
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

/** Entries of a complete block for backends without early transaction offers. */
export function* allCommitDaEntries(
  content: CommitDaEntries,
): Generator<DaEntry> {
  for (const transaction of content.transactions) {
    yield { kind: "transaction", tx: transaction.bytes };
  }
  yield* content.entries;
}

/** Sum of encoded entries, independent of how the producer cuts its blobs. */
export const commitDaEntryBytes = (content: CommitDaEntries): number => {
  let total = 0;
  for (const { bytes } of content.transactions)
    total += daTransactionEntryBytes(bytes.length);
  for (const entry of content.entries) {
    total +=
      entry.kind === "transaction"
        ? daTransactionEntryBytes(entry.tx.length)
        : entry.kind === "forcedTransaction"
          ? daForcedTransactionEntryBytes(
              entry.key.length,
              entry.value.length,
              entry.tx.length,
            )
          : daKeyedEntryBytes(entry.kind, entry.key.length, entry.value.length);
  }
  return total;
};
