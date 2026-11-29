import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import {
  daPayloadFramePressureStage,
  maxDaPayloadInnerBytes,
  projectDaPayloadSizes,
} from "@al-ft/midgard-core/da-payload-sizing";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/da";
import { Effect } from "effect";

import {
  DepositsDB,
  ForcedTransactionsDB,
  PendingBlockFinalizationsDB,
  TxUtils as TxTable,
  WithdrawalsDB,
} from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import { Columns as TxColumns } from "../../database/utils/tx.js";
import type {
  RetainedEventToStepMember,
  RetainedTransitionTraceMember,
} from "../../mpf/trace-events.js";
import { transactionRootValue } from "../../mpf/transaction-root-value.js";
import type { RetainedValidationTraceMember } from "../../mpf/validation-trace.js";
import { NodeConfig } from "../../services/config.make-config.js";
import type { CommitDaFrameMeasurement } from "../utils/commit-block-planner.commit-scheduler-evidence-key.js";
import {
  DA_PAYLOAD_UPPER_BOUND_HEADER,
  DA_PAYLOAD_UPPER_BOUND_HEADER_HASH,
} from "../utils/commit-block-planner.select-commit-tx-candidates.js";

export type DaPayloadBlockContent = {
  readonly includedDepositEntries: readonly DepositsDB.Entry[];
  readonly includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
  readonly includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
  readonly processedMempoolTxs: readonly TxTable.EntryWithTimeStamp[];
  readonly transitionTraceMembers: readonly RetainedTransitionTraceMember[];
  readonly eventToStepMembers: readonly RetainedEventToStepMember[];
  readonly validationTraceMembers: readonly RetainedValidationTraceMember[];
};

const entriesSize = <Row>(
  rows: readonly Row[],
  key: (row: Row) => Uint8Array,
  value: (row: Row) => Uint8Array,
): SDK.DaPayloadEntrySizeAggregate => {
  let encodedTupleBytes = 0;
  for (const row of rows) {
    encodedTupleBytes += SDK.daPayloadEntryEncodedSizeOfByteLengths(
      key(row).length,
      value(row).length,
    );
  }
  return { entryCount: rows.length, encodedTupleBytes };
};

/** Exact inner DaPayloadV1 size of the block the node submits, from the byte
 * lengths of its entries. */
export const commitDaPayloadInnerBytes = ({
  headerHash,
  header,
  includedDepositEntries,
  includedForcedTransactionEntries,
  includedWithdrawalEntries,
  processedMempoolTxs,
  transitionTraceMembers,
  eventToStepMembers,
  validationTraceMembers,
}: DaPayloadBlockContent & {
  readonly headerHash: string;
  readonly header: SDKCore.Header;
}): Effect.Effect<number, DatabaseError> =>
  Effect.gen(function* () {
    const transactions = yield* Effect.try({
      try: () =>
        entriesSize(
          processedMempoolTxs,
          (entry) => entry[TxColumns.TX_ID],
          (entry) =>
            transactionRootValue(
              entry[TxColumns.TX],
              MIDGARD_CONSENSUS_PROFILE,
            ),
        ),
      catch: (cause) =>
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message: "Failed to derive V1 transaction sources for DA sizing",
          cause,
        }),
    });
    const withdrawalValues = yield* Effect.forEach(
      includedWithdrawalEntries,
      (entry) => {
        const value = entry[WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO];
        return value === null
          ? Effect.fail(
              new DatabaseError({
                table: PendingBlockFinalizationsDB.tableName,
                message:
                  "Cannot size DA payload for an unclassified withdrawal",
                cause: `withdrawal_event_id=${entry[
                  WithdrawalsDB.Columns.ID
                ].toString("hex")}`,
              }),
            )
          : Effect.succeed({ id: entry[WithdrawalsDB.Columns.ID], value });
      },
    );
    const memberSize = (
      members: readonly {
        readonly keyCbor: Uint8Array;
        readonly valueCbor: Uint8Array;
      }[],
    ) =>
      entriesSize(
        members,
        (member) => member.keyCbor,
        (member) => member.valueCbor,
      );
    return SDK.daPayloadEncodedSizeFromEntryAggregates(
      {
        version: SDK.DA_PAYLOAD_VERSION,
        block_body: {
          header_hash: headerHash,
          header,
          withdrawals: [],
          forced_transactions: [],
          transactions: [],
          transaction_preimages: [],
          forced_transaction_preimages: [],
          deposits: [],
          transition_trace: [],
          event_to_step: [],
          validation_traces: [],
          validation_trace_witnesses: [],
          counts: {
            withdrawalCount: header.withdrawalCount,
            forcedTransactionCount: header.forcedTransactionCount,
            l2TransactionCount: header.l2TransactionCount,
            depositCount: header.depositCount,
            totalEventCount: header.totalEventCount,
            transitionStepCount: header.transitionStepCount,
            validationTraceCount: header.validationTraceCount,
          },
        },
      },
      {
        withdrawals: entriesSize(
          withdrawalValues,
          (entry) => entry.id,
          (entry) => entry.value,
        ),
        forced_transactions: entriesSize(
          includedForcedTransactionEntries,
          (entry) => entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
          (entry) => entry[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE],
        ),
        transactions,
        transaction_preimages: entriesSize(
          processedMempoolTxs,
          (entry) => entry[TxColumns.TX_ID],
          (entry) => entry[TxColumns.TX],
        ),
        forced_transaction_preimages: entriesSize(
          includedForcedTransactionEntries,
          (entry) => entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
          (entry) => entry[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR],
        ),
        deposits: entriesSize(
          includedDepositEntries,
          (entry) => entry[DepositsDB.Columns.ID],
          (entry) => entry[DepositsDB.Columns.INFO],
        ),
        transition_trace: memberSize(transitionTraceMembers),
        event_to_step: memberSize(eventToStepMembers),
        validation_traces: memberSize(validationTraceMembers),
      },
    );
  });

export const DA_FRAME_REFUSAL_MESSAGE =
  "Refusing to prepare or submit a block whose DA payload cannot fit the V1 submit frame";

export const assertPreSubmitDaPayloadSize = ({
  headerHash,
  header,
  ...content
}: DaPayloadBlockContent & {
  readonly headerHash: string;
  readonly header: SDKCore.Header;
}): Effect.Effect<number, DatabaseError, NodeConfig> =>
  Effect.gen(function* () {
    const envelopeMode = (yield* NodeConfig).MIDGARD_DA_PAYLOAD_ENVELOPE;
    const encodedBytes = yield* commitDaPayloadInnerBytes({
      headerHash,
      header,
      ...content,
    });
    const projection = projectDaPayloadSizes(encodedBytes, envelopeMode);
    const effectiveInnerLimit = maxDaPayloadInnerBytes(envelopeMode);
    const utilisation = (encodedBytes / effectiveInnerLimit).toFixed(4);
    const exceedsFrame = (innerBytes: number): boolean => {
      const sizes = projectDaPayloadSizes(innerBytes, envelopeMode);
      return (
        innerBytes > effectiveInnerLimit ||
        sizes.storedBytesUpperBound > DA_TRANSPORT_LIMITS.maxPayloadBytes ||
        sizes.requestBytesUpperBound > DA_TRANSPORT_LIMITS.maxPayloadBytes
      );
    };
    if (exceedsFrame(encodedBytes)) {
      return yield* Effect.fail(
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message: DA_FRAME_REFUSAL_MESSAGE,
          cause: `header_hash=${headerHash},envelope_mode=${envelopeMode},inner_bytes=${encodedBytes.toString()},stored_bytes_upper_bound=${projection.storedBytesUpperBound.toString()},request_bytes_upper_bound=${projection.requestBytesUpperBound.toString()},effective_inner_limit=${effectiveInnerLimit.toString()},max_frame_bytes=${DA_TRANSPORT_LIMITS.maxPayloadBytes.toString()},frame_utilisation=${utilisation}`,
        }),
      );
    }
    yield* Effect.logInfo(
      `da_payload_pre_submit_inner_bytes=${encodedBytes.toString()} da_payload_stored_bytes_upper_bound=${projection.storedBytesUpperBound.toString()} da_payload_request_bytes_upper_bound=${projection.requestBytesUpperBound.toString()} da_payload_effective_inner_limit=${effectiveInnerLimit.toString()} da_payload_envelope_mode=${envelopeMode} da_payload_frame_limit_bytes=${DA_TRANSPORT_LIMITS.maxPayloadBytes.toString()} da_payload_frame_utilisation=${utilisation}`,
    );
    const pressureStage = daPayloadFramePressureStage(
      encodedBytes,
      effectiveInnerLimit,
    );
    if (pressureStage > 0) {
      const headroomBytes = effectiveInnerLimit - encodedBytes;
      yield* Effect.logWarning(
        `da_payload_frame_pressure=high header_hash=${headerHash} da_payload_frame_utilisation=${utilisation} da_payload_pressure_stage_percent=${pressureStage.toString()} da_payload_pre_submit_inner_bytes=${encodedBytes.toString()} da_payload_effective_inner_limit=${effectiveInnerLimit.toString()} da_payload_headroom_bytes=${headroomBytes.toString()}`,
      );
    }
    return encodedBytes;
  });

/**
 * Sizes a built block before its header exists: the content the pre-submit
 * check sizes, with the block's own counts under the longest encoding of
 * every other header field, so a block this admits is admitted there. Content
 * the submit path would refuse for another reason is left unmeasured, to be
 * refused by that path as before.
 */
export const measureCommitDaPayloadUpperBound = (
  content: DaPayloadBlockContent,
): Effect.Effect<CommitDaFrameMeasurement | undefined> =>
  Effect.gen(function* () {
    const withdrawals = content.includedWithdrawalEntries.length;
    const forced = content.includedForcedTransactionEntries.length;
    const txs = content.processedMempoolTxs.length;
    const deposits = content.includedDepositEntries.length;
    const events = BigInt(withdrawals + forced + txs + deposits);
    const innerBytesUpperBound = yield* commitDaPayloadInnerBytes({
      ...content,
      headerHash: DA_PAYLOAD_UPPER_BOUND_HEADER_HASH,
      header: {
        ...DA_PAYLOAD_UPPER_BOUND_HEADER,
        withdrawalCount: BigInt(withdrawals),
        forcedTransactionCount: BigInt(forced),
        l2TransactionCount: BigInt(txs),
        depositCount: BigInt(deposits),
        totalEventCount: events,
        transitionStepCount: events,
        validationTraceCount: BigInt(forced + txs),
      },
    });
    return { innerBytesUpperBound, acceptedTxCount: txs };
  }).pipe(
    Effect.catchAll((cause) =>
      Effect.as(
        Effect.logWarning(
          `commit_da_frame_measurement=unavailable cause=${formatUnknownError(cause)}`,
        ),
        undefined,
      ),
    ),
  );

export const assertCommitInputsWithinBlockEndTime = ({
  blockEndTimeMs,
  processedMempoolTxs = [],
  includedDepositEntries,
  includedForcedTransactionEntries,
  includedWithdrawalEntries,
}: {
  readonly blockEndTimeMs: number;
  readonly processedMempoolTxs?: readonly TxTable.EntryWithTimeStamp[];
  readonly includedDepositEntries: readonly DepositsDB.Entry[];
  readonly includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
  readonly includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
}): Effect.Effect<void, DatabaseError> =>
  Effect.gen(function* () {
    const violations = [
      ...processedMempoolTxs
        .filter(
          (entry) => entry[TxColumns.TIMESTAMPTZ].getTime() > blockEndTimeMs,
        )
        .map(
          (entry) =>
            `tx:${entry[TxColumns.TX_ID].toString("hex")}@${entry[
              TxColumns.TIMESTAMPTZ
            ].toISOString()}`,
        ),
      ...includedDepositEntries
        .filter(
          (entry) =>
            entry[DepositsDB.Columns.INCLUSION_TIME].getTime() > blockEndTimeMs,
        )
        .map(
          (entry) =>
            `deposit:${entry[DepositsDB.Columns.ID].toString("hex")}@${entry[
              DepositsDB.Columns.INCLUSION_TIME
            ].toISOString()}`,
        ),
      ...includedForcedTransactionEntries
        .filter(
          (entry) =>
            entry[ForcedTransactionsDB.Columns.INCLUSION_TIME].getTime() >
            blockEndTimeMs,
        )
        .map(
          (entry) =>
            `forced:${entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString(
              "hex",
            )}@${entry[
              ForcedTransactionsDB.Columns.INCLUSION_TIME
            ].toISOString()}`,
        ),
      ...includedWithdrawalEntries
        .filter(
          (entry) =>
            entry[WithdrawalsDB.Columns.INCLUSION_TIME].getTime() >
            blockEndTimeMs,
        )
        .map(
          (entry) =>
            `withdrawal:${entry[WithdrawalsDB.Columns.ID].toString(
              "hex",
            )}@${entry[WithdrawalsDB.Columns.INCLUSION_TIME].toISOString()}`,
        ),
    ];
    if (violations.length > 0) {
      return yield* Effect.fail(
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message:
            "Refusing to prepare a pending commit journal with inputs after the block end-time",
          cause: `block_end_time_ms=${blockEndTimeMs.toString()},violations=${violations.join(",")}`,
        }),
      );
    }
  });
