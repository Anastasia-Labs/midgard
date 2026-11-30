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
import { encodeTransactionRootValue } from "../../mpf/index.js";
import type {
  RetainedEventToStepMember,
  RetainedTransitionTraceMember,
} from "../../mpf/trace-events.js";
import type { RetainedValidationTraceMember } from "../../mpf/validation-trace.js";
import { NodeConfig } from "../../services/config.make-config.js";
import type { Database } from "../../services/index.js";
import type { CommitDaFrameMeasurement } from "../utils/commit-block-planner.commit-scheduler-evidence-key.js";
import {
  DA_PAYLOAD_UPPER_BOUND_HEADER,
  DA_PAYLOAD_UPPER_BOUND_HEADER_HASH,
} from "../utils/commit-block-planner.select-commit-tx-candidates.js";
import { daEntryTupleBytes } from "../utils/commit-da-material.encoding.js";

const daEntry = (key: Buffer, value: Buffer): SDK.DaPayloadEntry => [
  key.toString("hex"),
  value.toString("hex"),
];

export type DaPayloadBlockContent = {
  readonly includedDepositEntries: readonly DepositsDB.Entry[];
  readonly includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
  readonly includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
  readonly processedMempoolTxs: readonly TxTable.EntryWithTimeStamp[];
  readonly transactionRootValues?: ReadonlyMap<string, Buffer>;
  readonly transitionTraceMembers: readonly RetainedTransitionTraceMember[];
  readonly eventToStepMembers: readonly RetainedEventToStepMember[];
  readonly validationTraceMembers: readonly RetainedValidationTraceMember[];
};

/** Exact inner DaPayloadV1 bytes of the block the node submits. */
export const commitDaPayloadForSizing = ({
  headerHash,
  header,
  includedDepositEntries,
  includedForcedTransactionEntries,
  includedWithdrawalEntries,
  processedMempoolTxs,
  transactionRootValues,
  transitionTraceMembers,
  eventToStepMembers,
  validationTraceMembers,
}: DaPayloadBlockContent & {
  readonly headerHash: string;
  readonly header: SDKCore.Header;
}): Effect.Effect<SDK.DaPayload, DatabaseError> =>
  Effect.gen(function* () {
    const transactionSources = yield* Effect.try({
      try: () =>
        processedMempoolTxs.map((entry) => {
          const txId = entry[TxColumns.TX_ID];
          const rootValue =
            transactionRootValues?.get(txId.toString("hex")) ??
            encodeTransactionRootValue(
              entry[TxColumns.TX],
              MIDGARD_CONSENSUS_PROFILE,
            );
          return daEntry(txId, rootValue);
        }),
      catch: (cause) =>
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message: "Failed to derive V1 transaction sources for DA sizing",
          cause,
        }),
    });
    const forcedTransactionPreimages = includedForcedTransactionEntries.map(
      (entry) =>
        daEntry(
          entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
          entry[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR],
        ),
    );
    const withdrawals = yield* Effect.forEach(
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
          : Effect.succeed(
              daEntry(entry[WithdrawalsDB.Columns.ID], Buffer.from(value)),
            );
      },
    );
    const commonBody = {
      header_hash: headerHash,
      withdrawals,
      forced_transactions: includedForcedTransactionEntries.map((entry) =>
        daEntry(
          entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
          entry[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE],
        ),
      ),
      transactions: transactionSources,
      deposits: includedDepositEntries.map((entry) =>
        daEntry(entry[DepositsDB.Columns.ID], entry[DepositsDB.Columns.INFO]),
      ),
      transition_trace: transitionTraceMembers.map((entry) =>
        daEntry(entry.keyCbor, entry.valueCbor),
      ),
      event_to_step: eventToStepMembers.map((entry) =>
        daEntry(entry.keyCbor, entry.valueCbor),
      ),
      validation_trace_witnesses: [],
    };
    return {
      version: SDK.DA_PAYLOAD_VERSION,
      block_body: {
        ...commonBody,
        header,
        transaction_preimages: processedMempoolTxs.map((entry) =>
          daEntry(entry[TxColumns.TX_ID], entry[TxColumns.TX]),
        ),
        forced_transaction_preimages: forcedTransactionPreimages,
        validation_traces: validationTraceMembers.map((entry) =>
          daEntry(entry.keyCbor, entry.valueCbor),
        ),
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
    };
  });

const listDeltaBytes = (count: number, sumTuples: () => bigint): bigint =>
  count === 0 ? 0n : 1n + sumTuples();

const daPayloadInnerBytes = ({
  headerHash,
  header,
  includedDepositEntries,
  includedForcedTransactionEntries,
  includedWithdrawalEntries,
  processedMempoolTxs,
  transactionRootValues,
  transitionTraceMembers,
  eventToStepMembers,
  validationTraceMembers,
}: Parameters<typeof commitDaPayloadForSizing>[0]): Effect.Effect<
  number,
  DatabaseError
> =>
  Effect.gen(function* () {
    let txSourceBytes = 0n;
    let txPreimageBytes = 0n;
    yield* Effect.try({
      try: () => {
        for (const entry of processedMempoolTxs) {
          const txId = entry[TxColumns.TX_ID];
          const txCbor = entry[TxColumns.TX];
          const rootValue =
            transactionRootValues?.get(txId.toString("hex")) ??
            encodeTransactionRootValue(txCbor, MIDGARD_CONSENSUS_PROFILE);
          txSourceBytes += daEntryTupleBytes(txId, rootValue);
          txPreimageBytes += daEntryTupleBytes(txId, txCbor);
        }
      },
      catch: (cause) =>
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message: "Failed to derive V1 transaction sources for DA sizing",
          cause,
        }),
    });
    let withdrawalBytes = 0n;
    for (const entry of includedWithdrawalEntries) {
      const value = entry[WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO];
      if (value === null) {
        return yield* Effect.fail(
          new DatabaseError({
            table: PendingBlockFinalizationsDB.tableName,
            message: "Cannot size DA payload for an unclassified withdrawal",
            cause: `withdrawal_event_id=${entry[WithdrawalsDB.Columns.ID].toString("hex")}`,
          }),
        );
      }
      withdrawalBytes += daEntryTupleBytes(
        entry[WithdrawalsDB.Columns.ID],
        value,
      );
    }
    const baseBytes = BigInt(
      SDK.daPayloadEncodedSize({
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
      }),
    );
    const total =
      baseBytes +
      listDeltaBytes(includedWithdrawalEntries.length, () => withdrawalBytes) +
      listDeltaBytes(includedForcedTransactionEntries.length, () => {
        let sum = 0n;
        for (const entry of includedForcedTransactionEntries) {
          sum += daEntryTupleBytes(
            entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
            entry[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE],
          );
        }
        return sum;
      }) +
      listDeltaBytes(processedMempoolTxs.length, () => txSourceBytes) +
      listDeltaBytes(processedMempoolTxs.length, () => txPreimageBytes) +
      listDeltaBytes(includedForcedTransactionEntries.length, () => {
        let sum = 0n;
        for (const entry of includedForcedTransactionEntries) {
          sum += daEntryTupleBytes(
            entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
            entry[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR],
          );
        }
        return sum;
      }) +
      listDeltaBytes(includedDepositEntries.length, () => {
        let sum = 0n;
        for (const entry of includedDepositEntries) {
          sum += daEntryTupleBytes(
            entry[DepositsDB.Columns.ID],
            entry[DepositsDB.Columns.INFO],
          );
        }
        return sum;
      }) +
      listDeltaBytes(transitionTraceMembers.length, () => {
        let sum = 0n;
        for (const entry of transitionTraceMembers) {
          sum += daEntryTupleBytes(entry.keyCbor, entry.valueCbor);
        }
        return sum;
      }) +
      listDeltaBytes(eventToStepMembers.length, () => {
        let sum = 0n;
        for (const entry of eventToStepMembers) {
          sum += daEntryTupleBytes(entry.keyCbor, entry.valueCbor);
        }
        return sum;
      }) +
      listDeltaBytes(validationTraceMembers.length, () => {
        let sum = 0n;
        for (const entry of validationTraceMembers) {
          sum += daEntryTupleBytes(entry.keyCbor, entry.valueCbor);
        }
        return sum;
      });
    return Number(total);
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
    const encodedBytes = yield* daPayloadInnerBytes({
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
 * Measures a built block before its header exists: the same content the
 * pre-submit check sizes, under the longest-encoding header, so a block this
 * admits is admitted there. Content the submit path would refuse for another
 * reason is left unmeasured, to be refused by that path as before.
 */
export const measureCommitDaPayloadUpperBound = (
  content: DaPayloadBlockContent,
): Effect.Effect<CommitDaFrameMeasurement | undefined, never, Database> =>
  Effect.gen(function* () {
    const w = content.includedWithdrawalEntries.length;
    const f = content.includedForcedTransactionEntries.length;
    const n = content.processedMempoolTxs.length;
    const d = content.includedDepositEntries.length;
    const events = w + f + n + d;
    return {
      innerBytesUpperBound: yield* daPayloadInnerBytes({
        ...content,
        headerHash: DA_PAYLOAD_UPPER_BOUND_HEADER_HASH,
        header: {
          ...DA_PAYLOAD_UPPER_BOUND_HEADER,
          withdrawalCount: BigInt(w),
          forcedTransactionCount: BigInt(f),
          l2TransactionCount: BigInt(n),
          depositCount: BigInt(d),
          totalEventCount: BigInt(events),
          transitionStepCount: BigInt(events),
          validationTraceCount: BigInt(f + n),
        },
      }),
      acceptedTxCount: n,
    };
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
