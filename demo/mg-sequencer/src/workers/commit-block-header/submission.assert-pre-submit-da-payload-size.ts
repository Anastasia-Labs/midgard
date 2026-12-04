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

import { resolveSequencerDaPublisher } from "../../da/da-backend.js";
import {
  DepositsDB,
  ForcedTransactionsDB,
  PendingBlockFinalizationsDB,
  TxUtils as TxTable,
  WithdrawalsDB,
} from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import { Columns as TxColumns } from "../../database/utils/tx.js";
import { encodeTransactionRootValue } from "../../mpf/ledger-hydration.js";
import type {
  RetainedEventToStepMember,
  RetainedTransitionTraceMember,
} from "../../mpf/trace-events.js";
import type { RetainedValidationTraceMember } from "../../mpf/validation-trace.js";
import { NodeConfig } from "../../services/config.make-config.js";
import { Lucid } from "../../services/lucid.js";
import type { ContractDeploymentIdentityValue } from "../../services/midgard-contracts.load-reference-script-auth-validator.js";
import type { CommitDaFrameMeasurement } from "../utils/commit-block-planner.commit-scheduler-evidence-key.js";
import {
  DA_PAYLOAD_UPPER_BOUND_HEADER,
  DA_PAYLOAD_UPPER_BOUND_HEADER_HASH,
} from "../utils/commit-block-planner.select-commit-tx-candidates.js";
import type { PrepareDaCommitProofFn } from "./build-unsigned-tx.types.js";
import {
  assembleDaPayload,
  type DaPayloadSection,
  type DaPayloadSections,
  encodeStoredDaPayload,
} from "./da-payload.build-da-payload-insert.js";
import type { PayloadCountSet } from "./da-payload.compute-da-payload-roots.js";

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

/** A block header and its DA payload sections. */
type SizedBlock = {
  readonly headerHash: string;
  readonly header: SDKCore.Header;
  readonly sections: DaPayloadSections;
};

/**
 * The entries of each DA payload section of the block the node submits,
 * from its content in memory (its transactions' root values are the ones
 * the block's roots were built from).
 */
export const commitDaPayloadSections = ({
  includedDepositEntries,
  includedForcedTransactionEntries,
  includedWithdrawalEntries,
  processedMempoolTxs,
  transactionRootValues,
  transitionTraceMembers,
  eventToStepMembers,
  validationTraceMembers,
}: DaPayloadBlockContent): Effect.Effect<DaPayloadSections, DatabaseError> =>
  Effect.gen(function* () {
    const transactions = yield* Effect.try({
      try: () =>
        processedMempoolTxs.map((entry) => {
          const txId = entry[TxColumns.TX_ID];
          return [
            txId,
            transactionRootValues?.get(txId.toString("hex")) ??
              encodeTransactionRootValue(entry[TxColumns.TX]),
          ] as const;
        }),
      catch: (cause) =>
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message: "Failed to derive V1 transaction sources for the DA payload",
          cause,
        }),
    });
    const withdrawals = yield* Effect.forEach(
      includedWithdrawalEntries,
      (entry) => {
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
          : Effect.succeed([entry[WithdrawalsDB.Columns.ID], value] as const);
      },
    );
    const members = (
      retained: readonly {
        readonly keyCbor: Buffer;
        readonly valueCbor: Buffer;
      }[],
    ): DaPayloadSection =>
      retained.map((member) => [member.keyCbor, member.valueCbor] as const);
    return {
      withdrawals,
      forcedTransactions: includedForcedTransactionEntries.map(
        (entry) =>
          [
            entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
            entry[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE],
          ] as const,
      ),
      transactions,
      transactionPreimages: processedMempoolTxs.map(
        (entry) => [entry[TxColumns.TX_ID], entry[TxColumns.TX]] as const,
      ),
      forcedTransactionPreimages: includedForcedTransactionEntries.map(
        (entry) =>
          [
            entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
            entry[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR],
          ] as const,
      ),
      deposits: includedDepositEntries.map(
        (entry) =>
          [
            entry[DepositsDB.Columns.ID],
            entry[DepositsDB.Columns.INFO],
          ] as const,
      ),
      transitionTrace: members(transitionTraceMembers),
      eventToStep: members(eventToStepMembers),
      validationTraces: members(validationTraceMembers),
    };
  });

/**
 * The DA payload of the block the node submits, as stored and published,
 * from the sections its frame check sized. The journal keeps it until the
 * block lands (`PrepareInput.daPayloadCbor`).
 */
export const commitDaPayloadCbor = ({
  headerHash,
  header,
  counts,
  sections,
}: SizedBlock & {
  readonly counts: PayloadCountSet;
}): Effect.Effect<Buffer, DatabaseError, NodeConfig> =>
  encodeStoredDaPayload(
    assembleDaPayload({ headerHash, header, counts, sections }),
  );

/** Encoded size of one section's entry list. */
const sectionBytes = (section: DaPayloadSection): number => {
  if (section.length === 0) return 1;
  let size = 2;
  for (const [key, value] of section)
    size += SDK.daPayloadEntryBytesEncodedSize(key.length, value.length);
  return size;
};

/** Exact inner DaPayloadV1 size of the block the node submits, from the byte
 * lengths of its entries. */
const commitDaPayloadInnerBytes = ({
  headerHash,
  header,
  sections,
}: SizedBlock): number =>
  SDK.daPayloadEncodedSizeFromSectionBytes({
    version: SDK.DA_PAYLOAD_VERSION,
    header_hash: headerHash,
    header,
    withdrawalsBytes: sectionBytes(sections.withdrawals),
    forcedTransactionsBytes: sectionBytes(sections.forcedTransactions),
    transactionsBytes: sectionBytes(sections.transactions),
    transactionPreimagesBytes: sectionBytes(sections.transactionPreimages),
    forcedTransactionPreimagesBytes: sectionBytes(
      sections.forcedTransactionPreimages,
    ),
    depositsBytes: sectionBytes(sections.deposits),
    transitionTraceBytes: sectionBytes(sections.transitionTrace),
    eventToStepBytes: sectionBytes(sections.eventToStep),
    validationTracesBytes: sectionBytes(sections.validationTraces),
    counts: {
      withdrawalCount: header.withdrawalCount,
      forcedTransactionCount: header.forcedTransactionCount,
      l2TransactionCount: header.l2TransactionCount,
      depositCount: header.depositCount,
      totalEventCount: header.totalEventCount,
      transitionStepCount: header.transitionStepCount,
      validationTraceCount: header.validationTraceCount,
    },
  });

export const DA_FRAME_REFUSAL_MESSAGE =
  "Refusing to prepare or submit a block whose DA payload cannot fit the V1 submit frame";

export const assertPreSubmitDaPayloadSize = (
  block: SizedBlock,
): Effect.Effect<number, DatabaseError, NodeConfig> =>
  Effect.gen(function* () {
    const { headerHash } = block;
    const envelopeMode = (yield* NodeConfig).MIDGARD_DA_PAYLOAD_ENVELOPE;
    const encodedBytes = commitDaPayloadInnerBytes(block);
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
    const innerBytesUpperBound = commitDaPayloadInnerBytes({
      sections: yield* commitDaPayloadSections(content),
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

/** Encodes a block's canonical DA payload envelope and publishes its pre-commit DA proof. */
export const publishCommitDaPayload = (input: {
  readonly contracts: Pick<
    SDKCore.MidgardValidators,
    "daParamsGovernor" | "daBondPool" | "daVerifier"
  >;
  readonly deploymentIdentity?: ContractDeploymentIdentityValue;
  readonly hubOraclePolicyId?: string;
  readonly headerHash: string;
  readonly header: SDKCore.Header;
  readonly counts: PayloadCountSet;
  readonly sections: DaPayloadSections;
}): Effect.Effect<
  {
    readonly daCommitProof: SDKCore.DaCommitProof;
    readonly daPayloadCbor: Buffer;
  },
  DatabaseError,
  Lucid | NodeConfig
> =>
  Effect.gen(function* () {
    const lucid = yield* Lucid;
    const daPayloadCbor = yield* commitDaPayloadCbor({
      headerHash: input.headerHash,
      header: input.header,
      counts: input.counts,
      sections: input.sections,
    });
    const daPublisher = yield* Effect.tryPromise({
      try: () =>
        resolveSequencerDaPublisher({
          contracts: input.contracts,
          ...(input.deploymentIdentity === undefined
            ? {}
            : { deploymentIdentity: input.deploymentIdentity }),
          ...(input.hubOraclePolicyId === undefined
            ? {}
            : { hubOraclePolicyId: input.hubOraclePolicyId }),
          lucid: lucid.api,
        }),
      catch: (cause) =>
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message: "Failed to resolve DA publisher before commit",
          cause,
        }),
    });
    const daCommitProof = yield* Effect.tryPromise({
      try: () =>
        daPublisher.publish({
          headerHash: input.headerHash,
          payloadEnvelopeCbor: daPayloadCbor,
        }),
      catch: (cause) =>
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message: "Failed to publish DA payload before L1 commit",
          cause,
        }),
    });
    return { daCommitProof, daPayloadCbor };
  });

export const makePrepareDaCommitProof =
  <FrameErr = never, FrameR = never, HookErr = never>(input: {
    readonly contracts: SDKCore.MidgardValidators;
    readonly deploymentIdentity?: ContractDeploymentIdentityValue;
    readonly hubOraclePolicyId?: string;
    readonly sections: DaPayloadSections;
    readonly counts: PayloadCountSet;
    readonly processedMempoolTxs?: readonly TxTable.EntryWithTimeStamp[];
    readonly includedDepositEntries: readonly DepositsDB.Entry[];
    readonly includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
    readonly includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
    readonly afterDaFrameAccepted?: Effect.Effect<void, HookErr>;
    readonly onDaFrameRefusal?: (
      error: DatabaseError,
    ) => Effect.Effect<never, DatabaseError | FrameErr, FrameR>;
  }): PrepareDaCommitProofFn<
    DatabaseError | FrameErr | HookErr,
    Lucid | NodeConfig | FrameR
  > =>
  ({ headerHash, header, blockEndTimeMs }) =>
    Effect.gen(function* () {
      const frameCheck = assertPreSubmitDaPayloadSize({
        headerHash,
        header,
        sections: input.sections,
      });
      yield* input.onDaFrameRefusal === undefined
        ? frameCheck
        : frameCheck.pipe(
            Effect.catchTag("DatabaseError", input.onDaFrameRefusal),
          );
      if (input.afterDaFrameAccepted !== undefined) {
        yield* input.afterDaFrameAccepted;
      }
      yield* assertCommitInputsWithinBlockEndTime({
        blockEndTimeMs,
        ...(input.processedMempoolTxs === undefined
          ? {}
          : { processedMempoolTxs: input.processedMempoolTxs }),
        includedDepositEntries: input.includedDepositEntries,
        includedForcedTransactionEntries:
          input.includedForcedTransactionEntries,
        includedWithdrawalEntries: input.includedWithdrawalEntries,
      });
      return yield* publishCommitDaPayload({
        contracts: input.contracts,
        ...(input.deploymentIdentity === undefined
          ? {}
          : { deploymentIdentity: input.deploymentIdentity }),
        ...(input.hubOraclePolicyId === undefined
          ? {}
          : { hubOraclePolicyId: input.hubOraclePolicyId }),
        headerHash,
        header,
        counts: input.counts,
        sections: input.sections,
      });
    });
