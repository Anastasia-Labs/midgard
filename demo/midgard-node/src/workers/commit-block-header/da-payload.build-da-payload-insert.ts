import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { encodeTransactionRootValue } from "@al-ft/midgard-fault-proofs/block-replay";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/da";
import { Duration, Effect, Metric } from "effect";

import {
  DaPayloadsDB,
  ForcedTransactionsDB,
  PendingBlockFinalizationsDB,
} from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import type { MpfError } from "../../mpf/errors.js";
import { NodeConfig } from "../../services/config.js";
import {
  bufferEntry,
  computeDaPayloadRoots,
  daPayloadBytesEnvelopeGauge,
  daPayloadBytesUncompressedGauge,
  daPayloadCompressDurationTimer,
  daPayloadCompressionRatioGauge,
  expectedCounts,
  type PayloadCountSet,
  sortedEntries,
} from "./da-payload.compute-da-payload-roots.js";
import {
  decodeHeader,
  verifyPayloadCommitments,
} from "./da-payload.verify-payload-commitments.js";

/** The entries of one DA payload section, by key and value. */
export type DaPayloadSection = readonly (readonly [
  key: Buffer,
  value: Buffer,
])[];

export type DaPayloadSections = {
  readonly withdrawals: DaPayloadSection;
  readonly forcedTransactions: DaPayloadSection;
  readonly transactions: DaPayloadSection;
  readonly transactionPreimages: DaPayloadSection;
  readonly forcedTransactionPreimages: DaPayloadSection;
  readonly deposits: DaPayloadSection;
  readonly transitionTrace: DaPayloadSection;
  readonly eventToStep: DaPayloadSection;
  readonly validationTraces: DaPayloadSection;
};

const payloadEntries = (section: DaPayloadSection): SDK.DaPayloadEntry[] =>
  sortedEntries(section.map(([key, value]) => bufferEntry(key, value)));

/** The DA payload of the block `header`, from its sections' entries. */
export const assembleDaPayload = ({
  headerHash,
  header,
  counts,
  sections,
}: {
  readonly headerHash: string;
  readonly header: SDKCore.Header;
  readonly counts: PayloadCountSet;
  readonly sections: DaPayloadSections;
}): SDK.DaPayload => ({
  version: SDK.DA_PAYLOAD_VERSION,
  block_body: {
    header_hash: headerHash,
    header,
    withdrawals: payloadEntries(sections.withdrawals),
    forced_transactions: payloadEntries(sections.forcedTransactions),
    transactions: payloadEntries(sections.transactions),
    deposits: payloadEntries(sections.deposits),
    transition_trace: payloadEntries(sections.transitionTrace),
    event_to_step: payloadEntries(sections.eventToStep),
    validation_trace_witnesses: [],
    transaction_preimages: payloadEntries(sections.transactionPreimages),
    forced_transaction_preimages: payloadEntries(
      sections.forcedTransactionPreimages,
    ),
    validation_traces: payloadEntries(sections.validationTraces),
    counts,
  },
});

/** The bytes the node stores and publishes for `payload`: its canonical
 * encoding in the configured envelope. */
export const encodeStoredDaPayload = (
  payload: SDK.DaPayload,
): Effect.Effect<Buffer, DatabaseError, NodeConfig> =>
  Effect.gen(function* () {
    const innerPayloadCbor = SDK.encodeDaPayload(payload);
    const nodeConfig = yield* NodeConfig;
    const compressionStartedAt = Date.now();
    const payloadCbor = yield* Effect.tryPromise({
      try: () =>
        wrapDaPayload(innerPayloadCbor, {
          mode: nodeConfig.MIDGARD_DA_PAYLOAD_ENVELOPE,
          zstdLevel: nodeConfig.MIDGARD_DA_ZSTD_LEVEL,
        }),
      catch: (cause) =>
        new DatabaseError({
          table: DaPayloadsDB.tableName,
          message: "Failed to encode canonical V1 DA payload envelope",
          cause,
        }),
    });
    yield* daPayloadBytesUncompressedGauge(
      Effect.succeed(innerPayloadCbor.length),
    );
    yield* daPayloadBytesEnvelopeGauge(Effect.succeed(payloadCbor.length));
    yield* daPayloadCompressionRatioGauge(
      Effect.succeed(innerPayloadCbor.length / payloadCbor.length),
    );
    yield* Metric.update(
      daPayloadCompressDurationTimer,
      Duration.millis(Date.now() - compressionStartedAt),
    );
    return payloadCbor;
  });

const memberSection = (
  members: readonly PendingBlockFinalizationsDB.MemberRecord[],
): DaPayloadSection =>
  members.map(
    (member) =>
      [
        member[PendingBlockFinalizationsDB.MemberColumns.MEMBER_ID],
        member[PendingBlockFinalizationsDB.MemberColumns.PAYLOAD_CBOR],
      ] as const,
  );

/**
 * The DA payload row of the block a journal describes, rebuilt from the
 * journal's members and checked against the header's commitments. A journal
 * the commit worker prepared stores its payload already built
 * (`PendingBlockFinalizationsDB.landPreparedDaPayload`); this is for a
 * journal without one.
 */
export const buildDaPayloadInsert = ({
  record,
}: {
  readonly record: PendingBlockFinalizationsDB.Record;
}): Effect.Effect<
  DaPayloadsDB.InsertInput,
  DatabaseError | MpfError,
  NodeConfig
> =>
  Effect.gen(function* () {
    const header = yield* decodeHeader(record);
    const counts = expectedCounts(record);
    const profileId =
      record[PendingBlockFinalizationsDB.Columns.CONSENSUS_PROFILE_ID];
    if (profileId !== MIDGARD_CONSENSUS_PROFILE.profileId) {
      return yield* Effect.fail(
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message:
            "Refusing to build DA payload for an unknown consensus profile",
          cause: `profile=${String(profileId)}`,
        }),
      );
    }
    const forcedMembers = yield* Effect.try({
      try: () =>
        record.forcedTransactionMembers.map((member) => ({
          key: Buffer.from(
            member[PendingBlockFinalizationsDB.MemberColumns.MEMBER_ID],
          ),
          ...ForcedTransactionsDB.decodeForcedTransactionJournalMember(
            member[PendingBlockFinalizationsDB.MemberColumns.PAYLOAD_CBOR],
          ),
        })),
      catch: (cause) =>
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message:
            "Refusing to build V1 DA from a non-canonical ForcedTransactionJournalMemberV1",
          cause,
        }),
    });
    const payload = assembleDaPayload({
      headerHash:
        record[PendingBlockFinalizationsDB.Columns.HEADER_HASH].toString("hex"),
      header,
      counts,
      sections: {
        withdrawals: memberSection(record.withdrawalMembers),
        forcedTransactions: forcedMembers.map(
          (member) => [member.key, member.sourceValueCbor] as const,
        ),
        transactions: record.txMembers.map(
          (member) =>
            [
              member[PendingBlockFinalizationsDB.MemberColumns.MEMBER_ID],
              encodeTransactionRootValue(
                member[PendingBlockFinalizationsDB.MemberColumns.PAYLOAD_CBOR],
                MIDGARD_CONSENSUS_PROFILE,
              ),
            ] as const,
        ),
        transactionPreimages: memberSection(record.txMembers),
        forcedTransactionPreimages: forcedMembers.map(
          (member) => [member.key, member.canonicalTransactionCbor] as const,
        ),
        deposits: memberSection(record.depositMembers),
        transitionTrace: memberSection(record.transitionTraceMembers),
        eventToStep: memberSection(record.eventToStepMembers),
        validationTraces: memberSection(record.validationTraceMembers),
      },
    });
    const roots = yield* computeDaPayloadRoots(payload);
    yield* verifyPayloadCommitments({ record, header, payload, roots });
    const payloadCbor = yield* encodeStoredDaPayload(payload);
    return {
      [DaPayloadsDB.Columns.HEADER_HASH]:
        record[PendingBlockFinalizationsDB.Columns.HEADER_HASH],
      [DaPayloadsDB.Columns.CONSENSUS_PROFILE_ID]: profileId,
      [DaPayloadsDB.Columns.VERSION]: 1 as const,
      [DaPayloadsDB.Columns.PAYLOAD_CBOR]: payloadCbor,
      [DaPayloadsDB.Columns.PAYLOAD_SHA256]: Buffer.from(
        SDK.daPayloadHashHex(payloadCbor),
        "hex",
      ),
      [DaPayloadsDB.Columns.UTXOS_ROOT]: roots.utxosRoot,
      [DaPayloadsDB.Columns.FORCED_TRANSACTIONS_ROOT]:
        roots.forcedTransactionsRoot,
      [DaPayloadsDB.Columns.TRANSACTIONS_ROOT]: roots.transactionsRoot,
      [DaPayloadsDB.Columns.DEPOSITS_ROOT]: roots.depositsRoot,
      [DaPayloadsDB.Columns.WITHDRAWALS_ROOT]: roots.withdrawalsRoot,
      [DaPayloadsDB.Columns.TRANSITION_TRACE_ROOT]: roots.transitionTraceRoot,
      [DaPayloadsDB.Columns.EVENT_TO_STEP_ROOT]: roots.eventToStepRoot,
      [DaPayloadsDB.Columns.VALIDATION_TRACES_ROOT]: roots.validationTracesRoot,
      [DaPayloadsDB.Columns.WITHDRAWAL_COUNT]: counts.withdrawalCount,
      [DaPayloadsDB.Columns.FORCED_TRANSACTION_COUNT]:
        counts.forcedTransactionCount,
      [DaPayloadsDB.Columns.L2_TRANSACTION_COUNT]: counts.l2TransactionCount,
      [DaPayloadsDB.Columns.DEPOSIT_COUNT]: counts.depositCount,
      [DaPayloadsDB.Columns.TOTAL_EVENT_COUNT]: counts.totalEventCount,
      [DaPayloadsDB.Columns.TRANSITION_STEP_COUNT]: counts.transitionStepCount,
      [DaPayloadsDB.Columns.VALIDATION_TRACE_COUNT]:
        counts.validationTraceCount,
      [DaPayloadsDB.Columns.BLOCK_START_TIME]:
        record[PendingBlockFinalizationsDB.Columns.BLOCK_START_TIME],
      [DaPayloadsDB.Columns.BLOCK_END_TIME]:
        record[PendingBlockFinalizationsDB.Columns.BLOCK_END_TIME],
      [DaPayloadsDB.Columns.BLOCK_TIME]:
        record[PendingBlockFinalizationsDB.Columns.BLOCK_TIME],
    };
  });
