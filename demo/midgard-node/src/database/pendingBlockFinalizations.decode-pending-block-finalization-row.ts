import { canonicalJson } from "@al-ft/midgard-core/canonical-json";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { sha256 } from "../sha256.js";
import * as ForcedTransactionsDB from "./forcedTransactions.js";
import {
  Columns,
  MemberColumns,
  type MemberRecord,
  normalizeRow,
  PendingBlockFinalizationReplayKind,
  type RawRow,
  type RetainedRootMemberInput,
  type Row,
  tableName,
  UtxoColumns,
  WithdrawalMemberColumns,
  type WithdrawalMemberRecord,
} from "./pendingBlockFinalizations.columns.js";
import {
  type LedgerDeltaInput,
  type NativeMpfReplayInput,
} from "./pendingBlockFinalizations.parse-ledger-delta.js";
import { DatabaseError } from "./utils/common.js";
import * as WithdrawalsDB from "./withdrawals.js";

export const forcedTransactionMemberEntry = (
  headerHash: Buffer,
  entry: ForcedTransactionsDB.Entry,
  ordinal: number,
): Effect.Effect<MemberRecord, DatabaseError> =>
  Effect.gen(function* () {
    const sourceValueCbor = Buffer.from(
      entry[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE],
    );
    const canonicalTransactionCbor =
      entry[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR];
    if (sourceValueCbor.length === 0 || canonicalTransactionCbor.length === 0) {
      return yield* Effect.fail(
        new DatabaseError({
          table: ForcedTransactionsDB.tableName,
          message:
            "Refusing to journal a V1 forced transaction without its exact source value and canonical transaction preimage",
          cause: `tx_order_id=${entry[
            ForcedTransactionsDB.Columns.TX_ORDER_ID
          ].toString("hex")}`,
        }),
      );
    }
    const payload = ForcedTransactionsDB.encodeForcedTransactionJournalMember({
      sourceValueCbor,
      canonicalTransactionCbor,
    });
    const memberId = Buffer.from(
      entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
    );
    return {
      [MemberColumns.HEADER_HASH]: headerHash,
      [MemberColumns.MEMBER_ID]: memberId,
      [MemberColumns.ORDINAL]: ordinal,
      [MemberColumns.PAYLOAD_CBOR]: payload,
      [MemberColumns.PAYLOAD_SHA256]: sha256(payload),
      [MemberColumns.SOURCE_TABLE]: ForcedTransactionsDB.tableName,
      [MemberColumns.SOURCE_ID]: memberId,
      [MemberColumns.SOURCE_TIMESTAMP]:
        entry[ForcedTransactionsDB.Columns.INCLUSION_TIME],
    };
  });

export const withdrawalClassificationDigest = (
  member: Omit<
    WithdrawalMemberRecord,
    WithdrawalMemberColumns.CLASSIFICATION_SHA256
  >,
): Buffer =>
  sha256(
    Buffer.from(
      canonicalJson(
        {
          headerHash: member[MemberColumns.HEADER_HASH].toString("hex"),
          eventId: member[MemberColumns.MEMBER_ID].toString("hex"),
          settlementInfoSha256:
            member[MemberColumns.PAYLOAD_SHA256].toString("hex"),
          classificationRevision:
            member[WithdrawalMemberColumns.CLASSIFICATION_REVISION],
          validity: member[WithdrawalMemberColumns.VALIDITY],
          validityDetail: member[WithdrawalMemberColumns.VALIDITY_DETAIL],
        },
        "withdrawal journal classification",
      ),
    ),
  );

export const withdrawalMemberEntry = (
  headerHash: Buffer,
  entry: WithdrawalsDB.Entry,
  ordinal: number,
): Effect.Effect<WithdrawalMemberRecord, DatabaseError> =>
  Effect.gen(function* () {
    const payload = entry[WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO];
    const memberId = Buffer.from(entry[WithdrawalsDB.Columns.ID]);
    const validity = entry[WithdrawalsDB.Columns.VALIDITY];
    if (payload === null || validity === null) {
      return yield* Effect.fail(
        new DatabaseError({
          table: WithdrawalsDB.tableName,
          message:
            "Refusing to prepare pending journal for an unclassified withdrawal",
          cause: `event_id=${memberId.toString("hex")}`,
        }),
      );
    }
    const member = {
      [MemberColumns.HEADER_HASH]: headerHash,
      [MemberColumns.MEMBER_ID]: memberId,
      [MemberColumns.ORDINAL]: ordinal,
      [MemberColumns.PAYLOAD_CBOR]: Buffer.from(payload),
      [MemberColumns.PAYLOAD_SHA256]: sha256(Buffer.from(payload)),
      [MemberColumns.SOURCE_TABLE]: WithdrawalsDB.tableName,
      [MemberColumns.SOURCE_ID]: memberId,
      [MemberColumns.SOURCE_TIMESTAMP]:
        entry[WithdrawalsDB.Columns.INCLUSION_TIME],
      [WithdrawalMemberColumns.CLASSIFICATION_REVISION]:
        entry[WithdrawalsDB.Columns.CLASSIFICATION_REVISION],
      [WithdrawalMemberColumns.VALIDITY]: validity,
      [WithdrawalMemberColumns.VALIDITY_DETAIL]:
        entry[WithdrawalsDB.Columns.VALIDITY_DETAIL],
    };
    return {
      ...member,
      [WithdrawalMemberColumns.CLASSIFICATION_SHA256]:
        withdrawalClassificationDigest(member),
    };
  });

export const retainedRootMemberEntry = ({
  headerHash,
  entry,
  ordinal,
  sourceTable,
  blockEndTime,
}: {
  readonly headerHash: Buffer;
  readonly entry: RetainedRootMemberInput;
  readonly ordinal: number;
  readonly sourceTable: string;
  readonly blockEndTime: Date;
}): MemberRecord => {
  const memberId = Buffer.from(entry.keyCbor);
  const payload = Buffer.from(entry.valueCbor);
  return {
    [MemberColumns.HEADER_HASH]: headerHash,
    [MemberColumns.MEMBER_ID]: memberId,
    [MemberColumns.ORDINAL]: ordinal,
    [MemberColumns.PAYLOAD_CBOR]: payload,
    [MemberColumns.PAYLOAD_SHA256]: sha256(payload),
    [MemberColumns.SOURCE_TABLE]: sourceTable,
    [MemberColumns.SOURCE_ID]: memberId,
    [MemberColumns.SOURCE_TIMESTAMP]: blockEndTime,
  };
};

export const retrieveMembers = <Member extends MemberRecord = MemberRecord>(
  sql: SqlClient.SqlClient,
  memberTableName: string,
  headerHash: Buffer,
): Effect.Effect<readonly Member[], never, never> =>
  Effect.gen(function* () {
    return yield* sql<Member>`SELECT * FROM ${sql(memberTableName)}
      WHERE ${sql(MemberColumns.HEADER_HASH)} = ${headerHash}
      ORDER BY ${sql(MemberColumns.ORDINAL)} ASC`;
  }).pipe(Effect.orDie);

const parseJson = (value: unknown): unknown =>
  typeof value === "string" ? JSON.parse(value) : value;

export const decodePendingBlockFinalizationRow = (
  row: RawRow,
): Effect.Effect<
  {
    readonly normalizedRow: Row;
    readonly ledgerDelta: LedgerDeltaInput;
    readonly nativeMpfReplay?: NativeMpfReplayInput;
  },
  DatabaseError
> =>
  Effect.try({
    try: () => {
      const normalizedRow = normalizeRow(row);
      const spentHexes = parseJson(
        normalizedRow[Columns.LEDGER_DELTA_SPENT],
      ) as readonly string[];
      const producedRaw = parseJson(
        normalizedRow[Columns.LEDGER_DELTA_PRODUCED],
      ) as readonly { readonly outref: string; readonly output: string }[];
      const ledgerDelta: LedgerDeltaInput = {
        spent: spentHexes.map((hex) => Buffer.from(hex, "hex")),
        produced: producedRaw.map((entry) => ({
          [UtxoColumns.OUTREF]: Buffer.from(entry.outref, "hex"),
          [UtxoColumns.OUTPUT]: Buffer.from(entry.output, "hex"),
        })),
      };
      const nativeMpfReplay: NativeMpfReplayInput | undefined =
        normalizedRow[Columns.REPLAY_KIND] ===
        PendingBlockFinalizationReplayKind.LedgerDeltaWithNativeMpf
          ? {
              schema: normalizedRow[Columns.MPF_OWNER_SCHEMA] as 1,
              ownerBinarySha256:
                normalizedRow[Columns.MPF_OWNER_BINARY_SHA256]!,
              baseRoot: normalizedRow[Columns.MPF_REPLAY_BASE_ROOT]!,
              candidateRoot: normalizedRow[Columns.MPF_REPLAY_CANDIDATE_ROOT]!,
              eventLog: normalizedRow[Columns.MPF_REPLAY_EVENT_LOG]!,
              eventLogDigest:
                normalizedRow[Columns.MPF_REPLAY_EVENT_LOG_DIGEST]!,
              eventRoots: normalizedRow[Columns.MPF_REPLAY_EVENT_ROOTS]!,
              eventCount: normalizedRow[Columns.MPF_REPLAY_EVENT_COUNT]!,
            }
          : undefined;
      return {
        normalizedRow,
        ledgerDelta,
        nativeMpfReplay,
      };
    },
    catch: (cause) =>
      new DatabaseError({
        table: tableName,
        message: "Failed to decode PendingBlockFinalizationV1 row",
        cause: String(cause),
      }),
  });
