import { SqlClient, type SqlError } from "@effect/sql";
import type { PgClient } from "@effect/sql-pg/PgClient";
import { Effect, Option } from "effect";

import type { Database } from "../services/database.js";
import type { FollowerWritePermit } from "../services/follower-write-gate.js";
import * as DepositsDB from "./deposits.js";
import {
  ADMISSION_KIND_OF,
  type AdmissionIdentity,
  IdentityColumns,
} from "./l1-admission-identity.js";
import {
  depositsTableName,
  forcedTransactionsTableName,
  MemberColumns,
  txsTableName,
  WithdrawalMemberColumns,
  withdrawalsTableName,
} from "./pendingBlockFinalizations.columns.js";
import type { PrepareInput } from "./pendingBlockFinalizations.parse-ledger-delta.js";
import { DatabaseError } from "./utils/common.js";
import * as WithdrawalsDB from "./withdrawals.js";

export type StandardPendingMemberRow = {
  readonly [MemberColumns.HEADER_HASH]: Buffer;
  readonly [MemberColumns.MEMBER_ID]: Buffer;
  readonly [MemberColumns.ORDINAL]: number;
  readonly [MemberColumns.PAYLOAD_CBOR]: Buffer;
  readonly [MemberColumns.PAYLOAD_SHA256]: Buffer;
  readonly [MemberColumns.SOURCE_TABLE]: string;
  readonly [MemberColumns.SOURCE_ID]: Buffer;
  readonly [MemberColumns.SOURCE_TIMESTAMP]: Date;
};

export type PendingWithdrawalMemberRow = StandardPendingMemberRow & {
  readonly [WithdrawalMemberColumns.CLASSIFICATION_REVISION]: number;
  readonly [WithdrawalMemberColumns.VALIDITY]: WithdrawalsDB.Validity;
  readonly [WithdrawalMemberColumns.VALIDITY_DETAIL]: unknown;
  readonly [WithdrawalMemberColumns.CLASSIFICATION_SHA256]: Buffer;
};

const toPgBytea = (value: Buffer): string => `\\x${value.toString("hex")}`;

const toNullablePgBytea = (value: Buffer | null): string | null =>
  value === null ? null : toPgBytea(value);

/**
 * Each insert holds one source table within one block. The journal builders
 * assign the array index as ordinal and use the member id as source id.
 * SQL reconstructs both from the ordered rows.
 */
const packStandardColumns = (members: readonly StandardPendingMemberRow[]) => {
  const count = members.length;
  const headerHash = members[0]![MemberColumns.HEADER_HASH];
  const sourceTable = members[0]![MemberColumns.SOURCE_TABLE];
  const memberIds = new Array<string>(count);
  const payloadCbors = new Array<string>(count);
  const payloadSha256s = new Array<string>(count);
  const sourceTimestamps = new Array<string>(count);
  for (let i = 0; i < count; i += 1) {
    const m = members[i]!;
    memberIds[i] = toPgBytea(m[MemberColumns.MEMBER_ID]);
    payloadCbors[i] = toPgBytea(m[MemberColumns.PAYLOAD_CBOR]);
    payloadSha256s[i] = toPgBytea(m[MemberColumns.PAYLOAD_SHA256]);
    sourceTimestamps[i] = m[MemberColumns.SOURCE_TIMESTAMP].toISOString();
  }
  return {
    headerHash,
    sourceTable,
    memberIds,
    payloadCbors,
    payloadSha256s,
    sourceTimestamps,
  };
};

const batchMemberHistoryColumns = (
  sql: SqlClient.SqlClient,
  pg: PgClient,
  permit: Option.Option<FollowerWritePermit>,
  eventTable: string,
  memberIdsPg: readonly string[],
) =>
  Effect.gen(function* () {
    const count = memberIdsPg.length;
    const eventKeys = new Array<string | null>(count);
    const originOutrefs = new Array<string | null>(count);
    if (Option.isNone(permit)) {
      eventKeys.fill(null);
      originOutrefs.fill(null);
      return { eventKeys, originOutrefs };
    }
    // The members' follower admission identities, canonical in the follower's
    // key set now. Each key row is share-locked so a follower rewind cannot
    // orphan it before this journal commits. Both `eventTable.event_id` and
    // `l1_event_keys(kind, key)` are PRIMARY KEYs, so the join yields at most
    // one row per member.
    const kind = ADMISSION_KIND_OF[eventTable]!;
    const rows = yield* sql<AdmissionIdentity & { readonly event_id: Buffer }>`
      SELECT e.event_id, e.l1_event_key, e.l1_origin_outref FROM ${sql(eventTable)} e
      JOIN l1_event_keys k ON k.kind = ${kind} AND k.key = e.l1_event_key AND k.origin_outref = e.l1_origin_outref
      WHERE e.event_id = ANY(${pg.array(memberIdsPg)}::bytea[])
      FOR UPDATE OF e FOR SHARE OF k`;
    const byId = new Map<string, AdmissionIdentity>();
    for (let i = 0; i < rows.length; i += 1) {
      const row = rows[i]!;
      byId.set(toPgBytea(row.event_id), row);
    }
    for (let i = 0; i < count; i += 1) {
      const id = memberIdsPg[i]!;
      const identity = byId.get(id);
      if (identity === undefined) {
        return yield* Effect.fail(
          new DatabaseError({
            table: eventTable,
            message:
              "Pending member has no exact canonical history incarnation",
            cause: id.slice(2),
          }),
        );
      }
      eventKeys[i] = toNullablePgBytea(identity[IdentityColumns.EVENT_KEY]);
      originOutrefs[i] = toNullablePgBytea(
        identity[IdentityColumns.ORIGIN_OUTREF],
      );
    }
    return { eventKeys, originOutrefs };
  });

/**
 * Prepare the arrays before entering the follower write gate. The sealed
 * DA block holds the bytes. The journal keeps the transaction ids in
 * execution order and their acceptance times.
 */
export const insertPendingTxMembers = (
  sql: SqlClient.SqlClient,
  headerHash: Buffer,
  txs: PrepareInput["mempoolTxs"],
  appendIds?: Set<string>,
) => {
  if (txs.length === 0) return Effect.void;
  const pg = sql as PgClient;
  const ids = txs.map((tx) => {
    const id = toPgBytea(tx.tx_id);
    appendIds?.add(id);
    return id;
  });
  const timestamps = txs.map((tx) => tx.time_stamp_tz.toISOString());
  return sql`
    INSERT INTO ${sql(txsTableName)} (header_hash, member_id, ordinal, source_time_stamp_tz)
    SELECT ${headerHash}, id, n - 1, stamp
    FROM unnest(
      ${pg.array(ids)}::bytea[],
      ${pg.array(timestamps)}::timestamptz[]
    ) WITH ORDINALITY AS u(id, stamp, n)`;
};

export const insertPendingForcedTransactionMembers = (
  members: readonly StandardPendingMemberRow[],
): Effect.Effect<void, DatabaseError | SqlError.SqlError, Database> =>
  Effect.gen(function* () {
    if (members.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as unknown as PgClient;
    const cols = packStandardColumns(members);
    yield* sql`
      INSERT INTO ${sql(forcedTransactionsTableName)} (
        ${sql(MemberColumns.HEADER_HASH)},
        ${sql(MemberColumns.MEMBER_ID)},
        ${sql(MemberColumns.ORDINAL)},
        ${sql(MemberColumns.PAYLOAD_CBOR)},
        ${sql(MemberColumns.PAYLOAD_SHA256)},
        ${sql(MemberColumns.SOURCE_TABLE)},
        ${sql(MemberColumns.SOURCE_ID)},
        ${sql(MemberColumns.SOURCE_TIMESTAMP)}
      )
      SELECT ${cols.headerHash}, u.id, u.n - 1, u.payload, u.digest,
        ${cols.sourceTable}, u.id, u.stamp
      FROM unnest(
        ${pg.array(cols.memberIds)}::bytea[],
        ${pg.array(cols.payloadCbors)}::bytea[],
        ${pg.array(cols.payloadSha256s)}::bytea[],
        ${pg.array(cols.sourceTimestamps)}::timestamptz[]
      ) WITH ORDINALITY AS u(id, payload, digest, stamp, n)`;
  });

export const insertPendingDepositMembers = (
  depositMembers: readonly StandardPendingMemberRow[],
  permit: Option.Option<FollowerWritePermit>,
): Effect.Effect<void, DatabaseError | SqlError.SqlError, Database> =>
  Effect.gen(function* () {
    if (depositMembers.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as unknown as PgClient;
    const cols = packStandardColumns(depositMembers);
    const ids = yield* batchMemberHistoryColumns(
      sql,
      pg,
      permit,
      DepositsDB.tableName,
      cols.memberIds,
    );
    yield* sql`
      INSERT INTO ${sql(depositsTableName)} (
        ${sql(MemberColumns.HEADER_HASH)},
        ${sql(MemberColumns.MEMBER_ID)},
        ${sql(MemberColumns.ORDINAL)},
        ${sql(MemberColumns.PAYLOAD_CBOR)},
        ${sql(MemberColumns.PAYLOAD_SHA256)},
        ${sql(MemberColumns.SOURCE_TABLE)},
        ${sql(MemberColumns.SOURCE_ID)},
        ${sql(MemberColumns.SOURCE_TIMESTAMP)},
        ${sql(IdentityColumns.EVENT_KEY)},
        ${sql(IdentityColumns.ORIGIN_OUTREF)}
      )
      SELECT ${cols.headerHash}, u.id, u.n - 1, u.payload, u.digest,
        ${cols.sourceTable}, u.id, u.stamp, u.event_key, u.origin
      FROM unnest(
        ${pg.array(cols.memberIds)}::bytea[],
        ${pg.array(cols.payloadCbors)}::bytea[],
        ${pg.array(cols.payloadSha256s)}::bytea[],
        ${pg.array(cols.sourceTimestamps)}::timestamptz[],
        ${pg.array(ids.eventKeys)}::bytea[],
        ${pg.array(ids.originOutrefs)}::bytea[]
      ) WITH ORDINALITY AS u(id, payload, digest, stamp, event_key, origin, n)`;
  });

export const insertPendingWithdrawalMembers = (
  withdrawalMembers: readonly PendingWithdrawalMemberRow[],
  permit: Option.Option<FollowerWritePermit>,
): Effect.Effect<void, DatabaseError | SqlError.SqlError, Database> =>
  Effect.gen(function* () {
    if (withdrawalMembers.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as unknown as PgClient;
    const cols = packStandardColumns(withdrawalMembers);
    const ids = yield* batchMemberHistoryColumns(
      sql,
      pg,
      permit,
      WithdrawalsDB.tableName,
      cols.memberIds,
    );
    const count = withdrawalMembers.length;
    const revisions = new Array<number>(count);
    const validities = new Array<string>(count);
    const validityDetails = new Array<string>(count);
    const classificationSha256s = new Array<string>(count);
    for (let i = 0; i < count; i += 1) {
      const m = withdrawalMembers[i]!;
      revisions[i] = m[WithdrawalMemberColumns.CLASSIFICATION_REVISION];
      validities[i] = m[WithdrawalMemberColumns.VALIDITY];
      validityDetails[i] = JSON.stringify(
        m[WithdrawalMemberColumns.VALIDITY_DETAIL],
      );
      classificationSha256s[i] = toPgBytea(
        m[WithdrawalMemberColumns.CLASSIFICATION_SHA256],
      );
    }
    yield* sql`
      INSERT INTO ${sql(withdrawalsTableName)} (
        ${sql(MemberColumns.HEADER_HASH)},
        ${sql(MemberColumns.MEMBER_ID)},
        ${sql(MemberColumns.ORDINAL)},
        ${sql(MemberColumns.PAYLOAD_CBOR)},
        ${sql(MemberColumns.PAYLOAD_SHA256)},
        ${sql(MemberColumns.SOURCE_TABLE)},
        ${sql(MemberColumns.SOURCE_ID)},
        ${sql(MemberColumns.SOURCE_TIMESTAMP)},
        ${sql(WithdrawalMemberColumns.CLASSIFICATION_REVISION)},
        ${sql(WithdrawalMemberColumns.VALIDITY)},
        ${sql(WithdrawalMemberColumns.VALIDITY_DETAIL)},
        ${sql(WithdrawalMemberColumns.CLASSIFICATION_SHA256)},
        ${sql(IdentityColumns.EVENT_KEY)},
        ${sql(IdentityColumns.ORIGIN_OUTREF)}
      )
      SELECT ${cols.headerHash}, u.id, u.n - 1, u.payload, u.digest,
        ${cols.sourceTable}, u.id, u.stamp,
        u.revision, u.validity, u.detail, u.classification, u.event_key, u.origin
      FROM unnest(
        ${pg.array(cols.memberIds)}::bytea[],
        ${pg.array(cols.payloadCbors)}::bytea[],
        ${pg.array(cols.payloadSha256s)}::bytea[],
        ${pg.array(cols.sourceTimestamps)}::timestamptz[],
        ${pg.array(revisions)}::integer[],
        ${pg.array(validities)}::text[],
        ${pg.array(validityDetails)}::jsonb[],
        ${pg.array(classificationSha256s)}::bytea[],
        ${pg.array(ids.eventKeys)}::bytea[],
        ${pg.array(ids.originOutrefs)}::bytea[]
      ) WITH ORDINALITY AS u(id, payload, digest, stamp,
        revision, validity, detail, classification, event_key, origin, n)`;
  });
