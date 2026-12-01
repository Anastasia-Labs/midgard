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
  MemberColumns,
  WithdrawalMemberColumns,
  withdrawalsTableName,
} from "./pendingBlockFinalizations.columns.js";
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

/** Single-pass columnar packing of the 7 per-row standard columns (header_hash is bound once as a scalar). */
const packStandardColumns = (members: readonly StandardPendingMemberRow[]) => {
  const count = members.length;
  const headerHash = members[0]![MemberColumns.HEADER_HASH];
  const memberIdHexes = new Array<string>(count);
  const memberIds = new Array<string>(count);
  const ordinals = new Array<number>(count);
  const payloadCbors = new Array<string>(count);
  const payloadSha256s = new Array<string>(count);
  const sourceTables = new Array<string>(count);
  const sourceIds = new Array<string>(count);
  const sourceTimestamps = new Array<string>(count);
  for (let i = 0; i < count; i += 1) {
    const m = members[i]!;
    const memberIdHex = m[MemberColumns.MEMBER_ID].toString("hex");
    memberIdHexes[i] = memberIdHex;
    memberIds[i] = `\\x${memberIdHex}`;
    ordinals[i] = m[MemberColumns.ORDINAL];
    payloadCbors[i] = toPgBytea(m[MemberColumns.PAYLOAD_CBOR]);
    payloadSha256s[i] = toPgBytea(m[MemberColumns.PAYLOAD_SHA256]);
    sourceTables[i] = m[MemberColumns.SOURCE_TABLE];
    sourceIds[i] = toPgBytea(m[MemberColumns.SOURCE_ID]);
    sourceTimestamps[i] = m[MemberColumns.SOURCE_TIMESTAMP].toISOString();
  }
  return {
    headerHash,
    memberIdHexes,
    memberIds,
    ordinals,
    payloadCbors,
    payloadSha256s,
    sourceTables,
    sourceIds,
    sourceTimestamps,
  };
};

const batchMemberHistoryColumns = (
  sql: SqlClient.SqlClient,
  pg: PgClient,
  permit: Option.Option<FollowerWritePermit>,
  eventTable: string,
  memberIdHexes: readonly string[],
  memberIdsPg: readonly string[],
) =>
  Effect.gen(function* () {
    const count = memberIdHexes.length;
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
    const byHex = new Map<string, AdmissionIdentity>();
    for (let i = 0; i < rows.length; i += 1) {
      const row = rows[i]!;
      byHex.set(row.event_id.toString("hex"), row);
    }
    for (let i = 0; i < count; i += 1) {
      const hex = memberIdHexes[i]!;
      const identity = byHex.get(hex);
      if (identity === undefined) {
        return yield* Effect.fail(
          new DatabaseError({
            table: eventTable,
            message:
              "Pending member has no exact canonical history incarnation",
            cause: hex,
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

export const insertPendingStandardMembers = (
  targetTable: string,
  members: readonly StandardPendingMemberRow[],
): Effect.Effect<void, DatabaseError | SqlError.SqlError, Database> =>
  Effect.gen(function* () {
    if (members.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as unknown as PgClient;
    const cols = packStandardColumns(members);
    yield* sql`
      INSERT INTO ${sql(targetTable)} (
        ${sql(MemberColumns.HEADER_HASH)},
        ${sql(MemberColumns.MEMBER_ID)},
        ${sql(MemberColumns.ORDINAL)},
        ${sql(MemberColumns.PAYLOAD_CBOR)},
        ${sql(MemberColumns.PAYLOAD_SHA256)},
        ${sql(MemberColumns.SOURCE_TABLE)},
        ${sql(MemberColumns.SOURCE_ID)},
        ${sql(MemberColumns.SOURCE_TIMESTAMP)}
      )
      SELECT ${cols.headerHash}, u.* FROM unnest(
        ${pg.array(cols.memberIds)}::bytea[],
        ${pg.array(cols.ordinals)}::integer[],
        ${pg.array(cols.payloadCbors)}::bytea[],
        ${pg.array(cols.payloadSha256s)}::bytea[],
        ${pg.array(cols.sourceTables)}::text[],
        ${pg.array(cols.sourceIds)}::bytea[],
        ${pg.array(cols.sourceTimestamps)}::timestamptz[]
      ) AS u`;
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
      cols.memberIdHexes,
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
      SELECT ${cols.headerHash}, u.* FROM unnest(
        ${pg.array(cols.memberIds)}::bytea[],
        ${pg.array(cols.ordinals)}::integer[],
        ${pg.array(cols.payloadCbors)}::bytea[],
        ${pg.array(cols.payloadSha256s)}::bytea[],
        ${pg.array(cols.sourceTables)}::text[],
        ${pg.array(cols.sourceIds)}::bytea[],
        ${pg.array(cols.sourceTimestamps)}::timestamptz[],
        ${pg.array(ids.eventKeys)}::bytea[],
        ${pg.array(ids.originOutrefs)}::bytea[]
      ) AS u`;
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
      cols.memberIdHexes,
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
      SELECT ${cols.headerHash}, u.* FROM unnest(
        ${pg.array(cols.memberIds)}::bytea[],
        ${pg.array(cols.ordinals)}::integer[],
        ${pg.array(cols.payloadCbors)}::bytea[],
        ${pg.array(cols.payloadSha256s)}::bytea[],
        ${pg.array(cols.sourceTables)}::text[],
        ${pg.array(cols.sourceIds)}::bytea[],
        ${pg.array(cols.sourceTimestamps)}::timestamptz[],
        ${pg.array(revisions)}::integer[],
        ${pg.array(validities)}::text[],
        ${pg.array(validityDetails)}::jsonb[],
        ${pg.array(classificationSha256s)}::bytea[],
        ${pg.array(ids.eventKeys)}::bytea[],
        ${pg.array(ids.originOutrefs)}::bytea[]
      ) AS u`;
  });
