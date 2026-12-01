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
import { postgresByteaArray } from "./txAdmissions.verify-claimed-payload-rows.js";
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

/** Single-pass columnar packing of the 8 columns common to all member tables. */
const packStandardColumns = (members: readonly StandardPendingMemberRow[]) => {
  const count = members.length;
  const headerHashHex = toPgBytea(members[0]![MemberColumns.HEADER_HASH]);
  const headerHashes = new Array<string>(count).fill(headerHashHex);
  const memberIds = new Array<string>(count);
  const ordinals = new Array<number>(count);
  const payloadCbors = new Array<string>(count);
  const payloadSha256s = new Array<string>(count);
  const sourceTables = new Array<string>(count);
  const sourceIds = new Array<string>(count);
  const sourceTimestamps = new Array<string>(count);
  for (let i = 0; i < count; i += 1) {
    const m = members[i]!;
    memberIds[i] = toPgBytea(m[MemberColumns.MEMBER_ID]);
    ordinals[i] = m[MemberColumns.ORDINAL];
    payloadCbors[i] = toPgBytea(m[MemberColumns.PAYLOAD_CBOR]);
    payloadSha256s[i] = toPgBytea(m[MemberColumns.PAYLOAD_SHA256]);
    sourceTables[i] = m[MemberColumns.SOURCE_TABLE];
    sourceIds[i] = toPgBytea(m[MemberColumns.SOURCE_ID]);
    sourceTimestamps[i] = m[MemberColumns.SOURCE_TIMESTAMP].toISOString();
  }
  return {
    headerHashes,
    memberIds,
    ordinals,
    payloadCbors,
    payloadSha256s,
    sourceTables,
    sourceIds,
    sourceTimestamps,
  };
};

const packIdentityColumns = (
  members: readonly StandardPendingMemberRow[],
  identities: ReadonlyMap<string, AdmissionIdentity>,
  hasPermit: boolean,
) => {
  const count = members.length;
  const eventKeys = new Array<string | null>(count);
  const originOutrefs = new Array<string | null>(count);
  if (!hasPermit) {
    eventKeys.fill(null);
    originOutrefs.fill(null);
    return { eventKeys, originOutrefs };
  }
  for (let i = 0; i < count; i += 1) {
    const id = identities.get(
      members[i]![MemberColumns.MEMBER_ID].toString("hex"),
    )!;
    eventKeys[i] = toNullablePgBytea(id[IdentityColumns.EVENT_KEY]);
    originOutrefs[i] = toNullablePgBytea(id[IdentityColumns.ORIGIN_OUTREF]);
  }
  return { eventKeys, originOutrefs };
};

const batchMemberHistory = (
  sql: SqlClient.SqlClient,
  pg: PgClient,
  permit: Option.Option<FollowerWritePermit>,
  eventTable: string,
  members: readonly StandardPendingMemberRow[],
) =>
  Effect.gen(function* () {
    const byHex = new Map<string, AdmissionIdentity>();
    if (members.length === 0 || Option.isNone(permit)) return byHex;
    // The members' follower admission identities, canonical in the follower's
    // key set now. Each key row is share-locked so a follower rewind cannot
    // orphan it before this journal commits.
    const kind = ADMISSION_KIND_OF[eventTable]!;
    const eventIds = members.map((member) => member[MemberColumns.MEMBER_ID]);
    const rows = yield* sql<AdmissionIdentity & { readonly event_id: Buffer }>`
      SELECT e.event_id, e.l1_event_key, e.l1_origin_outref FROM ${sql(eventTable)} e
      JOIN l1_event_keys k ON k.kind = ${kind} AND k.key = e.l1_event_key AND k.origin_outref = e.l1_origin_outref
      WHERE e.event_id = ANY(${pg.array(postgresByteaArray(eventIds))}::bytea[])
      FOR UPDATE OF e FOR SHARE OF k`;
    for (const row of rows) {
      const hex = row.event_id.toString("hex");
      if (byHex.has(hex)) {
        return yield* Effect.fail(
          new DatabaseError({
            table: eventTable,
            message:
              "Pending member has no exact canonical history incarnation",
            cause: hex,
          }),
        );
      }
      byHex.set(hex, {
        [IdentityColumns.EVENT_KEY]: row[IdentityColumns.EVENT_KEY],
        [IdentityColumns.ORIGIN_OUTREF]: row[IdentityColumns.ORIGIN_OUTREF],
      });
    }
    for (const eventId of eventIds) {
      const hex = eventId.toString("hex");
      if (!byHex.has(hex)) {
        return yield* Effect.fail(
          new DatabaseError({
            table: eventTable,
            message:
              "Pending member has no exact canonical history incarnation",
            cause: hex,
          }),
        );
      }
    }
    return byHex;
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
      SELECT * FROM unnest(
        ${pg.array(cols.headerHashes)}::bytea[],
        ${pg.array(cols.memberIds)}::bytea[],
        ${pg.array(cols.ordinals)}::integer[],
        ${pg.array(cols.payloadCbors)}::bytea[],
        ${pg.array(cols.payloadSha256s)}::bytea[],
        ${pg.array(cols.sourceTables)}::text[],
        ${pg.array(cols.sourceIds)}::bytea[],
        ${pg.array(cols.sourceTimestamps)}::timestamptz[]
      )`;
  });

export const insertPendingDepositMembers = (
  depositMembers: readonly StandardPendingMemberRow[],
  permit: Option.Option<FollowerWritePermit>,
): Effect.Effect<void, DatabaseError | SqlError.SqlError, Database> =>
  Effect.gen(function* () {
    if (depositMembers.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as unknown as PgClient;
    const identities = yield* batchMemberHistory(
      sql,
      pg,
      permit,
      DepositsDB.tableName,
      depositMembers,
    );
    const cols = packStandardColumns(depositMembers);
    const ids = packIdentityColumns(
      depositMembers,
      identities,
      Option.isSome(permit),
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
      SELECT * FROM unnest(
        ${pg.array(cols.headerHashes)}::bytea[],
        ${pg.array(cols.memberIds)}::bytea[],
        ${pg.array(cols.ordinals)}::integer[],
        ${pg.array(cols.payloadCbors)}::bytea[],
        ${pg.array(cols.payloadSha256s)}::bytea[],
        ${pg.array(cols.sourceTables)}::text[],
        ${pg.array(cols.sourceIds)}::bytea[],
        ${pg.array(cols.sourceTimestamps)}::timestamptz[],
        ${pg.array(ids.eventKeys)}::bytea[],
        ${pg.array(ids.originOutrefs)}::bytea[]
      )`;
  });

export const insertPendingWithdrawalMembers = (
  withdrawalMembers: readonly PendingWithdrawalMemberRow[],
  permit: Option.Option<FollowerWritePermit>,
): Effect.Effect<void, DatabaseError | SqlError.SqlError, Database> =>
  Effect.gen(function* () {
    if (withdrawalMembers.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as unknown as PgClient;
    const identities = yield* batchMemberHistory(
      sql,
      pg,
      permit,
      WithdrawalsDB.tableName,
      withdrawalMembers,
    );
    const cols = packStandardColumns(withdrawalMembers);
    const ids = packIdentityColumns(
      withdrawalMembers,
      identities,
      Option.isSome(permit),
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
      SELECT * FROM unnest(
        ${pg.array(cols.headerHashes)}::bytea[],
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
      )`;
  });
