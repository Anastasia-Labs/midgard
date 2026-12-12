/**
 * This node's block journals as landed-block processing reads them: an own
 * block's delta, events and base come from its journal, never from a replay.
 */
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { PendingBlockFinalizationsDB } from "../database/index.js";
import {
  depositsTableName,
  forcedTransactionsTableName,
  txsTableName,
  withdrawalsTableName,
} from "../database/pendingBlockFinalizations.columns.js";
import { liveJournalSql } from "../database/pendingBlockFinalizations.derived-status.js";
import { decodeLedgerDelta } from "../database/pendingBlockFinalizations.parse-pending-block-finalization.js";
import {
  DatabaseError,
  sqlErrorToDatabaseError,
} from "../database/utils/common.js";
import type { OwnJournal } from "./ports.js";

const Journals = PendingBlockFinalizationsDB;
const C = Journals.Columns;
const Member = Journals.MemberColumns;
const WithdrawalMember = Journals.WithdrawalMemberColumns;

type JournalHead = Pick<
  PendingBlockFinalizationsDB.Row,
  | typeof C.HEADER_HASH
  | typeof C.BASE_TAIL_HEADER_HASH
  | typeof C.BASE_UTXOS_ROOT
  | typeof C.EXPECTED_UTXOS_ROOT
  | typeof C.LEDGER_DELTA_SPENT
  | typeof C.LEDGER_DELTA_PRODUCED
>;

const journalHead = (sql: SqlClient.SqlClient) =>
  sql`${sql(C.HEADER_HASH)}, ${sql(C.BASE_TAIL_HEADER_HASH)},
    ${sql(C.BASE_UTXOS_ROOT)}, ${sql(C.EXPECTED_UTXOS_ROOT)},
    ${sql(C.LEDGER_DELTA_SPENT)}, ${sql(C.LEDGER_DELTA_PRODUCED)}`;

/** The journal `row` heads, with the member ids and withdrawals it names. */
const journalOf = (sql: SqlClient.SqlClient, row: JournalHead | undefined) =>
  Effect.gen(function* () {
    if (row === undefined) return undefined;
    const header = row[C.HEADER_HASH];
    const ids = (table: string) =>
      sql<
        Pick<PendingBlockFinalizationsDB.MemberRecord, typeof Member.MEMBER_ID>
      >`
        SELECT ${sql(Member.MEMBER_ID)} FROM ${sql(table)}
        WHERE ${sql(Member.HEADER_HASH)} = ${header}
        ORDER BY ${sql(Member.ORDINAL)}`.pipe(
        Effect.map((members) =>
          members.map((member) => member[Member.MEMBER_ID]),
        ),
      );
    const delta = yield* Effect.try({
      try: () => decodeLedgerDelta(row),
      catch: (cause) =>
        new DatabaseError({
          table: Journals.tableName,
          message: "A journal's ledger delta does not decode",
          cause,
        }),
    });
    const withdrawals = yield* sql<
      Pick<
        PendingBlockFinalizationsDB.WithdrawalMemberRecord,
        | typeof Member.MEMBER_ID
        | typeof Member.PAYLOAD_CBOR
        | typeof WithdrawalMember.VALIDITY
        | typeof WithdrawalMember.VALIDITY_DETAIL
      >
    >`SELECT ${sql(Member.MEMBER_ID)}, ${sql(Member.PAYLOAD_CBOR)},
        ${sql(WithdrawalMember.VALIDITY)}, ${sql(WithdrawalMember.VALIDITY_DETAIL)}
      FROM ${sql(withdrawalsTableName)}
      WHERE ${sql(Member.HEADER_HASH)} = ${header}
      ORDER BY ${sql(Member.ORDINAL)}`;
    return {
      headerHash: header.toString("hex"),
      baseTailHeaderHash: row[C.BASE_TAIL_HEADER_HASH].toString("hex"),
      baseUtxosRoot: row[C.BASE_UTXOS_ROOT],
      expectedUtxosRoot: row[C.EXPECTED_UTXOS_ROOT],
      spent: delta.spent,
      produced: delta.produced,
      depositIds: yield* ids(depositsTableName),
      forcedIds: yield* ids(forcedTransactionsTableName),
      withdrawals: withdrawals.map((member) => ({
        id: member[Member.MEMBER_ID].toString("hex"),
        validity: member[WithdrawalMember.VALIDITY],
        detail: member[WithdrawalMember.VALIDITY_DETAIL],
        settlement: member[Member.PAYLOAD_CBOR].toString("hex"),
      })),
      txIds: yield* ids(txsTableName),
    } satisfies OwnJournal & { headerHash: string };
  }).pipe(
    sqlErrorToDatabaseError(Journals.tableName, "Failed to read a journal"),
  );

/** This node's journal of `headerHash`, if it committed that block. */
export const ownJournal = (headerHash: string) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [row] = yield* sql<JournalHead>`SELECT ${journalHead(sql)}
      FROM ${sql(Journals.tableName)}
      WHERE ${sql(C.HEADER_HASH)} = ${Buffer.from(headerHash, "hex")}`;
    return yield* journalOf(sql, row);
  });

/**
 * The node's live journal over the dead set `dead`, if any: its newest
 * unlanded journal that is not dead.
 */
export const liveJournal = (dead: PendingBlockFinalizationsDB.DeadHeaders) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [row] = yield* sql<JournalHead>`SELECT ${journalHead(sql)}
      FROM (${liveJournalSql(sql, dead)}) live`;
    return yield* journalOf(sql, row);
  });
