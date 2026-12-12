import { SqlClient } from "@effect/sql";
import { Effect, Option } from "effect";

import { Database } from "../services/database.js";
import {
  inRuntimeFollowerWrite,
  requireCandidateView,
  withFollowerWrite,
} from "../services/follower-write-gate.js";
import { commitAnchorCanonical } from "./commit-anchor.js";
import * as DepositsDB from "./deposits.js";
import { canonicalForcedAdmission } from "./l1-admission-identity.js";
import {
  Columns,
  depositsTableName,
  forcedTransactionsTableName,
  MemberColumns,
  type MemberRecord,
  type Row,
  tableName,
  withdrawalsTableName,
} from "./pendingBlockFinalizations.columns.js";
import { validateSignedIntent } from "./pendingBlockFinalizations.decode-pending-block-finalization-row.js";
import { holdMutationLease } from "./pendingBlockFinalizations.hold-mutation-lease.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import * as WithdrawalsDB from "./withdrawals.js";

type IdentifiedMember = Pick<
  MemberRecord,
  MemberColumns.MEMBER_ID | "l1_event_key" | "l1_origin_outref"
>;

/** Check retained admission identity before applying journal effects: the
 * member's follower admission identity is its event row's, and the follower's
 * key set still holds it. This binds each member to the exact event row it
 * was journaled from; whether the events' blocks are still on the chain is
 * the commit anchor's to decide (`commit-anchor.ts`, checked at signing). Retirement keeps the key, so a spent list node
 * remains a valid member. Public event IDs alone never authorize mutation of a
 * replacement row. A forced member's row must still be a canonical admission:
 * its order is in the follower's key set or its order row (a spent order
 * keeps its row). */
export const assertCanonicalEventMembers = (record: {
  readonly depositMembers: readonly IdentifiedMember[];
  readonly withdrawalMembers: readonly IdentifiedMember[];
  readonly forcedTransactionMembers?: readonly Pick<
    MemberRecord,
    MemberColumns.MEMBER_ID
  >[];
}): Effect.Effect<void, DatabaseError, Database> =>
  withFollowerWrite(
    Effect.gen(function* () {
      const owned = yield* inRuntimeFollowerWrite;
      const sql = yield* SqlClient.SqlClient;
      for (const [kind, eventTable, members] of [
        ["deposit", DepositsDB.tableName, record.depositMembers],
        ["withdrawal", WithdrawalsDB.tableName, record.withdrawalMembers],
      ] as const) {
        for (const member of members) {
          const key = member.l1_event_key;
          const origin = member.l1_origin_outref;
          // Only the explicit fixture transaction may contain old model
          // members: withFollowerWrite refuses a fixture once a driver applied
          // a view.
          if (!owned && key == null && origin == null) continue;
          if (key?.length !== 32 || origin?.length !== 34)
            return yield* Effect.fail(
              new DatabaseError({
                table: tableName,
                message:
                  "Journal member is missing its exact history incarnation",
                cause: member[MemberColumns.MEMBER_ID].toString("hex"),
              }),
            );
          const rows = yield* sql`
          SELECT e.event_id FROM ${sql(eventTable)} e
          JOIN l1_event_keys k ON k.kind = ${kind}
            AND k.key = e.l1_event_key AND k.origin_outref = e.l1_origin_outref
          WHERE e.event_id = ${member[MemberColumns.MEMBER_ID]}
            AND e.l1_event_key = ${key} AND e.l1_origin_outref = ${origin}
          FOR UPDATE OF e FOR SHARE OF k`;
          if (rows.length !== 1)
            return yield* Effect.fail(
              new DatabaseError({
                table: tableName,
                message:
                  "Journal member no longer identifies its canonical history row",
                cause: member[MemberColumns.MEMBER_ID].toString("hex"),
              }),
            );
        }
      }
      for (const member of record.forcedTransactionMembers ?? []) {
        const rows = yield* sql`
          SELECT f.tx_order_id FROM forced_transaction_utxos f
          WHERE f.tx_order_id = ${member[MemberColumns.MEMBER_ID]}
            AND ${canonicalForcedAdmission(sql, "f")}
          FOR UPDATE OF f`;
        if (rows.length !== 1)
          return yield* Effect.fail(
            new DatabaseError({
              table: tableName,
              message:
                "Journal forced member no longer identifies a canonical forced order",
              cause: member[MemberColumns.MEMBER_ID].toString("hex"),
            }),
          );
      }
    }),
  ).pipe(
    sqlErrorToDatabaseError(
      tableName,
      "Failed to check journal event incarnations",
    ),
  );

export const COMMIT_ANCHOR_NOT_CANONICAL_MESSAGE =
  "Refusing to sign a commit whose commit anchor is missing or no longer on the follower's chain";

/**
 * SQL commit must complete before handing these exact signed bytes to L1.
 *
 * This is the commit family's pre-broadcast gate (`PreBroadcastGate`). It
 * owns the outermost transaction (its history write), and runs
 * `journalInsert` (the intent journal's insert of these bytes, recorded in
 * this transaction) first inside it, so the journal row and the pending row's
 * signed intent commit together or not at all.
 */
export const recordSignedIntent = <J = never>(
  headers: Buffer | readonly Buffer[],
  txHash: Buffer,
  signedCbor: Buffer,
  journalInsert: Effect.Effect<void, J> = Effect.void as Effect.Effect<void, J>,
): Effect.Effect<void, DatabaseError | J, Database> =>
  Effect.gen(function* () {
    const expected = Buffer.isBuffer(headers) ? [headers] : headers;
    const headerHash = expected[0];
    if (headerHash === undefined)
      return yield* Effect.fail(
        new DatabaseError({
          table: tableName,
          message: "Signed intent requires a pending header",
          cause: txHash.toString("hex"),
        }),
      );
    if (
      Option.isSome(
        yield* Effect.serviceOption(SqlClient.TransactionConnection),
      )
    )
      return yield* Effect.fail(
        new DatabaseError({
          table: tableName,
          message:
            "Signed intent must commit before broadcast outside an inherited transaction",
          cause: headerHash.toString("hex"),
        }),
      );
    yield* Effect.try({
      try: () => validateSignedIntent(txHash, signedCbor),
      catch: (cause) =>
        new DatabaseError({
          table: tableName,
          message: "Invalid signed transaction intent",
          cause,
        }),
    });
    yield* withFollowerWrite(
      Effect.gen(function* () {
        yield* journalInsert;
        const permit = yield* requireCandidateView;
        const sql = yield* SqlClient.SqlClient;
        // Signing under a runtime permit needs the journal's commit anchor
        // on the follower's chain: every included event's block is below it.
        if (Option.isSome(permit)) {
          const anchored = yield* sql<{ canonical: boolean }>`
            SELECT ${commitAnchorCanonical(sql, "p")} AS canonical
            FROM ${sql(tableName)} p WHERE p.header_hash = ${headerHash}`;
          if (anchored[0] !== undefined && !anchored[0].canonical)
            return yield* Effect.fail(
              new DatabaseError({
                table: tableName,
                message: COMMIT_ANCHOR_NOT_CANONICAL_MESSAGE,
                cause: headerHash.toString("hex"),
              }),
            );
        }
        const [journal] = yield* sql<
          Pick<Row, Columns.STATE_QUEUE_LEASE_TOKEN>
        >`SELECT ${sql(Columns.STATE_QUEUE_LEASE_TOKEN)} FROM ${sql(tableName)}
          WHERE ${sql(Columns.HEADER_HASH)} = ${headerHash} FOR UPDATE`;
        if (journal === undefined)
          return yield* Effect.fail(
            new DatabaseError({
              table: tableName,
              message: "Signed intent has no prepared journal",
              cause: headerHash.toString("hex"),
            }),
          );
        yield* holdMutationLease(
          journal[Columns.STATE_QUEUE_LEASE_TOKEN],
          headerHash,
        );
        const members = <
          M extends object = Pick<MemberRecord, MemberColumns.MEMBER_ID>,
        >(
          table: string,
          identified: boolean,
        ) =>
          sql<M>`SELECT ${sql(MemberColumns.MEMBER_ID)}
            ${identified ? sql`, l1_event_key, l1_origin_outref` : sql``}
            FROM ${sql(table)} WHERE ${sql(MemberColumns.HEADER_HASH)} = ${headerHash}
            ORDER BY ${sql(MemberColumns.ORDINAL)}`;
        yield* assertCanonicalEventMembers({
          depositMembers: yield* members<IdentifiedMember>(
            depositsTableName,
            true,
          ),
          withdrawalMembers: yield* members<IdentifiedMember>(
            withdrawalsTableName,
            true,
          ),
          forcedTransactionMembers: yield* members(
            forcedTransactionsTableName,
            false,
          ),
        });
        const rows = yield* sql<{
          header_hash: Buffer;
          append_index: number;
        }>`UPDATE ${sql(tableName)}
        SET intended_tx_hash = ${txHash}, updated_at = clock_timestamp()
        WHERE prepared_tx_hash = ${txHash}
          AND (intended_tx_hash IS NULL OR intended_tx_hash = ${txHash})
        RETURNING header_hash, append_index`;
        // UPDATE order is unspecified. Every position must match the
        // prepared append or the transaction, including the intent, rolls back.
        if (
          rows.length !== expected.length ||
          rows.some(
            (row) => !expected[row.append_index]?.equals(row.header_hash),
          )
        )
          return yield* Effect.fail(
            new DatabaseError({
              table: tableName,
              message: "Signed intent conflicts with the pending journal",
              cause: headerHash.toString("hex"),
            }),
          );
      }),
    );
  }).pipe(
    sqlErrorToDatabaseError(
      tableName,
      "Failed to persist signed intent before broadcast",
    ),
  );
