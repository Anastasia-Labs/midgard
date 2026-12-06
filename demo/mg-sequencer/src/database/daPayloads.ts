import { MIDGARD_CONSENSUS_PROFILE_ID } from "@al-ft/midgard-core/consensus-profile";
import { SqlClient } from "@effect/sql";
import { Effect, Option } from "effect";

import {
  latestMergedHeader,
  liveQueueNodeHeader,
  nonFinalTerminalHeader,
  removedHeader,
} from "../l1-queue-terminals/reads.js";
import { Database } from "../services/database.js";
import * as Journal from "./pendingBlockFinalizations.columns.js";
import { recoveryRelevantJournal } from "./retention-holds.js";
import {
  clearTable,
  DatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";

export const tableName = "da_payloads";

export enum Columns {
  HEADER_HASH = "header_hash",
  CONSENSUS_PROFILE_ID = "consensus_profile_id",
  VERSION = "version",
  PAYLOAD_CBOR = "payload_cbor",
  PAYLOAD_SHA256 = "payload_sha256",
  UTXOS_ROOT = "utxos_root",
  FORCED_TRANSACTIONS_ROOT = "forced_transactions_root",
  TRANSACTIONS_ROOT = "transactions_root",
  DEPOSITS_ROOT = "deposits_root",
  WITHDRAWALS_ROOT = "withdrawals_root",
  TRANSITION_TRACE_ROOT = "transition_trace_root",
  EVENT_TO_STEP_ROOT = "event_to_step_root",
  VALIDATION_TRACES_ROOT = "validation_traces_root",
  WITHDRAWAL_COUNT = "withdrawal_count",
  FORCED_TRANSACTION_COUNT = "forced_transaction_count",
  L2_TRANSACTION_COUNT = "l2_transaction_count",
  DEPOSIT_COUNT = "deposit_count",
  TOTAL_EVENT_COUNT = "total_event_count",
  TRANSITION_STEP_COUNT = "transition_step_count",
  VALIDATION_TRACE_COUNT = "validation_trace_count",
  BLOCK_START_TIME = "block_start_time",
  BLOCK_END_TIME = "block_end_time",
  BLOCK_TIME = "block_time",
  CREATED_AT = "created_at",
  UPDATED_AT = "updated_at",
}

export type Row = {
  [Columns.HEADER_HASH]: Buffer;
  [Columns.CONSENSUS_PROFILE_ID]: typeof MIDGARD_CONSENSUS_PROFILE_ID;
  [Columns.VERSION]: 1;
  [Columns.PAYLOAD_CBOR]: Buffer;
  [Columns.PAYLOAD_SHA256]: Buffer;
  [Columns.UTXOS_ROOT]: string;
  [Columns.FORCED_TRANSACTIONS_ROOT]: string;
  [Columns.TRANSACTIONS_ROOT]: string;
  [Columns.DEPOSITS_ROOT]: string;
  [Columns.WITHDRAWALS_ROOT]: string;
  [Columns.TRANSITION_TRACE_ROOT]: string;
  [Columns.EVENT_TO_STEP_ROOT]: string;
  [Columns.VALIDATION_TRACES_ROOT]: string;
  [Columns.WITHDRAWAL_COUNT]: bigint;
  [Columns.FORCED_TRANSACTION_COUNT]: bigint;
  [Columns.L2_TRANSACTION_COUNT]: bigint;
  [Columns.DEPOSIT_COUNT]: bigint;
  [Columns.TOTAL_EVENT_COUNT]: bigint;
  [Columns.TRANSITION_STEP_COUNT]: bigint;
  [Columns.VALIDATION_TRACE_COUNT]: bigint;
  [Columns.BLOCK_START_TIME]: Date;
  [Columns.BLOCK_END_TIME]: Date;
  [Columns.BLOCK_TIME]: Date;
  [Columns.CREATED_AT]: Date;
  [Columns.UPDATED_AT]: Date;
};

type PgBigInt = bigint | number | string;

type RawRow = Omit<
  Row,
  | Columns.WITHDRAWAL_COUNT
  | Columns.FORCED_TRANSACTION_COUNT
  | Columns.L2_TRANSACTION_COUNT
  | Columns.DEPOSIT_COUNT
  | Columns.TOTAL_EVENT_COUNT
  | Columns.TRANSITION_STEP_COUNT
  | Columns.VALIDATION_TRACE_COUNT
> & {
  [Columns.WITHDRAWAL_COUNT]: PgBigInt;
  [Columns.FORCED_TRANSACTION_COUNT]: PgBigInt;
  [Columns.L2_TRANSACTION_COUNT]: PgBigInt;
  [Columns.DEPOSIT_COUNT]: PgBigInt;
  [Columns.TOTAL_EVENT_COUNT]: PgBigInt;
  [Columns.TRANSITION_STEP_COUNT]: PgBigInt;
  [Columns.VALIDATION_TRACE_COUNT]: PgBigInt;
};

const toBigInt = (value: PgBigInt): bigint =>
  typeof value === "bigint" ? value : BigInt(value);

const normalizeRow = (row: RawRow): Row => ({
  ...row,
  [Columns.WITHDRAWAL_COUNT]: toBigInt(row[Columns.WITHDRAWAL_COUNT]),
  [Columns.FORCED_TRANSACTION_COUNT]: toBigInt(
    row[Columns.FORCED_TRANSACTION_COUNT],
  ),
  [Columns.L2_TRANSACTION_COUNT]: toBigInt(row[Columns.L2_TRANSACTION_COUNT]),
  [Columns.DEPOSIT_COUNT]: toBigInt(row[Columns.DEPOSIT_COUNT]),
  [Columns.TOTAL_EVENT_COUNT]: toBigInt(row[Columns.TOTAL_EVENT_COUNT]),
  [Columns.TRANSITION_STEP_COUNT]: toBigInt(row[Columns.TRANSITION_STEP_COUNT]),
  [Columns.VALIDATION_TRACE_COUNT]: toBigInt(
    row[Columns.VALIDATION_TRACE_COUNT],
  ),
});

export type InsertInput = Pick<
  Row,
  | Columns.HEADER_HASH
  | Columns.CONSENSUS_PROFILE_ID
  | Columns.VERSION
  | Columns.PAYLOAD_CBOR
  | Columns.PAYLOAD_SHA256
  | Columns.UTXOS_ROOT
  | Columns.FORCED_TRANSACTIONS_ROOT
  | Columns.TRANSACTIONS_ROOT
  | Columns.DEPOSITS_ROOT
  | Columns.WITHDRAWALS_ROOT
  | Columns.TRANSITION_TRACE_ROOT
  | Columns.EVENT_TO_STEP_ROOT
  | Columns.VALIDATION_TRACES_ROOT
  | Columns.WITHDRAWAL_COUNT
  | Columns.FORCED_TRANSACTION_COUNT
  | Columns.L2_TRANSACTION_COUNT
  | Columns.DEPOSIT_COUNT
  | Columns.TOTAL_EVENT_COUNT
  | Columns.TRANSITION_STEP_COUNT
  | Columns.VALIDATION_TRACE_COUNT
  | Columns.BLOCK_START_TIME
  | Columns.BLOCK_END_TIME
  | Columns.BLOCK_TIME
>;

/** A payload row's commitments, which its block's journal states as
 * `expected_<column>`. */
const COMMITMENT_COLUMNS = [
  Columns.UTXOS_ROOT,
  Columns.FORCED_TRANSACTIONS_ROOT,
  Columns.TRANSACTIONS_ROOT,
  Columns.DEPOSITS_ROOT,
  Columns.WITHDRAWALS_ROOT,
  Columns.TRANSITION_TRACE_ROOT,
  Columns.EVENT_TO_STEP_ROOT,
  Columns.VALIDATION_TRACES_ROOT,
  Columns.WITHDRAWAL_COUNT,
  Columns.FORCED_TRANSACTION_COUNT,
  Columns.L2_TRANSACTION_COUNT,
  Columns.DEPOSIT_COUNT,
  Columns.TOTAL_EVENT_COUNT,
  Columns.TRANSITION_STEP_COUNT,
  Columns.VALIDATION_TRACE_COUNT,
] as const;

/** The columns a payload row shares by name with its block's journal. */
const JOURNAL_COLUMNS = [
  Columns.CONSENSUS_PROFILE_ID,
  Columns.BLOCK_START_TIME,
  Columns.BLOCK_END_TIME,
  Columns.BLOCK_TIME,
] as const;

/**
 * A header's payload is written once. A write that repeats the stored row
 * touches it and returns its header; one that differs in any written column
 * changes nothing and returns no row.
 */
const onConflictRepeat = (sql: SqlClient.SqlClient) =>
  sql`ON CONFLICT (${sql(Columns.HEADER_HASH)}) DO UPDATE SET
      ${sql(Columns.UPDATED_AT)} = NOW()
    WHERE ${sql.and(
      [
        Columns.VERSION,
        Columns.PAYLOAD_CBOR,
        Columns.PAYLOAD_SHA256,
        ...COMMITMENT_COLUMNS,
        ...JOURNAL_COLUMNS,
      ].map(
        (column) =>
          sql`${sql(tableName)}.${sql(column)} = EXCLUDED.${sql(column)}`,
      ),
    )}
    RETURNING ${sql(Columns.HEADER_HASH)}`;

export const upsertAvailable = (
  input: InsertInput,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<Pick<Row, Columns.HEADER_HASH>>`
      INSERT INTO ${sql(tableName)} ${sql.insert(input)}
      ${onConflictRepeat(sql)}`;
    if (rows.length !== 1) {
      return yield* Effect.fail(
        new DatabaseError({
          table: tableName,
          message:
            "Refusing to overwrite DA payload because an existing payload for the header differs",
          cause: `header_hash=${input[Columns.HEADER_HASH].toString("hex")}`,
        }),
      );
    }
  }).pipe(
    Effect.withLogSpan(`upsertAvailable ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to store DA payload"),
  );

/**
 * Stores the payload the commit of the block `headerHash` built and its
 * journal kept (`PrepareInput.daPayloadCbor`), under the commitments the
 * journal states, and removes it from the journal: after this the payload is
 * held once, here. False, with nothing written, when the journal keeps none
 * (its block landed before, or its prepare had none) or the header's stored
 * payload differs.
 */
export const takePrepared = (
  headerHash: Buffer,
): Effect.Effect<boolean, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const columns = [
      Columns.HEADER_HASH,
      Columns.VERSION,
      Columns.PAYLOAD_CBOR,
      Columns.PAYLOAD_SHA256,
      ...COMMITMENT_COLUMNS,
      ...JOURNAL_COLUMNS,
    ];
    const rows = yield* sql<Pick<Row, Columns.HEADER_HASH>>`
      WITH prepared AS (
        DELETE FROM ${sql(Journal.preparedDaPayloadsTableName)}
        WHERE ${sql(Journal.Columns.HEADER_HASH)} = ${headerHash}
        RETURNING payload_cbor)
      INSERT INTO ${sql(tableName)} (${sql.csv(
        columns.map((column) => sql`${sql(column)}`),
      )})
      SELECT journal.${sql(Journal.Columns.HEADER_HASH)}, 1,
        prepared.payload_cbor, sha256(prepared.payload_cbor),
        ${sql.csv(
          COMMITMENT_COLUMNS.map(
            (column) => sql`journal.${sql(`expected_${column}`)}`,
          ),
        )},
        ${sql.csv(JOURNAL_COLUMNS.map((column) => sql`journal.${sql(column)}`))}
      FROM ${sql(Journal.tableName)} journal CROSS JOIN prepared
      WHERE journal.${sql(Journal.Columns.HEADER_HASH)} = ${headerHash}
      ${onConflictRepeat(sql)}`;
    return rows.length === 1;
  }).pipe(
    Effect.withLogSpan(`takePrepared ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to store a prepared DA payload"),
  );

export const retrieveByHeaderHash = (
  headerHash: Buffer,
): Effect.Effect<Option.Option<Row>, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<RawRow>`SELECT * FROM ${sql(tableName)}
      WHERE ${sql(Columns.HEADER_HASH)} = ${headerHash}
      LIMIT 1`;
    return rows.length === 0
      ? Option.none()
      : Option.some(normalizeRow(rows[0]!));
  }).pipe(
    Effect.withLogSpan(`retrieveByHeaderHash ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to retrieve DA payload"),
  );

export const retrievePayloadSha256ByHeaderHash = (
  headerHash: Buffer,
): Effect.Effect<Option.Option<Buffer>, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ readonly payload_sha256: Uint8Array }>`
      SELECT ${sql(Columns.PAYLOAD_SHA256)} FROM ${sql(tableName)}
      WHERE ${sql(Columns.HEADER_HASH)} = ${headerHash}
      LIMIT 1`;
    if (rows.length === 0) return Option.none();
    const raw = rows[0]!.payload_sha256;
    return Option.some(
      Buffer.isBuffer(raw)
        ? raw
        : Buffer.from(raw.buffer, raw.byteOffset, raw.byteLength),
    );
  }).pipe(
    Effect.withLogSpan(`retrievePayloadSha256ByHeaderHash ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to retrieve DA payload sha256"),
  );

/**
 * Deletes one retained payload whose stored bytes no longer verify, so it
 * can be fetched again. Takes the material-store lock first, as retention
 * pruning does, and releases the material only that row owned.
 */
export const removeByHeaderHash = (
  headerHash: Buffer,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* sql.withTransaction(
      Effect.gen(function* () {
        yield* sql`DELETE FROM ${sql(tableName)}
          WHERE ${sql(Columns.HEADER_HASH)} = ${headerHash}`;
      }),
    );
  }).pipe(
    Effect.withLogSpan(`removeByHeaderHash ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to remove DA payload"),
  );

/**
 * The node's L1 view of the state queue for retention: the header hash in
 * the `ConfirmedState` datum and the greatest final height at that view.
 *
 * When `liveQueueHeaderHashes` is omitted (the production O(1) path), live
 * state-queue headers are exempted directly via an indexed anti-join against
 * `node_l1_state_queue_outputs` (`liveQueueNodeHeader`), avoiding large
 * `bytea[]` bind arrays. Explicit `liveQueueHeaderHashes` are honored when
 * supplied by tests without seeded follower projection rows.
 */
export type RetentionL1View = {
  readonly confirmedHeadHash: Buffer;
  readonly liveQueueHeaderHashes?: readonly Buffer[];
  /**
   * The greatest height deeper than k at the view (`heightAtDepth(tip,
   * k + 1)`): a terminal row at or below it survives every legal rollback.
   * Absent, no terminal row counts as final. Under a later tip or a
   * rollback of at most k it only holds more.
   */
  readonly finalThroughHeight?: number;
};

/**
 * True when `headerColumn` is exempted by `view`: either the confirmed head
 * or a live state-queue node (read via the indexed `node_l1_state_queue_outputs`
 * projection unless `view.liveQueueHeaderHashes` is explicitly supplied).
 */
export const viewExemptHeader = (
  sql: SqlClient.SqlClient,
  headerColumn: string,
  view: RetentionL1View,
) => {
  if (view.liveQueueHeaderHashes === undefined) {
    return sql`(${sql(headerColumn)} = ${view.confirmedHeadHash} OR ${liveQueueNodeHeader(sql, headerColumn)})`;
  }
  if (view.liveQueueHeaderHashes.length === 0) {
    return sql`${sql(headerColumn)} = ${view.confirmedHeadHash}`;
  }
  return sql`${sql(headerColumn)} = ANY(${byteaArray(sql, [
    view.confirmedHeadHash,
    ...view.liveQueueHeaderHashes,
  ])}::bytea[])`;
};

/**
 * Holds every payload a rollback could still need, re-read from the
 * follower's facts and the queue-terminal projection in the statement that
 * acts: a header whose node is live in the facts (even one the caller's view
 * missed: a rollback put it back), a header a landed tx took out of the
 * queue that is not final yet, and the newest merged header whose merge is
 * final (the merge boundary a reader at finality sees). Nothing is held
 * without a verified deployment.
 */
export const finalityHeldPayload = (
  sql: SqlClient.SqlClient,
  hubOraclePolicyId: string | undefined,
  headerColumn: string = `${tableName}.${Columns.HEADER_HASH}`,
  finalThroughHeight?: number,
) =>
  hubOraclePolicyId === undefined
    ? sql`FALSE`
    : sql`(${liveQueueNodeHeader(sql, headerColumn)}
      OR ${nonFinalTerminalHeader(sql, headerColumn, finalThroughHeight)}
      OR ${latestMergedHeader(sql, headerColumn, finalThroughHeight)})`;

/**
 * Combined SQL predicate for `viewExemptHeader OR finalityHeldPayload` without
 * emitting duplicate `liveQueueNodeHeader` correlated subqueries when both
 * consult the indexed `node_l1_state_queue_outputs` projection.
 */
export const retentionProtectedHeader = (
  sql: SqlClient.SqlClient,
  headerColumn: string,
  view: RetentionL1View,
  hubOraclePolicyId: string | undefined,
) =>
  view.liveQueueHeaderHashes === undefined && hubOraclePolicyId !== undefined
    ? sql`(${sql(headerColumn)} = ${view.confirmedHeadHash}
      OR ${liveQueueNodeHeader(sql, headerColumn)}
      OR ${nonFinalTerminalHeader(sql, headerColumn, view.finalThroughHeight)}
      OR ${latestMergedHeader(sql, headerColumn, view.finalThroughHeight)})`
    : sql`(${viewExemptHeader(sql, headerColumn, view)}
      OR ${finalityHeldPayload(sql, hubOraclePolicyId, headerColumn, view.finalThroughHeight)})`;

/**
 * Retention prune (`docs/spec/protocol-decisions.md#retention`), the SQL form of the core
 * `daRetentionPruneDecision`.
 *
 * Both challengeability and promised history age, or a removal, permit
 * deletion only once the removal
 * is final, and never for the confirmed head, the live queue, a header held
 * for finality (`finalityHeldPayload`, re-read in the DELETE statement) or a
 * journal still read by recovery.
 */
export const pruneBeyondRetention = (args: {
  readonly challengeableCutoff: Date;
  readonly retentionCutoff: Date;
  readonly view: RetentionL1View;
  readonly hubOraclePolicyId: string | undefined;
}): Effect.Effect<number, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const headerColumn = `${tableName}.${Columns.HEADER_HASH}`;
    const removed =
      args.hubOraclePolicyId === undefined
        ? sql`FALSE`
        : removedHeader(sql, headerColumn);
    return yield* sql.withTransaction(
      Effect.gen(function* () {
        const rows = yield* sql<{ readonly header_hash: Buffer }>`
      DELETE FROM ${sql(tableName)}
      WHERE ((${sql(Columns.BLOCK_TIME)} < ${args.challengeableCutoff}
          AND ${sql(Columns.BLOCK_TIME)} < ${args.retentionCutoff}) OR ${removed})
        AND NOT ${retentionProtectedHeader(sql, headerColumn, args.view, args.hubOraclePolicyId)}
        AND NOT ${args.hubOraclePolicyId === undefined ? sql`FALSE` : recoveryRelevantJournal(sql, Columns.HEADER_HASH)}
      RETURNING ${sql(Columns.HEADER_HASH)}`;
        return rows.length;
      }),
    );
  }).pipe(
    Effect.withLogSpan(`pruneBeyondRetention ${tableName}`),
    sqlErrorToDatabaseError(tableName, "Failed to prune DA payloads"),
  );

export const clear: Effect.Effect<void, DatabaseError, Database> =
  clearTable(tableName);
