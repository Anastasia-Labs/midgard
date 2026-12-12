/**
 * The import checker's durable set: each Plutus
 * transaction of an imported foreign block, applied by its committed
 * verdict, with what its script runs are rebuilt from. An entry is written
 * in the transaction that processes its block, and leaves the set on an
 * accepting local verdict, its block's removal, or its deadline.
 *
 * Storage is linear in the block: each entry holds its transaction's bytes
 * once, each output the block's entries spend or reference is
 * held once per block (`node_import_check_outputs`), and the block's
 * validation context once (`node_import_check_blocks`). No run's context
 * is stored; the checker rebuilds them one at a time.
 *
 * - `pending`: not yet run by the checker;
 * - `cap_skipped`: not run, the block's checker time was spent (backlog);
 * - `cache_skipped`: not run, a script of it is in the negative cache
 *   (backlog);
 * - `timed_out`: its last check was killed at its wall-clock limit, which
 *   is no verdict; the backlog lane runs it again from `retry_at_ms`, on
 *   spare capacity only, until its deadline;
 * - `faulted`: a run faulted twice, the second time on a fresh instance;
 * - `rejected`: the local evaluator rejected a run. It stays, for a
 *   challenge, until its deadline or its block's removal.
 */
import { SqlClient } from "@effect/sql";
import type { PgClient } from "@effect/sql-pg/PgClient";
import { Effect } from "effect";

import type {
  ImportBlockChecks,
  ImportCheckContext,
} from "../mpf/verified-block-import.js";
import { byteaArrayLiteral } from "./follower-schema.js";
import { sqlErrorToDatabaseError } from "./utils/common.js";

export const tableName = "node_import_checks";

export type ImportCheckState =
  | "pending"
  | "cap_skipped"
  | "cache_skipped"
  | "timed_out"
  | "faulted"
  | "rejected";

/** The states that have no local verdict and were never run to a kill:
 * the backlog lane serves them before any `timed_out` entry. */
export const UNRUN_STATES = [
  "pending",
  "cap_skipped",
  "cache_skipped",
] as const satisfies readonly ImportCheckState[];

export type ImportCheckKey = Readonly<{
  headerHash: string;
  transactionId: Buffer;
}>;

/** One page holds transaction bytes. Only running entries load their inputs. */
export type ImportCheckEntry = ImportCheckKey &
  Readonly<{
    position: number;
    transactionCbor: Buffer;
    deadlineMs: number;
    state: ImportCheckState;
    /** How many times its check was killed. */
    timeouts: number;
    /** The sha256 of each distinct script its runs execute. */
    scriptHashes: readonly Buffer[];
  }>;

/** What an entry's runs are rebuilt from. */
export type ImportCheckMaterial = Readonly<{
  transactionCbor: Buffer;
  context: ImportCheckContext;
  /** Each output the transaction spends or references. */
  outputs: readonly Readonly<{ outRef: Buffer; output: Buffer }>[];
}>;

/** The most rows, and bytes, one insert of a block's checks carries. */
export const RECORD_BATCH_ROWS = 2_048;
export const RECORD_BATCH_BYTES = 4 * 1024 * 1024;

/** Splits `rows` into batches of at most `RECORD_BATCH_ROWS` rows and
 * `RECORD_BATCH_BYTES` bytes (a larger row is a batch of its own). */
const batches = <A>(rows: readonly A[], bytesOf: (row: A) => number) => {
  const out: A[][] = [];
  let batch: A[] = [];
  let bytes = 0;
  for (const row of rows) {
    const size = bytesOf(row);
    if (
      batch.length > 0 &&
      (batch.length >= RECORD_BATCH_ROWS || bytes + size > RECORD_BATCH_BYTES)
    ) {
      out.push(batch);
      batch = [];
      bytes = 0;
    }
    batch.push(row);
    bytes += size;
  }
  if (batch.length > 0) out.push(batch);
  return out;
};

const hashBytes = (hashes: readonly string[]) =>
  hashes.map((hash) => `\\x${hash}`);

const hexOf = (bytes: Uint8Array) => Buffer.from(bytes).toString("hex");

/**
 * Records a processed block's checks, in the caller's transaction, in
 * batches. A block processed again (it landed again after its row was
 * deleted) keeps the entries it still has.
 */
export const recordChecks = (
  headerHash: string,
  deadlineMs: number,
  block: ImportBlockChecks,
) =>
  Effect.gen(function* () {
    if (block.checks.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const header = Buffer.from(headerHash, "hex");
    const { context } = block;
    yield* sql`INSERT INTO node_import_check_blocks ${sql.insert({
      header_hash: header,
      block_time_ms: context.blockTimeMs,
      block_slot: context.blockSlot.toString(),
      network_id: context.expectedNetworkId.toString(),
      min_fee_a: context.minFeeA.toString(),
      min_fee_b: context.minFeeB.toString(),
      slot_zero_time: context.l1SlotConfig.zeroTime,
      slot_zero_slot: context.l1SlotConfig.zeroSlot,
      slot_length: context.l1SlotConfig.slotLength,
    })} ON CONFLICT (header_hash) DO NOTHING`;
    const pg = sql as PgClient;
    for (const batch of batches(
      block.checks,
      (check) => check.transactionCbor.byteLength,
    ))
      yield* sql`INSERT INTO node_import_checks
        (header_hash, deadline_ms, state, tx_id, block_position, tx_cbor,
          runs, budget_cpu, run_bytes, script_hashes)
        SELECT ${header}, ${deadlineMs}, 'pending', * FROM unnest(
          ${byteaArrayLiteral(batch.map((check) => check.transactionId))}::bytea[],
          ${pg.array(batch.map((check) => check.position))}::int[],
          ${byteaArrayLiteral(batch.map((check) => check.transactionCbor))}::bytea[],
          ${pg.array(batch.map((check) => check.runs))}::int[],
          ${pg.array(batch.map((check) => check.cpu.toString()))}::numeric[],
          ${pg.array(batch.map((check) => check.runBytes))}::bigint[],
          ${byteaArrayLiteral(batch.map((check) => Buffer.concat(check.scriptHashes)))}::bytea[]
        ) ON CONFLICT (header_hash, tx_id) DO NOTHING`;
    for (const batch of batches(
      [...block.outputs],
      ([, output]) => output.byteLength,
    ))
      yield* sql`INSERT INTO node_import_check_outputs (header_hash, out_ref, output)
        SELECT ${header}, * FROM unnest(
          ${byteaArrayLiteral(batch.map(([ref]) => Buffer.from(ref, "hex")))}::bytea[],
          ${byteaArrayLiteral(batch.map(([, output]) => output))}::bytea[]
        ) ON CONFLICT (header_hash, out_ref) DO NOTHING`;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to record import checks"));

/** Removes every entry of the blocks `headerHashes` (their removal). */
export const deleteChecksOfBlocks = (headerHashes: readonly string[]) =>
  Effect.gen(function* () {
    if (headerHashes.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    yield* sql`DELETE FROM node_import_check_blocks
      WHERE header_hash = ANY(${pg.array(hashBytes(headerHashes))}::bytea[])`;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to delete import checks"));

/** Removes shared inputs when the last check of a block leaves. */
const deleteEmptyBlocks = (entries: readonly ImportCheckKey[]) =>
  Effect.gen(function* () {
    if (entries.length === 0) return;
    const headers = [...new Set(entries.map((entry) => entry.headerHash))];
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    yield* sql`DELETE FROM node_import_check_blocks b
      WHERE b.header_hash = ANY(${pg.array(hashBytes(headers))}::bytea[])
        AND NOT EXISTS (SELECT 1 FROM node_import_checks c
          WHERE c.header_hash = b.header_hash)`;
  });

/** A page's accepted entries. The block and its shared inputs leave with
 * the last entry, after concurrent deletions are visible. */
export const deleteAcceptedChecks = (keys: readonly ImportCheckKey[]) =>
  Effect.gen(function* () {
    if (keys.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const accepted = keyArrays(sql as PgClient, keys);
    yield* sql`DELETE FROM node_import_checks c
      USING unnest(${accepted.headers}::bytea[], ${accepted.txIds}::bytea[]) AS k(header_hash, tx_id)
      WHERE c.header_hash = k.header_hash AND c.tx_id = k.tx_id`;
    yield* deleteEmptyBlocks(keys);
  }).pipe(
    sqlErrorToDatabaseError(
      tableName,
      "Failed to delete accepted import checks",
    ),
  );

export const setCheckState = (key: ImportCheckKey, state: ImportCheckState) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* sql`UPDATE node_import_checks SET state = ${state}
      WHERE header_hash = ${Buffer.from(key.headerHash, "hex")}
        AND tx_id = ${key.transactionId}`;
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to update an import check"),
  );

/** Records that `key`'s check was killed for the `timeouts`th time: it
 * waits as `timed_out` until `retryAtMs`. */
export const deferCheck = (
  key: ImportCheckKey,
  timeouts: number,
  retryAtMs: number,
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    yield* sql`UPDATE node_import_checks
      SET state = 'timed_out', timeouts = ${timeouts}, retry_at_ms = ${retryAtMs}
      WHERE header_hash = ${Buffer.from(key.headerHash, "hex")}
        AND tx_id = ${key.transactionId}`;
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to update an import check"),
  );

/** The `(header_hash, tx_id)` pairs of `keys`, for an `unnest` join. */
const keyArrays = (pg: PgClient, keys: readonly ImportCheckKey[]) => ({
  headers: pg.array(hashBytes(keys.map((key) => key.headerHash))),
  txIds: pg.array(hashBytes(keys.map((key) => hexOf(key.transactionId)))),
});

/** Exclude these keys from a query over `node_import_checks c`. */
export const excludingChecks = (
  sql: SqlClient.SqlClient,
  keys: readonly ImportCheckKey[] = [],
) => {
  if (keys.length === 0) return sql``;
  const k = keyArrays(sql as PgClient, keys);
  return sql`AND NOT EXISTS (SELECT 1 FROM unnest(${k.headers}::bytea[],
      ${k.txIds}::bytea[]) AS k(header_hash, tx_id)
    WHERE k.header_hash = c.header_hash AND k.tx_id = c.tx_id)`;
};

/**
 * Removes and returns every entry whose deadline is at or before `nowMs`,
 * except those in `keep` (an entry a pass is running stays until its
 * verdict). `removed`: its block has left the landed chain (a `removed`
 * row).
 */
export const expireChecks = (
  nowMs: number,
  keep: readonly ImportCheckKey[] = [],
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{
      header_hash: Buffer;
      tx_id: Buffer;
      deadline_ms: string;
      state: ImportCheckState;
      removed: boolean;
    }>`WITH expired AS (
        DELETE FROM node_import_checks c WHERE c.deadline_ms <= ${nowMs}
          ${excludingChecks(sql, keep)}
        RETURNING header_hash, tx_id, deadline_ms, state, block_position)
      SELECT e.header_hash, e.tx_id, e.deadline_ms, e.state,
        COALESCE(b.state = 'removed', FALSE) AS removed
      FROM expired e
      LEFT JOIN node_landed_blocks b ON b.header_hash = e.header_hash
      ORDER BY e.deadline_ms, e.header_hash, e.block_position`;
    const expired = rows.map((row) => ({
      headerHash: hexOf(row.header_hash),
      transactionId: Buffer.from(row.tx_id),
      deadlineMs: Number(row.deadline_ms),
      state: row.state,
      removed: row.removed,
    }));
    yield* deleteEmptyBlocks(expired);
    return expired;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to expire import checks"));

/** The most entries, and stored bytes, one read of the set returns. */
export const READ_PAGE_ROWS = 64;
export const READ_PAGE_BYTES = 16 * 1024 * 1024;

export type RetrieveChecksOptions = Readonly<{
  /** Only this block's entries. */
  headerHash?: string;
  /** Only entries due after this time. */
  dueAfterMs?: number;
  /** Only entries whose retry is due by this time (`timed_out` ones). */
  retryDueByMs?: number;
  /** Not these entries. */
  excluding?: readonly ImportCheckKey[];
  /** At most this many entries (default `READ_PAGE_ROWS`). */
  limit?: number;
}>;

/**
 * A page of the entries in `states`, earliest deadline first, then by
 * block and position, without resolved outputs: at most `limit` entries, and
 * stopped once the entries' stored bytes pass `READ_PAGE_BYTES` (at least
 * one entry). An entry whose block left the landed chain (a `removed` row
 * the rebase has not yet taken out) is not returned.
 */
export const retrieveChecks = (
  states: readonly ImportCheckState[],
  options: RetrieveChecksOptions = {},
) =>
  Effect.gen(function* () {
    if (states.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const limit = options.limit ?? READ_PAGE_ROWS;
    const requestedStates = (sql as PgClient).array([...new Set(states)]);
    // The state-leading index supplies each ordered prefix. Only those
    // prefixes can contribute to the first `limit` rows across states.
    const entries = yield* sql<{
      header_hash: Buffer;
      tx_id: Buffer;
      block_position: number;
      deadline_ms: string;
      state: ImportCheckState;
      timeouts: number;
      script_hashes: Buffer;
      tx_cbor: Buffer;
    }>`
      SELECT page.*, tx.tx_cbor FROM (
        SELECT c.*, SUM(c.cbor_bytes)
          OVER (ORDER BY c.deadline_ms, c.header_hash, c.block_position
            ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING)
          AS preceding_bytes
        FROM unnest(${requestedStates}::text[]) AS s(state)
        CROSS JOIN LATERAL (
          SELECT c.header_hash, c.tx_id, c.block_position, c.deadline_ms,
            c.state, c.timeouts, c.script_hashes, octet_length(c.tx_cbor) AS cbor_bytes
          FROM node_import_checks c
          LEFT JOIN node_landed_blocks b ON b.header_hash = c.header_hash
          WHERE c.state = s.state
            AND (b.state IS NULL OR b.state <> 'removed')
            ${options.headerHash === undefined ? sql`` : sql`AND c.header_hash = ${Buffer.from(options.headerHash, "hex")}`}
            ${options.dueAfterMs === undefined ? sql`` : sql`AND c.deadline_ms > ${options.dueAfterMs}`}
            ${options.retryDueByMs === undefined ? sql`` : sql`AND c.retry_at_ms <= ${options.retryDueByMs}`}
            ${excludingChecks(sql, options.excluding)}
          ORDER BY c.deadline_ms, c.header_hash, c.block_position
          LIMIT ${limit}
        ) c
        ORDER BY c.deadline_ms, c.header_hash, c.block_position
        LIMIT ${limit}) page
      JOIN node_import_checks tx
        ON tx.header_hash = page.header_hash AND tx.tx_id = page.tx_id
      WHERE COALESCE(preceding_bytes, 0) < ${READ_PAGE_BYTES}
      ORDER BY page.deadline_ms, page.header_hash, page.block_position`;
    return entries.map(
      (entry): ImportCheckEntry => ({
        headerHash: hexOf(entry.header_hash),
        transactionId: Buffer.from(entry.tx_id),
        position: entry.block_position,
        transactionCbor: Buffer.from(entry.tx_cbor),
        deadlineMs: Number(entry.deadline_ms),
        state: entry.state,
        timeouts: entry.timeouts,
        scriptHashes: Array.from(
          { length: entry.script_hashes.byteLength / 32 },
          (_, index) =>
            Buffer.from(
              entry.script_hashes.subarray(32 * index, 32 * index + 32),
            ),
        ),
      }),
    );
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to read import checks"));

/**
 * The block of the earliest-due `pending` entry on the landed chain that is
 * due after `nowMs` and not in `excluding`.
 */
export const retrieveNextPendingBlock = (
  nowMs: number,
  excluding: readonly ImportCheckKey[],
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ header_hash: Buffer }>`
      SELECT c.header_hash FROM node_import_checks c
      LEFT JOIN node_landed_blocks b ON b.header_hash = c.header_hash
      WHERE c.state = 'pending' AND c.deadline_ms > ${nowMs}
        AND (b.state IS NULL OR b.state <> 'removed')
        ${excludingChecks(sql, excluding)}
      ORDER BY c.deadline_ms, c.header_hash
      LIMIT 1`;
    return rows[0] === undefined ? undefined : hexOf(rows[0].header_hash);
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to read import checks"));

/** Whether `key` is still in the set and its block on the landed chain. */
export const isCheckHeld = (key: ImportCheckKey) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ held: number }>`
      SELECT 1 AS held FROM node_import_checks c
      LEFT JOIN node_landed_blocks b ON b.header_hash = c.header_hash
      WHERE c.header_hash = ${Buffer.from(key.headerHash, "hex")}
        AND c.tx_id = ${key.transactionId}
        AND (b.state IS NULL OR b.state <> 'removed')`;
    return rows.length > 0;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to read import checks"));

/**
 * Marks every `pending` entry of `headerHash` except those in `excluding`
 * as `cap_skipped`; returns how many.
 */
export const skipPendingChecks = (
  headerHash: string,
  excluding: readonly ImportCheckKey[],
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ tx_id: Buffer }>`
      UPDATE node_import_checks c SET state = 'cap_skipped'
      WHERE c.header_hash = ${Buffer.from(headerHash, "hex")}
        AND c.state = 'pending'
        ${excludingChecks(sql, excluding)}
      RETURNING c.tx_id`;
    return rows.length;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to update import checks"));

/**
 * Recheck that the entry is still present when its turn comes. The left
 * join distinguishes missing inputs from a check that left the set.
 */
export const retrieveCheckMaterial = (
  entry: ImportCheckEntry,
  outRefs: readonly string[],
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    const rows = yield* sql<{
      out_ref: Buffer | null;
      output: Buffer | null;
      block_time_ms: string;
      block_slot: string;
      network_id: string;
      min_fee_a: string;
      min_fee_b: string;
      slot_zero_time: string;
      slot_zero_slot: string;
      slot_length: string;
    }>`
      SELECT o.out_ref, o.output, b.block_time_ms,
        b.block_slot, b.network_id, b.min_fee_a, b.min_fee_b,
        b.slot_zero_time, b.slot_zero_slot, b.slot_length
      FROM node_import_checks c
      JOIN node_import_check_blocks b ON b.header_hash = c.header_hash
      LEFT JOIN node_import_check_outputs o
        ON o.header_hash = c.header_hash
        AND o.out_ref = ANY(${pg.array(hashBytes(outRefs))}::bytea[])
      WHERE c.header_hash = ${Buffer.from(entry.headerHash, "hex")}
        AND c.tx_id = ${entry.transactionId}`;
    const row = rows[0];
    if (row === undefined) return undefined;
    return {
      transactionCbor: entry.transactionCbor,
      context: {
        blockTimeMs: Number(row.block_time_ms),
        blockSlot: BigInt(row.block_slot),
        expectedNetworkId: BigInt(row.network_id),
        minFeeA: BigInt(row.min_fee_a),
        minFeeB: BigInt(row.min_fee_b),
        l1SlotConfig: {
          zeroTime: Number(row.slot_zero_time),
          zeroSlot: Number(row.slot_zero_slot),
          slotLength: Number(row.slot_length),
        },
      },
      outputs: rows.flatMap(({ out_ref, output }) =>
        out_ref === null || output === null
          ? []
          : [{ outRef: out_ref, output }],
      ),
    } satisfies ImportCheckMaterial;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to read an import check"));
