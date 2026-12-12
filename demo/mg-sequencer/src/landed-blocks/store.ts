/**
 * The node's landed-block rows: one per landed
 * state-queue block the node processed, with its net ledger delta against
 * its parent's ledger and the events it included, and the confirmed-ledger
 * frontier (the landed header whose post-state `confirmed_ledger` holds).
 * What the working ledger is rebuilt on is not stored: it is the rows'
 * `applied` flags and the ledger-store root stamp.
 */
import { SqlClient } from "@effect/sql";
import type { PgClient } from "@effect/sql-pg/PgClient";
import { Effect } from "effect";

import { byteaArrayLiteral } from "../database/follower-schema.js";
import {
  DatabaseError,
  sqlErrorToDatabaseError,
} from "../database/utils/common.js";
import type * as Ledger from "../database/utils/ledger.js";

export const tableName = "node_landed_blocks";
export const frontierTableName = "node_confirmed_ledger_frontier";

export type LandedBlockKind = "own" | "foreign";

/** A withdrawal a block included, with the classification its replay gave. */
export type WithdrawalMembership = Readonly<{
  /** Event id CBOR, hex. */
  id: string;
  validity: string;
  detail: unknown;
  /** Settlement event info CBOR, hex. */
  settlement: string;
}>;

/** A landed row's scalar columns: what a walk of the landed chain reads. */
export type LandedBlockHead = Readonly<{
  headerHash: string;
  parentHeaderHash: string;
  parentUtxosRoot: string;
  utxosRoot: string;
  kind: LandedBlockKind;
  /** `removed`: it left the queue after the working ledger took it in. */
  state: "processed" | "removed";
  /** Whether the working ledger and the native MPF hold it. */
  applied: boolean;
}>;

export type LandedBlockRow = LandedBlockHead &
  Readonly<{
    spent: readonly Buffer[];
    /** Verified foreign replay also covers these outrefs outside the net delta. */
    transientOutrefs?: readonly Buffer[];
    produced: readonly Ledger.MinimalEntry[];
    depositIds: readonly Buffer[];
    withdrawals: readonly WithdrawalMembership[];
    forcedIds: readonly Buffer[];
    txIds: readonly Buffer[];
  }>;

/** A header and the root of its post-state. */
export type HeaderRoot = Readonly<{ headerHash: string; utxosRoot: string }>;

const failure = (message: string, cause?: unknown) =>
  new DatabaseError({ table: tableName, message, cause });

/** `values` as Postgres `bytea[]` literals. */
export const bytea = (values: readonly Buffer[]) =>
  values.map((value) => `\\x${value.toString("hex")}`);

const buffers = (value: unknown): Buffer[] =>
  typeof value === "string"
    ? value.split(",").map((item) => Buffer.from(item, "hex"))
    : ((value ?? []) as Uint8Array[]).map((item) => Buffer.from(item));

type RawHead = {
  header_hash: Buffer;
  parent_header_hash: Buffer;
  parent_utxos_root: string;
  utxos_root: string;
  kind: LandedBlockKind;
  state: "processed" | "removed";
  applied: boolean;
};

type RawArrays = {
  spent: unknown;
  transient_outrefs?: unknown;
  produced_outrefs: unknown;
  produced_outputs: unknown;
  deposit_ids: unknown;
  withdrawals: unknown;
  forced_ids: unknown;
  tx_ids: unknown;
};

/** A landed row as Postgres returns it (also a `node_confirmed_merges` row's shape, less `state`). */
export type RawRow = RawHead & RawArrays;

const decodeHead = (row: RawHead): LandedBlockHead => ({
  headerHash: Buffer.from(row.header_hash).toString("hex"),
  parentHeaderHash: Buffer.from(row.parent_header_hash).toString("hex"),
  parentUtxosRoot: row.parent_utxos_root,
  utxosRoot: row.utxos_root,
  kind: row.kind,
  state: row.state,
  applied: row.applied,
});

export type EventRow = Pick<
  LandedBlockRow,
  "headerHash" | "depositIds" | "withdrawals" | "forcedIds"
>;

type RawEvents = Pick<RawArrays, "deposit_ids" | "forced_ids" | "withdrawals">;

const decodeEvents = (row: RawEvents) => ({
  depositIds: buffers(row.deposit_ids),
  withdrawals:
    typeof row.withdrawals === "string"
      ? (JSON.parse(row.withdrawals) as WithdrawalMembership[])
      : (row.withdrawals as WithdrawalMembership[]),
  forcedIds: buffers(row.forced_ids),
});

const decodeArrays = (row: RawArrays) => {
  const outRefs = buffers(row.produced_outrefs);
  const outputs = buffers(row.produced_outputs);
  return {
    spent: buffers(row.spent),
    ...(row.transient_outrefs == null
      ? {}
      : { transientOutrefs: buffers(row.transient_outrefs) }),
    produced: outRefs.map((outref, index) => ({
      outref,
      output: outputs[index]!,
    })),
    ...decodeEvents(row),
    txIds: buffers(row.tx_ids),
  };
};

export const decodeRow = (row: RawRow): LandedBlockRow => ({
  ...decodeHead(row),
  ...decodeArrays(row),
});

const byHashes = (hashes: readonly string[]) =>
  bytea(hashes.map((hash) => Buffer.from(hash, "hex")));

/** Reassign the applied prefix's events in chain order, without loading its transactions or ledger edits. */
export const prefixEvents = (prefix: readonly LandedBlockHead[]) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    const rows = yield* sql<RawEvents & { header_hash: Buffer }>`
      SELECT header_hash, deposit_ids, forced_ids, withdrawals
      FROM unnest(${pg.array(byHashes(prefix.map((row) => row.headerHash)))}::bytea[])
          WITH ORDINALITY AS chain(header_hash, position)
      JOIN node_landed_blocks USING (header_hash)
      WHERE cardinality(deposit_ids) > 0 OR cardinality(forced_ids) > 0 OR withdrawals <> '[]'::jsonb
      ORDER BY position`;
    return rows.map(
      (row): EventRow => ({
        headerHash: row.header_hash.toString("hex"),
        ...decodeEvents(row),
      }),
    );
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to read applied block events"),
  );

const NAMED_EVENT_TABLES = {
  deposit: { table: "deposits_utxos", id: "event_id", ids: "deposit_ids" },
  withdrawal: { table: "withdrawal_utxos", id: "event_id", ids: null },
  forced: {
    table: "forced_transaction_utxos",
    id: "tx_order_id",
    ids: "forced_ids",
  },
} as const;

/**
 * The ids (hex) of the events of `kind` that a processed row names and the
 * node has no event row for.
 */
export const unrecordedNamedEvents = (kind: keyof typeof NAMED_EVENT_TABLES) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const { table, id, ids } = NAMED_EVENT_TABLES[kind];
    const named =
      ids === null
        ? sql`SELECT DISTINCT decode(w ->> 'id', 'hex') AS id
            FROM node_landed_blocks b, jsonb_array_elements(b.withdrawals) w
            WHERE b.state = 'processed'`
        : sql`SELECT DISTINCT n.id
            FROM node_landed_blocks b, unnest(b.${sql(ids)}) n(id)
            WHERE b.state = 'processed'`;
    const rows = yield* sql<{
      id: Buffer;
    }>`SELECT named.id FROM (${named}) named
      WHERE NOT EXISTS (SELECT 1 FROM ${sql(table)} e WHERE e.${sql(id)} = named.id)`;
    return new Set(rows.map((row) => Buffer.from(row.id).toString("hex")));
  }).pipe(
    sqlErrorToDatabaseError(
      tableName,
      "Failed to read the events landed blocks name",
    ),
  );

/** Only the exact header whose replay has reached the working ledger is
 * eligible for a local merge. A removed fork can still have an applied row. */
export const isAppliedLandedBlock = (headerHash: Buffer) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql`SELECT 1 FROM node_landed_blocks
      WHERE header_hash = ${headerHash} AND state = 'processed' AND applied`;
    return rows.length !== 0;
  }).pipe(
    sqlErrorToDatabaseError(
      tableName,
      "Failed to read landed block application",
    ),
  );

/** Recheck after queue writes. A removed row or an unapplied processed row needs a rebase. */
export const hasPendingRebase = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const rows = yield* sql`SELECT 1 FROM node_landed_blocks
    WHERE state = 'removed' OR NOT applied LIMIT 1`;
  return rows.length !== 0;
}).pipe(
  sqlErrorToDatabaseError(
    tableName,
    "Failed to check landed block application",
  ),
);

/** Only unchecked DA bindings need a fresh processed-row lookup. */
export const processedHeaderHashes = (hashes: readonly string[]) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    const rows = yield* sql<{ header_hash: Buffer }>`SELECT header_hash
      FROM node_landed_blocks WHERE state = 'processed'
        AND header_hash = ANY(${pg.array(byHashes(hashes))}::bytea[])`;
    return new Set(
      rows.map((row) => Buffer.from(row.header_hash).toString("hex")),
    );
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to read processed headers"),
  );

/** A single new merge advances the frontier by its direct processed child. */
export const processedChild = (parent: string, child: string) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [row] = yield* sql<RawHead>`SELECT header_hash, parent_header_hash,
        parent_utxos_root, utxos_root, kind, state, applied
      FROM node_landed_blocks WHERE header_hash = ${Buffer.from(child, "hex")}
        AND parent_header_hash = ${Buffer.from(parent, "hex")} AND state = 'processed'`;
    return row === undefined ? undefined : decodeHead(row);
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to read processed child"));

/** Every row's head, processed and removed. */
export const retrieveHeads = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const rows = yield* sql<RawHead>`SELECT header_hash, parent_header_hash,
      parent_utxos_root, utxos_root, kind, state, applied
    FROM node_landed_blocks ORDER BY processed_at, header_hash`;
  return rows.map(decodeHead);
}).pipe(sqlErrorToDatabaseError(tableName, "Failed to read landed blocks"));

/**
 * The rows of `heads`, in their order: each head with its row's delta and
 * members, which never change once the row is inserted.
 */
export const rowsOf = <Head extends LandedBlockHead>(heads: readonly Head[]) =>
  Effect.gen(function* () {
    if (heads.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    // Hex cannot contain a comma. A single text field per ordered column
    // avoids the driver's per-byte parser for large escaped bytea arrays.
    // An empty aggregate is NULL, distinct from a single empty buffer.
    const rows = yield* sql<RawArrays & { header_hash: Buffer }>`
      SELECT header_hash,
        (SELECT string_agg(encode(ref, 'hex'), ',' ORDER BY n)
          FROM unnest(b.spent) WITH ORDINALITY AS inputs(ref, n)) AS spent,
        produced_outrefs, produced_outputs,
        deposit_ids, withdrawals, forced_ids, tx_ids, transient_outrefs
      FROM node_landed_blocks b
      CROSS JOIN LATERAL (
        SELECT string_agg(encode(o.outref, 'hex'), ',' ORDER BY o.ordinal) AS produced_outrefs,
          string_agg(encode(o.output, 'hex'), ',' ORDER BY o.ordinal) AS produced_outputs
        FROM node_landed_outputs o WHERE o.header_hash = b.header_hash
      ) outputs
      CROSS JOIN LATERAL (
        SELECT string_agg(encode(t.tx_id, 'hex'), ',' ORDER BY t.ordinal) AS tx_ids
        FROM node_landed_transactions t WHERE t.header_hash = b.header_hash
      ) members
      WHERE b.header_hash = ANY(${pg.array(byHashes(heads.map((head) => head.headerHash)))}::bytea[])`;
    const arrays = new Map(
      rows.map((row) => [
        Buffer.from(row.header_hash).toString("hex"),
        decodeArrays(row),
      ]),
    );
    return heads.map((head): Head & LandedBlockRow => ({
      ...head,
      ...arrays.get(head.headerHash)!,
    }));
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to read landed blocks"));

/** Every row, processed and removed. */
export const retrieveRows = Effect.flatMap(retrieveHeads, rowsOf);

export const insertRow = (row: LandedBlockRow) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const inserted = yield* sql<{ header_hash: Buffer }>`
      WITH inserted AS (
      INSERT INTO node_landed_blocks (header_hash, parent_header_hash,
        parent_utxos_root, utxos_root, kind, state, applied, spent,
        deposit_ids, withdrawals,
        forced_ids, transient_outrefs)
      VALUES (${Buffer.from(row.headerHash, "hex")},
        ${Buffer.from(row.parentHeaderHash, "hex")}, ${row.parentUtxosRoot},
        ${row.utxosRoot}, ${row.kind}, ${row.state}, ${row.applied},
        ${byteaArrayLiteral(row.spent)}::bytea[],
        ${byteaArrayLiteral(row.depositIds)}::bytea[],
        CAST(${JSON.stringify(row.withdrawals)} AS TEXT)::jsonb,
        ${byteaArrayLiteral(row.forcedIds)}::bytea[],
        ${row.transientOutrefs === undefined ? null : byteaArrayLiteral(row.transientOutrefs)}::bytea[])
      ON CONFLICT (header_hash) DO NOTHING
      RETURNING header_hash
      ), members AS (
        INSERT INTO node_landed_transactions (header_hash, ordinal, tx_id)
        SELECT header_hash, n, tx_id FROM inserted
        CROSS JOIN unnest(${byteaArrayLiteral(row.txIds)}::bytea[])
          WITH ORDINALITY AS members(tx_id, n)
      ), outputs AS (
        INSERT INTO node_landed_outputs (header_hash, ordinal, outref, output)
        SELECT header_hash, n, outref, output FROM inserted
        CROSS JOIN unnest(
          ${byteaArrayLiteral(row.produced.map((entry) => entry.outref))}::bytea[],
          ${byteaArrayLiteral(row.produced.map((entry) => entry.output))}::bytea[]
        ) WITH ORDINALITY AS produced(outref, output, n)
      )
      SELECT header_hash FROM inserted`;
    if (inserted.length !== 1)
      return yield* Effect.fail(
        failure("A landed block was processed twice", row.headerHash),
      );
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to record a landed block"),
  );

export const deleteRows = (hashes: readonly string[]) =>
  Effect.gen(function* () {
    if (hashes.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    yield* sql`DELETE FROM node_landed_blocks
      WHERE header_hash = ANY(${pg.array(byHashes(hashes))}::bytea[])`;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to delete landed blocks"));

/** Moves rows between `processed` and `removed`. */
export const setState = (
  hashes: readonly string[],
  state: LandedBlockRow["state"],
) =>
  Effect.gen(function* () {
    if (hashes.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    yield* sql`UPDATE node_landed_blocks SET state = ${state}
      WHERE header_hash = ANY(${pg.array(byHashes(hashes))}::bytea[])`;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to move landed blocks"));

export const markApplied = (hashes: readonly string[]) =>
  Effect.gen(function* () {
    if (hashes.length === 0) return;
    const sql = yield* SqlClient.SqlClient;
    const pg = sql as PgClient;
    yield* sql`UPDATE node_landed_blocks SET applied = true
      WHERE header_hash = ANY(${pg.array(byHashes(hashes))}::bytea[])`;
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to mark landed blocks"));

export type RawFrontier = { header_hash: Buffer; utxos_root: string };

export const decodeFrontier = (row: RawFrontier): HeaderRoot => ({
  headerHash: Buffer.from(row.header_hash).toString("hex"),
  utxosRoot: row.utxos_root,
});

/** The header whose post-state `confirmed_ledger` holds. */
export const Frontier = {
  retrieve: Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [row] = yield* sql<RawFrontier>`
      SELECT header_hash, utxos_root FROM ${sql(frontierTableName)}`;
    return row === undefined ? undefined : decodeFrontier(row);
  }).pipe(
    sqlErrorToDatabaseError(
      frontierTableName,
      `Failed to read ${frontierTableName}`,
    ),
  ),
  /** Moves the frontier to `value`. */
  upsert: (value: HeaderRoot) =>
    Effect.gen(function* () {
      const sql = yield* SqlClient.SqlClient;
      yield* sql`
        INSERT INTO ${sql(frontierTableName)} (id, header_hash, utxos_root)
        VALUES (true, ${Buffer.from(value.headerHash, "hex")}, ${value.utxosRoot})
        ON CONFLICT (id) DO UPDATE SET header_hash = EXCLUDED.header_hash,
          utxos_root = EXCLUDED.utxos_root,
          updated_at = NOW()`;
    }).pipe(
      sqlErrorToDatabaseError(
        frontierTableName,
        `Failed to write ${frontierTableName}`,
      ),
    ),
};
