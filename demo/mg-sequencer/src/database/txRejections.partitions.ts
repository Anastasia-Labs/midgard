import { SqlClient, type SqlError } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { insertableParts } from "./utils/statement-size.js";

const DAY_MS = 86_400_000;
const PARTITION_LOCK_KEY = "midgard-node:tx_rejections_partitions";
const DEFAULT_LOOKBACK_DAYS = 1;
const DEFAULT_LOOKAHEAD_DAYS = 7;

export const TX_REJECTIONS_TABLE = "tx_rejections";
export const TX_REJECTION_CAUSES_TABLE = "tx_rejection_causes";
export const TX_REJECTIONS_DEFAULT_PARTITION = "tx_rejections_default";
export const TX_REJECTION_CAUSES_DEFAULT_PARTITION =
  "tx_rejection_causes_default";

type PartitionTableSpec = Readonly<{
  parentTable: typeof TX_REJECTIONS_TABLE | typeof TX_REJECTION_CAUSES_TABLE;
  defaultTable:
    | typeof TX_REJECTIONS_DEFAULT_PARTITION
    | typeof TX_REJECTION_CAUSES_DEFAULT_PARTITION;
}>;

type PartitionRow =
  | Readonly<{
      tx_id: Buffer;
      reject_code: string;
      reject_detail: string | null;
      created_at: Date;
    }>
  | Readonly<{
      tx_id: Buffer;
      cause_tx_id: Buffer;
      created_at: Date;
    }>;

const CAUSES_SPEC: PartitionTableSpec = {
  parentTable: TX_REJECTION_CAUSES_TABLE,
  defaultTable: TX_REJECTION_CAUSES_DEFAULT_PARTITION,
};

const REJECTIONS_SPEC: PartitionTableSpec = {
  parentTable: TX_REJECTIONS_TABLE,
  defaultTable: TX_REJECTIONS_DEFAULT_PARTITION,
};

// Always process causes before rejections to match deleteWithTracedRejections
// and clear lock ordering whenever multiple tables are visited in one tx.
const PARTITION_TABLE_SPECS: readonly PartitionTableSpec[] = [
  CAUSES_SPEC,
  REJECTIONS_SPEC,
];

export type UtcDayBounds = Readonly<{
  key: string;
  startIso: string;
  endIso: string;
  endDate: Date;
}>;

export const utcDayBounds = (date: Date): UtcDayBounds => {
  const year = date.getUTCFullYear();
  const month = date.getUTCMonth();
  const day = date.getUTCDate();
  const startDate = new Date(Date.UTC(year, month, day));
  const endDate = new Date(Date.UTC(year, month, day + 1));
  const key = [
    year.toString().padStart(4, "0"),
    (month + 1).toString().padStart(2, "0"),
    day.toString().padStart(2, "0"),
  ].join("");
  return {
    key,
    startIso: startDate.toISOString(),
    endIso: endDate.toISOString(),
    endDate,
  };
};

export const txRejectionsPartitionName = (date: Date): string =>
  `${TX_REJECTIONS_TABLE}_p_${utcDayBounds(date).key}`;

export const txRejectionCausesPartitionName = (date: Date): string =>
  `${TX_REJECTION_CAUSES_TABLE}_p_${utcDayBounds(date).key}`;

const parsePartitionDayEnd = (
  partitionName: string,
  tablePrefix: string,
): Date | null => {
  const match = new RegExp(
    `^${tablePrefix}_p_(\\d{4})(\\d{2})(\\d{2})$`,
    "u",
  ).exec(partitionName);
  if (match === null) return null;
  const year = Number(match[1]);
  const month = Number(match[2]);
  const day = Number(match[3]);
  const start = new Date(Date.UTC(year, month - 1, day));
  if (
    start.getUTCFullYear() !== year ||
    start.getUTCMonth() !== month - 1 ||
    start.getUTCDate() !== day
  ) {
    return null;
  }
  return new Date(Date.UTC(year, month - 1, day + 1));
};

const dedupeDayBounds = (dates: readonly Date[]): readonly UtcDayBounds[] => {
  const byKey = new Map<string, UtcDayBounds>();
  for (const date of dates) {
    const bounds = utcDayBounds(date);
    byKey.set(bounds.key, bounds);
  }
  return [...byKey.values()].sort((a, b) =>
    a.key < b.key ? -1 : a.key > b.key ? 1 : 0,
  );
};

const windowDates = (
  centerDate: Date,
  lookbackDays = DEFAULT_LOOKBACK_DAYS,
  lookaheadDays = DEFAULT_LOOKAHEAD_DAYS,
): readonly Date[] => {
  const baseMs = centerDate.getTime();
  const dates: Date[] = [];
  for (let offset = -lookbackDays; offset <= lookaheadDays; offset += 1) {
    dates.push(new Date(baseMs + offset * DAY_MS));
  }
  return dates;
};

const listChildPartitions = (
  sql: SqlClient.SqlClient,
): Effect.Effect<
  readonly Readonly<{ parent: string; name: string }>[],
  SqlError.SqlError
> =>
  sql<{ readonly parent: string; readonly name: string }>`
    SELECT parent.relname AS parent, child.relname AS name
    FROM pg_inherits inh
    JOIN pg_class parent ON parent.oid = inh.inhparent
    JOIN pg_class child ON child.oid = inh.inhrelid
    JOIN pg_namespace ns ON ns.oid = parent.relnamespace
    WHERE ns.nspname = 'public'
      AND parent.relname IN (${TX_REJECTIONS_TABLE}, ${TX_REJECTION_CAUSES_TABLE})
    ORDER BY parent.relname ASC, child.relname ASC`;

const findMissingPartitions = (
  sql: SqlClient.SqlClient,
  uniqueBounds: readonly UtcDayBounds[],
): Effect.Effect<
  readonly Readonly<{ spec: PartitionTableSpec; bounds: UtcDayBounds }>[],
  SqlError.SqlError
> =>
  Effect.map(listChildPartitions(sql), (children) => {
    const existing = new Set(children.map((row) => row.name));
    const missing: { spec: PartitionTableSpec; bounds: UtcDayBounds }[] = [];
    for (const spec of PARTITION_TABLE_SPECS) {
      for (const bounds of uniqueBounds) {
        const partName = `${spec.parentTable}_p_${bounds.key}`;
        if (!existing.has(partName)) {
          missing.push({ spec, bounds });
        }
      }
    }
    return missing;
  });

const ensureSinglePartitionInTx = (
  sql: SqlClient.SqlClient,
  spec: PartitionTableSpec,
  bounds: UtcDayBounds,
): Effect.Effect<string | undefined, SqlError.SqlError> =>
  Effect.gen(function* () {
    const partName = `${spec.parentTable}_p_${bounds.key}`;
    const [existing] = yield* sql<{ readonly exists: boolean }>`
      SELECT to_regclass(${`public.${partName}`}) IS NOT NULL AS exists`;
    if (existing?.exists === true) return undefined;

    // Acquire ACCESS EXCLUSIVE on parent before default child on the rare
    // missing-partition path: prevents parent->child lock inversion with live
    // DML, prevents ROW EXCLUSIVE -> ACCESS EXCLUSIVE lock-upgrade deadlocks,
    // and prevents rows racing into *_default before CREATE TABLE (23514).
    yield* sql.unsafe(
      `LOCK TABLE public.${spec.parentTable}, public.${spec.defaultTable} IN ACCESS EXCLUSIVE MODE`,
    );

    const moved = yield* sql<PartitionRow>`
      DELETE FROM public.${sql(spec.defaultTable)}
      WHERE created_at >= ${bounds.startIso}::timestamptz
        AND created_at < ${bounds.endIso}::timestamptz
      RETURNING *`;

    yield* sql.unsafe(
      `CREATE TABLE IF NOT EXISTS public."${partName}" PARTITION OF public.${spec.parentTable} FOR VALUES FROM ('${bounds.startIso}') TO ('${bounds.endIso}')`,
    );

    if (moved.length > 0) {
      for (const part of insertableParts(moved)) {
        yield* sql`INSERT INTO public.${sql(spec.parentTable)} ${sql.insert(part)}`;
      }
    }
    return partName;
  });

/**
 * Ensures UTC daily partitions exist for `dates` on both `tx_rejections` and
 * `tx_rejection_causes` inside the caller's open transaction.
 */
export const ensurePartitionsInTx = (
  sql: SqlClient.SqlClient,
  dates: readonly Date[],
): Effect.Effect<readonly string[], SqlError.SqlError> =>
  Effect.gen(function* () {
    const uniqueBounds = dedupeDayBounds(dates);
    if (uniqueBounds.length === 0) return [];
    const missing = yield* findMissingPartitions(sql, uniqueBounds);
    if (missing.length === 0) return [];
    yield* sql`SELECT pg_advisory_xact_lock(hashtext(${PARTITION_LOCK_KEY}))`;
    const created: string[] = [];
    for (const { spec, bounds } of missing) {
      const part = yield* ensureSinglePartitionInTx(sql, spec, bounds);
      if (part !== undefined) created.push(part);
    }
    return created;
  });

/**
 * Ensures UTC daily partitions exist for `[centerDate - lookbackDays .. centerDate + lookaheadDays]`
 * inside the caller's open transaction (used by `NodeSchema.ensure`).
 */
export const ensurePartitionsForWindowInTx = (
  sql: SqlClient.SqlClient,
  centerDate: Date = new Date(),
  options?: Readonly<{ lookbackDays?: number; lookaheadDays?: number }>,
): Effect.Effect<readonly string[], SqlError.SqlError> =>
  ensurePartitionsInTx(
    sql,
    windowDates(centerDate, options?.lookbackDays, options?.lookaheadDays),
  );

/**
 * Ensures UTC daily partitions exist for the explicit `dates`. Short-circuits
 * with a single `pg_inherits` check when all requested partitions already
 * exist, and creates each missing partition in its own short transaction so
 * both parent tables are never exclusively locked together.
 */
export const ensurePartitionsForDays = (
  dates: readonly Date[],
): Effect.Effect<readonly string[], DatabaseError, Database> =>
  Effect.gen(function* () {
    const uniqueBounds = dedupeDayBounds(dates);
    if (uniqueBounds.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const missing = yield* findMissingPartitions(sql, uniqueBounds);
    if (missing.length === 0) return [];
    const created: string[] = [];
    for (const { spec, bounds } of missing) {
      const part = yield* sql.withTransaction(
        Effect.gen(function* () {
          yield* sql`SELECT pg_advisory_xact_lock(hashtext(${PARTITION_LOCK_KEY}))`;
          return yield* ensureSinglePartitionInTx(sql, spec, bounds);
        }),
      );
      if (part !== undefined) created.push(part);
    }
    return created;
  }).pipe(
    Effect.withLogSpan(`ensurePartitionsForDays ${TX_REJECTIONS_TABLE}`),
    sqlErrorToDatabaseError(
      TX_REJECTIONS_TABLE,
      "Failed to provision tx_rejections daily partitions",
    ),
  );

/**
 * Proactively provisions UTC daily partitions around `centerDate`
 * (default: yesterday through 7 days ahead) so live inserts never spill into
 * the default partition.
 */
export const ensurePartitionsForWindow = (
  centerDate: Date = new Date(),
  options?: Readonly<{ lookbackDays?: number; lookaheadDays?: number }>,
): Effect.Effect<readonly string[], DatabaseError, Database> =>
  ensurePartitionsForDays(
    windowDates(centerDate, options?.lookbackDays, options?.lookaheadDays),
  );

export type PrunedRejectionPartitions = Readonly<{
  droppedRejectionPartitions: readonly string[];
  droppedCausePartitions: readonly string[];
  prunedDefaultRows: number;
}>;

const dropSinglePartition = (
  sql: SqlClient.SqlClient,
  partitionName: string,
): Effect.Effect<boolean, SqlError.SqlError> =>
  sql.withTransaction(
    Effect.gen(function* () {
      yield* sql`SELECT pg_advisory_xact_lock(hashtext(${PARTITION_LOCK_KEY}))`;
      const [existing] = yield* sql<{ readonly exists: boolean }>`
        SELECT to_regclass(${`public.${partitionName}`}) IS NOT NULL AS exists`;
      if (existing?.exists !== true) return false;
      yield* sql.unsafe(`DROP TABLE IF EXISTS public."${partitionName}"`);
      return true;
    }),
  );

/**
 * Drops every UTC daily partition of `tx_rejection_causes` and `tx_rejections`
 * whose exclusive upper bound is `<= cutoff` via instant $O(1)$ `DROP TABLE`
 * in separate per-partition transactions (so both parent tables are never
 * locked together, eliminating AB-BA deadlocks with concurrent DML), then
 * cleans up any expired rows in the default partitions.
 */
export const prunePartitionsOlderThan = (
  cutoff: Date,
): Effect.Effect<PrunedRejectionPartitions, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const children = yield* listChildPartitions(sql);
    const expiredCauseNames: string[] = [];
    const expiredRejectionNames: string[] = [];
    for (const { parent, name } of children) {
      const dayEnd = parsePartitionDayEnd(name, parent);
      if (dayEnd !== null && dayEnd.getTime() <= cutoff.getTime()) {
        if (parent === TX_REJECTION_CAUSES_TABLE) {
          expiredCauseNames.push(name);
        } else if (parent === TX_REJECTIONS_TABLE) {
          expiredRejectionNames.push(name);
        }
      }
    }

    const droppedCausePartitions: string[] = [];
    for (const name of expiredCauseNames) {
      if (yield* dropSinglePartition(sql, name)) {
        droppedCausePartitions.push(name);
      }
    }

    const droppedRejectionPartitions: string[] = [];
    for (const name of expiredRejectionNames) {
      if (yield* dropSinglePartition(sql, name)) {
        droppedRejectionPartitions.push(name);
      }
    }

    const prunedDefaultRows = yield* sql.withTransaction(
      Effect.gen(function* () {
        yield* sql`
          DELETE FROM public.tx_rejection_causes_default
          WHERE created_at < ${cutoff}
             OR tx_id IN (
               SELECT tx_id FROM public.tx_rejections_default
               WHERE created_at < ${cutoff}
             )`;
        const deletedDefault = yield* sql<{ readonly tx_id: Buffer }>`
          DELETE FROM public.tx_rejections_default
          WHERE created_at < ${cutoff}
          RETURNING tx_id`;
        return deletedDefault.length;
      }),
    );

    return {
      droppedRejectionPartitions,
      droppedCausePartitions,
      prunedDefaultRows,
    };
  }).pipe(
    Effect.withLogSpan(`prunePartitionsOlderThan ${TX_REJECTIONS_TABLE}`),
    sqlErrorToDatabaseError(
      TX_REJECTIONS_TABLE,
      "Failed to drop expired tx_rejections partitions",
    ),
  );
