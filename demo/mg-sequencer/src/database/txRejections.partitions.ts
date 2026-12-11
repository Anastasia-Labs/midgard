import { SqlClient, type SqlError } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { byteaArray, insertableParts } from "./utils/statement-size.js";

const DAY_MS = 86_400_000;
const PARTITION_LOCK_KEY = "midgard-node:tx_rejections_partitions";
const DEFAULT_LOOKBACK_DAYS = 1;
const DEFAULT_LOOKAHEAD_DAYS = 7;

export const TX_REJECTIONS_TABLE = "tx_rejections";
export const TX_REJECTION_CAUSES_TABLE = "tx_rejection_causes";
export const TX_REJECTIONS_DEFAULT_PARTITION = "tx_rejections_default";
export const TX_REJECTION_CAUSES_DEFAULT_PARTITION =
  "tx_rejection_causes_default";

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

const ensureSingleRejectionsPartitionInTx = (
  sql: SqlClient.SqlClient,
  bounds: UtcDayBounds,
): Effect.Effect<string | undefined, SqlError.SqlError> =>
  Effect.gen(function* () {
    const partName = `${TX_REJECTIONS_TABLE}_p_${bounds.key}`;
    const [existing] = yield* sql<{ readonly exists: boolean }>`
      SELECT to_regclass(${`public.${partName}`}) IS NOT NULL AS exists`;
    if (existing?.exists === true) return undefined;

    const moved = yield* sql<{
      readonly tx_id: Buffer;
      readonly reject_code: string;
      readonly reject_detail: string | null;
      readonly created_at: Date;
    }>`
      DELETE FROM public.tx_rejections_default
      WHERE created_at >= ${bounds.startIso}::timestamptz
        AND created_at < ${bounds.endIso}::timestamptz
      RETURNING tx_id, reject_code, reject_detail, created_at`;

    yield* sql.unsafe(
      `CREATE TABLE IF NOT EXISTS public."${partName}" PARTITION OF public.${TX_REJECTIONS_TABLE} FOR VALUES FROM ('${bounds.startIso}') TO ('${bounds.endIso}')`,
    );

    if (moved.length > 0) {
      for (const part of insertableParts(moved)) {
        yield* sql`INSERT INTO public.tx_rejections ${sql.insert(part)}`;
      }
    }
    return partName;
  });

const ensureSingleCausesPartitionInTx = (
  sql: SqlClient.SqlClient,
  bounds: UtcDayBounds,
): Effect.Effect<string | undefined, SqlError.SqlError> =>
  Effect.gen(function* () {
    const partName = `${TX_REJECTION_CAUSES_TABLE}_p_${bounds.key}`;
    const [existing] = yield* sql<{ readonly exists: boolean }>`
      SELECT to_regclass(${`public.${partName}`}) IS NOT NULL AS exists`;
    if (existing?.exists === true) return undefined;

    const moved = yield* sql<{
      readonly tx_id: Buffer;
      readonly cause_tx_id: Buffer;
      readonly created_at: Date;
    }>`
      DELETE FROM public.tx_rejection_causes_default
      WHERE created_at >= ${bounds.startIso}::timestamptz
        AND created_at < ${bounds.endIso}::timestamptz
      RETURNING tx_id, cause_tx_id, created_at`;

    yield* sql.unsafe(
      `CREATE TABLE IF NOT EXISTS public."${partName}" PARTITION OF public.${TX_REJECTION_CAUSES_TABLE} FOR VALUES FROM ('${bounds.startIso}') TO ('${bounds.endIso}')`,
    );

    if (moved.length > 0) {
      for (const part of insertableParts(moved)) {
        yield* sql`INSERT INTO public.tx_rejection_causes ${sql.insert(part)}`;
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
    yield* sql`SELECT pg_advisory_xact_lock(hashtext(${PARTITION_LOCK_KEY}))`;
    const created: string[] = [];
    for (const bounds of uniqueBounds) {
      const rejPart = yield* ensureSingleRejectionsPartitionInTx(sql, bounds);
      if (rejPart !== undefined) created.push(rejPart);
      const causePart = yield* ensureSingleCausesPartitionInTx(sql, bounds);
      if (causePart !== undefined) created.push(causePart);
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

/** Ensures UTC daily partitions exist for the explicit `dates`. */
export const ensurePartitionsForDays = (
  dates: readonly Date[],
): Effect.Effect<readonly string[], DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return yield* sql.withTransaction(ensurePartitionsInTx(sql, dates));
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

const listChildPartitionsInTx = (
  sql: SqlClient.SqlClient,
  parentTable: string,
): Effect.Effect<readonly string[], SqlError.SqlError> =>
  sql<{ readonly name: string }>`
    SELECT child.relname AS name
    FROM pg_inherits inh
    JOIN pg_class parent ON parent.oid = inh.inhparent
    JOIN pg_class child ON child.oid = inh.inhrelid
    JOIN pg_namespace ns ON ns.oid = parent.relnamespace
    WHERE ns.nspname = 'public' AND parent.relname = ${parentTable}
    ORDER BY child.relname ASC`.pipe(
    Effect.map((rows) => rows.map((row) => row.name)),
  );

/**
 * Drops every UTC daily partition of `tx_rejections` and `tx_rejection_causes`
 * whose exclusive upper bound is `<= cutoff` via instant $O(1)$ `DROP TABLE`,
 * and cleans up any out-of-window rows that landed in the default partitions.
 */
export const prunePartitionsOlderThan = (
  cutoff: Date,
): Effect.Effect<PrunedRejectionPartitions, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return yield* sql.withTransaction(
      Effect.gen(function* () {
        yield* sql`SELECT pg_advisory_xact_lock(hashtext(${PARTITION_LOCK_KEY}))`;

        const rejectionChildren = yield* listChildPartitionsInTx(
          sql,
          TX_REJECTIONS_TABLE,
        );
        const droppedRejectionPartitions: string[] = [];
        for (const name of rejectionChildren) {
          const dayEnd = parsePartitionDayEnd(name, TX_REJECTIONS_TABLE);
          if (dayEnd !== null && dayEnd.getTime() <= cutoff.getTime()) {
            yield* sql.unsafe(`DROP TABLE IF EXISTS public."${name}"`);
            droppedRejectionPartitions.push(name);
          }
        }

        const causeChildren = yield* listChildPartitionsInTx(
          sql,
          TX_REJECTION_CAUSES_TABLE,
        );
        const droppedCausePartitions: string[] = [];
        for (const name of causeChildren) {
          const dayEnd = parsePartitionDayEnd(name, TX_REJECTION_CAUSES_TABLE);
          if (dayEnd !== null && dayEnd.getTime() <= cutoff.getTime()) {
            yield* sql.unsafe(`DROP TABLE IF EXISTS public."${name}"`);
            droppedCausePartitions.push(name);
          }
        }

        const deletedDefault = yield* sql<{ readonly tx_id: Buffer }>`
          DELETE FROM public.tx_rejections_default
          WHERE created_at < ${cutoff}
          RETURNING tx_id`;
        if (deletedDefault.length > 0) {
          const deletedIds = deletedDefault.map((row) => row.tx_id);
          yield* sql`
            DELETE FROM public.tx_rejection_causes_default
            WHERE created_at < ${cutoff}
               OR tx_id = ANY(${byteaArray(sql, deletedIds)}::bytea[])`;
        } else {
          yield* sql`
            DELETE FROM public.tx_rejection_causes_default
            WHERE created_at < ${cutoff}`;
        }

        return {
          droppedRejectionPartitions,
          droppedCausePartitions,
          prunedDefaultRows: deletedDefault.length,
        };
      }),
    );
  }).pipe(
    Effect.withLogSpan(`prunePartitionsOlderThan ${TX_REJECTIONS_TABLE}`),
    sqlErrorToDatabaseError(
      TX_REJECTIONS_TABLE,
      "Failed to drop expired tx_rejections partitions",
    ),
  );
