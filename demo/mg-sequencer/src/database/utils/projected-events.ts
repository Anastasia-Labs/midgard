import { SqlClient, SqlError } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../../services/database.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./common.js";
import { byteaArray } from "./statement-size.js";

type ProjectedEventError = DatabaseError | SqlError.SqlError;

export type ProjectedEventTable = {
  readonly tableName: string;
  readonly idColumn: string;
  readonly inclusionTimeColumn: string;
  readonly projectedHeaderHashColumn: string;
  readonly statusColumn: string;
  readonly awaitingStatus: string;
  readonly projectedStatus: string;
  readonly terminalStatus: string;
  readonly entitySingular: string;
  readonly entityPlural: string;
  readonly idLabel: string;
  readonly touchUpdatedAt?: boolean;
};

const pendingHeaderFilter = (
  sql: SqlClient.SqlClient,
  config: ProjectedEventTable,
  endTime: Date,
  statuses: readonly string[],
) => sql`${sql(config.projectedHeaderHashColumn)} IS NULL
    AND ${sql(config.inclusionTimeColumn)} <= ${endTime}
    ${statuses.length ? sql`AND ${sql(config.statusColumn)} IN ${sql.in(statuses)}` : sql``}`;

export const retrieveByProjectedHeaderHash = <Entry extends object>(
  config: ProjectedEventTable,
  headerHash: Buffer,
): Effect.Effect<readonly Entry[], ProjectedEventError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<Entry>`SELECT * FROM ${sql(config.tableName)}
      WHERE ${sql(config.projectedHeaderHashColumn)} = ${headerHash}
      ORDER BY ${sql(config.inclusionTimeColumn)} ASC, ${sql(
        config.idColumn,
      )} ASC`;
  });

export const retrievePendingHeaderCountUpTo = (
  config: ProjectedEventTable,
  endTime: Date,
  statuses: readonly string[] = [],
): Effect.Effect<number, ProjectedEventError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{
      readonly count: number;
    }>`SELECT COUNT(*)::int AS count
      FROM ${sql(config.tableName)}
      WHERE ${pendingHeaderFilter(sql, config, endTime, statuses)}`;
    return Number(rows[0]?.count ?? 0);
  });

export const retrievePendingHeaderEntriesUpTo = <Entry extends object>(
  config: ProjectedEventTable,
  endTime: Date,
  statuses: readonly string[] = [],
): Effect.Effect<readonly Entry[], ProjectedEventError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<Entry>`SELECT * FROM ${sql(config.tableName)}
      WHERE ${pendingHeaderFilter(sql, config, endTime, statuses)}
      ORDER BY ${sql(config.inclusionTimeColumn)} ASC, ${sql(
        config.idColumn,
      )} ASC`;
  });

/** Complete groups, never row pages: even the last returned instant includes every event. */
export const retrievePendingHeaderInstantCounts = (
  config: ProjectedEventTable,
  endTime: Date,
  limit: number,
  statuses: readonly string[] = [],
): Effect.Effect<
  readonly { readonly inclusionTimeMs: number; readonly count: number }[],
  ProjectedEventError,
  Database
> =>
  Effect.gen(function* () {
    if (
      !Number.isSafeInteger(limit) ||
      limit <= 0 ||
      !Number.isSafeInteger(endTime.getTime())
    )
      return yield* Effect.fail(
        new DatabaseError({
          table: config.tableName,
          message: "Invalid pending event instant query bound",
          cause: { limit, endTime },
        }),
      );
    const sql = yield* SqlClient.SqlClient;
    const instant = sql(config.inclusionTimeColumn);
    const rows = yield* sql<{ inclusion_time: Date; count: string }>`
      SELECT ${instant} AS inclusion_time, COUNT(*)::text AS count FROM ${sql(config.tableName)}
      WHERE ${pendingHeaderFilter(sql, config, endTime, statuses)}
      GROUP BY ${instant} ORDER BY ${instant} ASC LIMIT ${limit}`;
    return yield* Effect.forEach(rows, (row) => {
      const inclusionTimeMs = row.inclusion_time.getTime();
      const count = Number(row.count);
      return Number.isSafeInteger(inclusionTimeMs) &&
        Number.isSafeInteger(count) &&
        count > 0
        ? Effect.succeed({ inclusionTimeMs, count })
        : Effect.fail(
            new DatabaseError({
              table: config.tableName,
              message:
                "Pending event instant count is not a safe positive integer",
              cause: row,
            }),
          );
    });
  });

export const retrieveProjectedPendingHeaderEntries = <Entry extends object>(
  config: ProjectedEventTable,
  statuses: readonly string[],
): Effect.Effect<readonly Entry[], ProjectedEventError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<Entry>`SELECT * FROM ${sql(config.tableName)}
      WHERE ${sql(config.statusColumn)} IN ${sql.in(statuses)}
        AND ${sql(config.projectedHeaderHashColumn)} IS NULL
      ORDER BY ${sql(config.inclusionTimeColumn)} ASC, ${sql(
        config.idColumn,
      )} ASC`;
  });

export const markAwaitingAsProjected = (
  config: ProjectedEventTable,
  ids: readonly Buffer[],
): Effect.Effect<void, ProjectedEventError, Database> =>
  Effect.gen(function* () {
    if (ids.length <= 0) {
      return;
    }
    const sql = yield* SqlClient.SqlClient;
    const encoded = byteaArray(ids);
    const [updated] = yield* sql<{ count: number }>`
      WITH projected AS (
        UPDATE ${sql(config.tableName)}
        SET ${sql(config.statusColumn)} = ${config.projectedStatus}
            ${config.touchUpdatedAt ? sql`, updated_at = NOW()` : sql``}
        WHERE ${sql(config.idColumn)} = ANY(${encoded}::bytea[])
          AND ${sql(config.statusColumn)} = ${config.awaitingStatus}
          AND ${sql(config.projectedHeaderHashColumn)} IS NULL
        RETURNING 1
      )
      SELECT COUNT(*)::int AS count FROM projected`;
    if (updated?.count === ids.length) return;

    const currentRows = yield* sql<{
      id: Buffer;
      status: string;
      header: Buffer | null;
    }>`
      SELECT ${sql(config.idColumn)} AS id, ${sql(config.statusColumn)} AS status,
             ${sql(config.projectedHeaderHashColumn)} AS header
      FROM ${sql(config.tableName)} WHERE ${sql(config.idColumn)} = ANY(${encoded}::bytea[])`;
    if (currentRows.length !== ids.length) {
      return yield* Effect.fail(
        new DatabaseError({
          table: config.tableName,
          message: `Failed to mark awaiting ${config.entityPlural} as projected because at least one row no longer exists`,
          cause: `requested=${ids.length},found=${currentRows.length}`,
        }),
      );
    }

    for (const { id, status, header } of currentRows) {
      if (
        status !== config.projectedStatus &&
        status !== config.terminalStatus
      ) {
        return yield* Effect.fail(
          new DatabaseError({
            table: config.tableName,
            message: `Failed to mark awaiting ${config.entityPlural} as projected because at least one row is still not in a projected lifecycle state`,
            cause: `${config.idLabel}=${id.toString("hex")},status=${status}`,
          }),
        );
      }
      if (header !== null) {
        return yield* Effect.fail(
          new DatabaseError({
            table: config.tableName,
            message: `Failed to mark awaiting ${config.entityPlural} as projected because at least one row is already assigned to a header`,
            cause: `${config.idLabel}=${id.toString("hex")},projected_header_hash=${header.toString("hex")}`,
          }),
        );
      }
    }
  });

export type ProjectedEventAdapterMessages = {
  readonly retrieveByProjectedHeaderHash: string;
  readonly retrievePendingHeaderEntriesUpTo: string;
  readonly retrieveProjectedPendingHeaderEntries: string;
  readonly markAwaitingAsProjected: string;
};

export type ProjectedEventAdapterInput = {
  readonly config: ProjectedEventTable;
  readonly pendingHeaderStatuses?: readonly string[];
  readonly projectedPendingStatuses?: readonly string[];
  readonly messages: ProjectedEventAdapterMessages;
};

export const makeProjectedEventAdapter = <Entry extends object>({
  config,
  pendingHeaderStatuses = [],
  projectedPendingStatuses = [config.projectedStatus],
  messages,
}: ProjectedEventAdapterInput) => ({
  retrieveByProjectedHeaderHash: (
    headerHash: Buffer,
  ): Effect.Effect<readonly Entry[], DatabaseError, Database> =>
    retrieveByProjectedHeaderHash<Entry>(config, headerHash).pipe(
      Effect.withLogSpan(`retrieveByProjectedHeaderHash ${config.tableName}`),
      sqlErrorToDatabaseError(
        config.tableName,
        messages.retrieveByProjectedHeaderHash,
      ),
    ),
  retrievePendingHeaderCountUpTo: (
    endTime: Date,
  ): Effect.Effect<number, DatabaseError, Database> =>
    retrievePendingHeaderCountUpTo(config, endTime, pendingHeaderStatuses).pipe(
      Effect.withLogSpan(`retrievePendingHeaderCountUpTo ${config.tableName}`),
      sqlErrorToDatabaseError(
        config.tableName,
        messages.retrievePendingHeaderEntriesUpTo,
      ),
    ),
  retrievePendingHeaderEntriesUpTo: (
    endTime: Date,
  ): Effect.Effect<readonly Entry[], DatabaseError, Database> =>
    retrievePendingHeaderEntriesUpTo<Entry>(
      config,
      endTime,
      pendingHeaderStatuses,
    ).pipe(
      Effect.withLogSpan(
        `retrievePendingHeaderEntriesUpTo ${config.tableName}`,
      ),
      sqlErrorToDatabaseError(
        config.tableName,
        messages.retrievePendingHeaderEntriesUpTo,
      ),
    ),
  retrievePendingHeaderInstantCounts: (endTime: Date, limit: number) =>
    retrievePendingHeaderInstantCounts(
      config,
      endTime,
      limit,
      pendingHeaderStatuses,
    ).pipe(
      sqlErrorToDatabaseError(
        config.tableName,
        "Failed to retrieve complete pending event instant counts",
      ),
    ),
  retrieveProjectedPendingHeaderEntries: (): Effect.Effect<
    readonly Entry[],
    DatabaseError,
    Database
  > =>
    retrieveProjectedPendingHeaderEntries<Entry>(
      config,
      projectedPendingStatuses,
    ).pipe(
      Effect.withLogSpan(
        `retrieveProjectedPendingHeaderEntries ${config.tableName}`,
      ),
      sqlErrorToDatabaseError(
        config.tableName,
        messages.retrieveProjectedPendingHeaderEntries,
      ),
    ),
  markAwaitingAsProjected: (
    ids: readonly Buffer[],
  ): Effect.Effect<void, DatabaseError, Database> =>
    markAwaitingAsProjected(config, ids).pipe(
      Effect.withLogSpan(`markAwaitingAsProjected ${config.tableName}`),
      sqlErrorToDatabaseError(
        config.tableName,
        messages.markAwaitingAsProjected,
      ),
    ),
});
