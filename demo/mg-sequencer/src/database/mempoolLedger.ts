import { SqlClient } from "@effect/sql";
import { Address } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import * as DepositsDB from "./deposits.js";
import { orphanedAdmission } from "./l1-admission-identity.js";
import {
  clearTable,
  DatabaseError,
  logDatabaseError,
  sqlErrorToDatabaseError,
} from "./utils/common.js";
import * as Ledger from "./utils/ledger.js";
import { byteaArray, insertableParts } from "./utils/statement-size.js";
import { retrievePendingLedgerOutRefHexes } from "./withdrawals.restore-corrected-classification.js";

export const tableName = "mempool_ledger";

export enum Columns {
  TX_ID = Ledger.Columns.TX_ID,
  OUTREF = Ledger.Columns.OUTREF,
  OUTPUT = Ledger.Columns.OUTPUT,
  ADDRESS = Ledger.Columns.ADDRESS,
  SOURCE_EVENT_ID = "source_event_id",
  TIMESTAMPTZ = Ledger.Columns.TIMESTAMPTZ,
}

export type EntryNoTimeStamp = {
  [Columns.TX_ID]: Buffer;
  [Columns.OUTREF]: Buffer;
  [Columns.OUTPUT]: Buffer;
  [Columns.ADDRESS]: Address;
  [Columns.SOURCE_EVENT_ID]: Buffer | null;
};

export type EntryWithTimeStamp = EntryNoTimeStamp & {
  [Columns.TIMESTAMPTZ]: Date;
};

export type Entry = EntryNoTimeStamp | EntryWithTimeStamp;

export type DepositEntry = EntryNoTimeStamp & {
  [Columns.SOURCE_EVENT_ID]: Buffer;
};

const normalizeEntry = (entry: Ledger.Entry | Entry): EntryNoTimeStamp => ({
  [Columns.TX_ID]: entry[Ledger.Columns.TX_ID],
  [Columns.OUTREF]: entry[Ledger.Columns.OUTREF],
  [Columns.OUTPUT]: entry[Ledger.Columns.OUTPUT],
  [Columns.ADDRESS]: entry[Ledger.Columns.ADDRESS],
  [Columns.SOURCE_EVENT_ID]:
    Columns.SOURCE_EVENT_ID in entry
      ? (entry[Columns.SOURCE_EVENT_ID] ?? null)
      : null,
});

export const insert = (
  entries: readonly (Ledger.Entry | Entry)[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to insert Ledger UTxOs`);
    if (entries.length <= 0) {
      return;
    }
    const sql = yield* SqlClient.SqlClient;
    const normalized = entries.map(normalizeEntry);
    for (const part of insertableParts(normalized))
      yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert(part)}
        ON CONFLICT (${sql(Columns.OUTREF)}) DO NOTHING`;
  }).pipe(
    Effect.withLogSpan(`insertEntries ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "insertEntries", e),
    ),
    sqlErrorToDatabaseError(tableName, "Failed to insert given UTxOs"),
  );

export const insertDepositEntriesStrict = (
  entries: readonly DepositEntry[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (entries.length <= 0) {
      return;
    }
    const sql = yield* SqlClient.SqlClient;
    let inserted = 0;
    for (const part of insertableParts(entries))
      inserted += (yield* sql`
        INSERT INTO ${sql(tableName)} ${sql.insert(part)}
        RETURNING ${sql(Columns.SOURCE_EVENT_ID)}`).length;
    if (inserted !== entries.length) {
      return yield* Effect.fail(
        new DatabaseError({
          table: tableName,
          message:
            "Failed to insert projected deposit UTxOs into mempool_ledger exactly once",
          cause: `requested=${entries.length},inserted=${inserted}`,
        }),
      );
    }
  }).pipe(
    Effect.withLogSpan(`insertDepositEntriesStrict ${tableName}`),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to insert projected deposits into mempool_ledger",
    ),
  );

export const reconcileDepositEntries = (
  entries: readonly DepositEntry[],
): Effect.Effect<number, DatabaseError, Database> =>
  Effect.gen(function* () {
    if (entries.length <= 0) {
      return 0;
    }
    const sql = yield* SqlClient.SqlClient;
    let reconciled = 0;
    for (const part of insertableParts(entries))
      reconciled += (yield* sql`
      INSERT INTO ${sql(tableName)} ${sql.insert(part)}
      ON CONFLICT (${sql(Columns.SOURCE_EVENT_ID)})
        WHERE ${sql(Columns.SOURCE_EVENT_ID)} IS NOT NULL
      DO UPDATE SET
        ${sql(Columns.SOURCE_EVENT_ID)} =
          ${sql(tableName)}.${sql(Columns.SOURCE_EVENT_ID)}
      WHERE ${sql(tableName)}.${sql(Columns.TX_ID)} = EXCLUDED.${sql(
        Columns.TX_ID,
      )}
        AND ${sql(tableName)}.${sql(Columns.OUTREF)} = EXCLUDED.${sql(
          Columns.OUTREF,
        )}
        AND ${sql(tableName)}.${sql(Columns.OUTPUT)} = EXCLUDED.${sql(
          Columns.OUTPUT,
        )}
        AND ${sql(tableName)}.${sql(Columns.ADDRESS)} = EXCLUDED.${sql(
          Columns.ADDRESS,
        )}
      RETURNING ${sql(Columns.SOURCE_EVENT_ID)}
    `).length;
    if (reconciled !== entries.length) {
      return yield* Effect.fail(
        new DatabaseError({
          table: tableName,
          message:
            "Failed to reconcile projected deposits because an existing source_event_id row does not match the requested projection payload",
          cause: `requested=${entries.length},reconciled=${reconciled}`,
        }),
      );
    }
    return reconciled;
  }).pipe(
    Effect.withLogSpan(`reconcileDepositEntries ${tableName}`),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to reconcile projected deposits into mempool_ledger",
    ),
  );

export const retrieve: Effect.Effect<
  readonly EntryWithTimeStamp[],
  DatabaseError,
  Database
> = Effect.gen(function* () {
  yield* Effect.logDebug(`${tableName} db: attempt to retrieveEntries`);
  const sql = yield* SqlClient.SqlClient;
  return yield* sql<EntryWithTimeStamp>`SELECT * FROM ${sql(tableName)}`;
}).pipe(
  Effect.withLogSpan(`retrieveEntries ${tableName}`),
  Effect.tapErrorTag("SqlError", (e) =>
    logDatabaseError(tableName, "retrieveEntries", e),
  ),
  sqlErrorToDatabaseError(tableName, "Failed to retrieve the whole ledger"),
);

/**
 * SQL condition: the working-ledger row (joined to the deposit it projects,
 * if any) is spendable: no deposit projects it, or its deposit is assigned
 * to a header and its follower admission is still on the chain. A deposit
 * whose admission left the chain (an orphan) projects no spendable output,
 * so admission rejects a spend of it as a missing input.
 */
export const spendablePredicate = (sql: SqlClient.SqlClient) => sql`
  (${sql(tableName)}.${sql(Columns.SOURCE_EVENT_ID)} IS NULL
    OR (${sql(DepositsDB.tableName)}.${sql(
      DepositsDB.Columns.PROJECTED_HEADER_HASH,
    )} IS NOT NULL
      AND NOT (${orphanedAdmission(sql, DepositsDB.tableName, "deposit")})))
`;

export const retrieveSpendable: Effect.Effect<
  readonly EntryWithTimeStamp[],
  DatabaseError,
  Database
> = Effect.gen(function* () {
  yield* Effect.logDebug(`${tableName} db: attempt to retrieve spendable`);
  const sql = yield* SqlClient.SqlClient;
  return yield* sql<EntryWithTimeStamp>`SELECT ${sql(tableName)}.* FROM ${sql(
    tableName,
  )}
    LEFT JOIN ${sql(DepositsDB.tableName)}
      ON ${sql(DepositsDB.tableName)}.${sql(DepositsDB.Columns.ID)}
       = ${sql(tableName)}.${sql(Columns.SOURCE_EVENT_ID)}
    WHERE ${spendablePredicate(sql)}`;
}).pipe(
  Effect.withLogSpan(`retrieveSpendable ${tableName}`),
  Effect.tapErrorTag("SqlError", (e) =>
    logDatabaseError(tableName, "retrieveSpendable", e),
  ),
  sqlErrorToDatabaseError(tableName, "Failed to retrieve spendable ledger"),
);

export const retrieveByAddress = (
  address: string,
): Effect.Effect<readonly EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(`${tableName} db: attempt to retrieve Ledger UTxOs`);
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<EntryWithTimeStamp>`SELECT * FROM ${sql(
      tableName,
    )} WHERE ${sql(Columns.ADDRESS)} = ${address}`;
  }).pipe(
    Effect.withLogSpan(`retrieveEntriesWithAddress ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveEntriesWithAddress", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      `Failed to retrieve UTxOs of address: ${address}`,
    ),
  );

/**
 * The wallet view of an address: its spendable entries, minus every outref a
 * pending withdrawal names. Admission refuses any spend of those
 * (`retrievePendingLedgerOutRefHexes` is the set it checks), so offering one
 * to a wallet only yields a transaction that is certain to be rejected.
 */
export const retrieveSpendableByAddress = (
  address: string,
): Effect.Effect<readonly EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    yield* Effect.logDebug(
      `${tableName} db: attempt to retrieve spendable Ledger UTxOs`,
    );
    const sql = yield* SqlClient.SqlClient;
    const entries = yield* sql<EntryWithTimeStamp>`SELECT ${sql(
      tableName,
    )}.* FROM ${sql(tableName)}
      LEFT JOIN ${sql(DepositsDB.tableName)}
        ON ${sql(DepositsDB.tableName)}.${sql(DepositsDB.Columns.ID)}
         = ${sql(tableName)}.${sql(Columns.SOURCE_EVENT_ID)}
      WHERE ${sql(tableName)}.${sql(Columns.ADDRESS)} = ${address}
        AND ${spendablePredicate(sql)}`;
    if (entries.length === 0) return entries;
    const pendingWithdrawalOutRefHexes =
      yield* retrievePendingLedgerOutRefHexes;
    return entries.filter(
      (entry) =>
        !pendingWithdrawalOutRefHexes.has(
          entry[Columns.OUTREF].toString("hex"),
        ),
    );
  }).pipe(
    Effect.withLogSpan(`retrieveSpendableByAddress ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveSpendableByAddress", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      `Failed to retrieve spendable UTxOs of address: ${address}`,
    ),
  );

export const retrieveByTxOutRefs = (
  outrefs: readonly Buffer[],
): Effect.Effect<readonly EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    if (outrefs.length === 0) {
      return [];
    }
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<EntryWithTimeStamp>`SELECT * FROM ${sql(
      tableName,
    )} WHERE ${sql(Columns.OUTREF)} = ANY(${byteaArray(sql, outrefs)}::bytea[])`;
  }).pipe(
    Effect.withLogSpan(`retrieveEntriesByOutRefs ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveEntriesByOutRefs", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to retrieve UTxOs for the given outrefs",
    ),
  );

export const retrieveSpendableByTxOutRefs = (
  outrefs: readonly Buffer[],
): Effect.Effect<readonly EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    if (outrefs.length === 0) {
      return [];
    }
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<EntryWithTimeStamp>`SELECT ${sql(
      tableName,
    )}.* FROM ${sql(tableName)}
      LEFT JOIN ${sql(DepositsDB.tableName)}
        ON ${sql(DepositsDB.tableName)}.${sql(DepositsDB.Columns.ID)}
         = ${sql(tableName)}.${sql(Columns.SOURCE_EVENT_ID)}
      WHERE ${sql(tableName)}.${sql(Columns.OUTREF)} = ANY(${byteaArray(sql, outrefs)}::bytea[])
        AND ${spendablePredicate(sql)}`;
  }).pipe(
    Effect.withLogSpan(`retrieveSpendableByTxOutRefs ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveSpendableByTxOutRefs", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to retrieve spendable UTxOs for the given outrefs",
    ),
  );

/**
 * The spendable outputs at the hex outrefs `keys`, read in chunks; a key with
 * no spendable row is absent from the result.
 */
export const spendableAt = (
  keys: ReadonlySet<string>,
): Effect.Effect<ReadonlyMap<string, Buffer>, DatabaseError, Database> =>
  Effect.gen(function* () {
    const outRefs = [...keys].map((key) => Buffer.from(key, "hex"));
    const spendable = new Map<string, Buffer>();
    for (let start = 0; start < outRefs.length; start += 1_000)
      for (const row of yield* retrieveSpendableByTxOutRefs(
        outRefs.slice(start, start + 1_000),
      ))
        spendable.set(
          row[Columns.OUTREF].toString("hex"),
          Buffer.from(row[Columns.OUTPUT]),
        );
    return spendable;
  });

export const retrieveBySourceEventIds = (
  eventIds: readonly Buffer[],
): Effect.Effect<readonly EntryWithTimeStamp[], DatabaseError, Database> =>
  Effect.gen(function* () {
    if (eventIds.length === 0) {
      return [];
    }
    const sql = yield* SqlClient.SqlClient;
    return yield* sql<EntryWithTimeStamp>`SELECT * FROM ${sql(
      tableName,
    )} WHERE ${sql(Columns.SOURCE_EVENT_ID)} = ANY(${byteaArray(sql, eventIds)}::bytea[])`;
  }).pipe(
    Effect.withLogSpan(`retrieveEntriesBySourceEventIds ${tableName}`),
    Effect.tapErrorTag("SqlError", (e) =>
      logDatabaseError(tableName, "retrieveEntriesBySourceEventIds", e),
    ),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to retrieve deposit-origin UTxOs by source event ids",
    ),
  );

export const clearUTxOs = (
  refs: readonly Buffer[],
): Effect.Effect<readonly Buffer[], DatabaseError, Database> =>
  Effect.gen(function* () {
    if (refs.length === 0) {
      return [];
    }
    const sql = yield* SqlClient.SqlClient;
    const deleted = yield* sql<{ [Columns.SOURCE_EVENT_ID]: Buffer }>`
      WITH deleted AS (
        DELETE FROM ${sql(tableName)}
        WHERE ${sql(Columns.OUTREF)} = ANY(${byteaArray(sql, refs)}::bytea[])
        RETURNING ${sql(Columns.SOURCE_EVENT_ID)}
      )
      SELECT ${sql(Columns.SOURCE_EVENT_ID)}
      FROM deleted
      WHERE ${sql(Columns.SOURCE_EVENT_ID)} IS NOT NULL
    `;
    return deleted.map((row) => row[Columns.SOURCE_EVENT_ID]);
  }).pipe(sqlErrorToDatabaseError(tableName, "Failed to delete given UTxOs"));

export const clear = clearTable(tableName);
