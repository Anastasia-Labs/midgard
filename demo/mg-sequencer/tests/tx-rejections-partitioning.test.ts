import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { TxRejectionsDB } from "../src/database/index.js";
import {
  deterministicFixtureTxHash,
  provideDatabaseLayers,
  resetApplicationTables,
} from "./utils.js";

const runDb = <A, E>(eff: Effect.Effect<A, E, never>) => Effect.runPromise(eff);

const withReset = <A, E>(body: Effect.Effect<A, E, SqlClient.SqlClient>) =>
  runDb(
    provideDatabaseLayers(
      Effect.gen(function* () {
        yield* resetApplicationTables;
        return yield* body.pipe(
          Effect.ensuring(Effect.orDie(resetApplicationTables)),
        );
      }),
    ) as Effect.Effect<A, E, never>,
  );

describe("tx_rejections daily range partitioning and O(1) partition-drop retention", () => {
  it("routes inserts into provisioned UTC daily partitions without cloning created_at indexes onto daily partitions", async () => {
    const fixedDay = new Date("2025-03-15T12:00:00.000Z");
    const expectedFixedRejPart =
      TxRejectionsDB.txRejectionsPartitionName(fixedDay);
    const expectedFixedCausePart =
      TxRejectionsDB.txRejectionCausesPartitionName(fixedDay);

    await withReset(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        const created = yield* TxRejectionsDB.ensurePartitionsForDays([
          fixedDay,
        ]);
        expect(created).toEqual([expectedFixedCausePart, expectedFixedRejPart]);
        // Short-circuit path when all requested partitions already exist.
        expect(
          yield* TxRejectionsDB.ensurePartitionsForDays([fixedDay]),
        ).toEqual([]);

        const [meta] = yield* sql<{
          readonly relkind: string;
          readonly relpersistence: string;
        }>`SELECT relkind, relpersistence FROM pg_class
           WHERE relnamespace = 'public'::regnamespace AND relname = 'tx_rejections'`;
        expect(meta).toEqual({ relkind: "p", relpersistence: "p" });

        // Verify created_at-only B-tree indexes exist on *_default only, not daily partitions.
        const createdAtIndexes = yield* sql<{
          readonly tablename: string;
          readonly indexname: string;
        }>`
          SELECT tablename, indexname
          FROM pg_indexes
          WHERE schemaname = 'public'
            AND tablename IN (
              'tx_rejections_default',
              'tx_rejection_causes_default',
              ${expectedFixedRejPart},
              ${expectedFixedCausePart}
            )
            AND indexdef LIKE '%(created_at)%'
          ORDER BY tablename, indexname`;
        expect(createdAtIndexes).toEqual([
          {
            tablename: "tx_rejection_causes_default",
            indexname: "idx_tx_rejection_causes_created_at",
          },
          {
            tablename: "tx_rejections_default",
            indexname: "idx_tx_rejections_created_at",
          },
        ]);

        // Deterministic explicit-timestamp routing (immune to UTC midnight clock skew).
        const txFixed1 = deterministicFixtureTxHash("part-fixed-1");
        const txFixed2 = deterministicFixtureTxHash("part-fixed-2");
        yield* sql`
          INSERT INTO tx_rejections (tx_id, reject_code, reject_detail, created_at)
          VALUES
            (${txFixed1}, 'invalid_tx', 'fixed-first', ${fixedDay}),
            (${txFixed2}, 'dependent_tx', 'fixed-second', ${fixedDay})`;
        yield* sql`
          INSERT INTO tx_rejection_causes (tx_id, cause_tx_id, created_at)
          VALUES (${txFixed2}, ${txFixed1}, ${fixedDay})`;

        const fixedRejParts = yield* sql<{ readonly part: string }>`
          SELECT tableoid::regclass::text AS part
          FROM tx_rejections
          WHERE tx_id IN (${txFixed1}, ${txFixed2})`;
        expect(fixedRejParts.map((r) => r.part)).toEqual([
          expectedFixedRejPart,
          expectedFixedRejPart,
        ]);

        const fixedCauseParts = yield* sql<{ readonly part: string }>`
          SELECT tableoid::regclass::text AS part
          FROM tx_rejection_causes
          WHERE tx_id = ${txFixed2}`;
        expect(fixedCauseParts.map((r) => r.part)).toEqual([
          expectedFixedCausePart,
        ]);

        // Live API inserts derive expected partition from Postgres's stamped created_at.
        yield* TxRejectionsDB.ensurePartitionsForWindow(new Date());
        const tx1 = deterministicFixtureTxHash("part-live-1");
        const tx2 = deterministicFixtureTxHash("part-live-2");
        yield* TxRejectionsDB.insert({
          [TxRejectionsDB.Columns.TX_ID]: tx1,
          [TxRejectionsDB.Columns.REJECT_CODE]: "invalid_tx",
          [TxRejectionsDB.Columns.REJECT_DETAIL]: "first",
        });
        yield* TxRejectionsDB.insertMany([
          {
            [TxRejectionsDB.Columns.TX_ID]: tx2,
            [TxRejectionsDB.Columns.REJECT_CODE]: "dependent_tx",
            [TxRejectionsDB.Columns.REJECT_DETAIL]: "second",
          },
        ]);
        yield* TxRejectionsDB.insertCauses([{ txId: tx2, causeTxId: tx1 }]);

        const rejParts = yield* sql<{
          readonly part: string;
          readonly created_at: Date;
        }>`
          SELECT tableoid::regclass::text AS part, created_at
          FROM tx_rejections
          WHERE tx_id IN (${tx1}, ${tx2})
          ORDER BY tx_id`;
        expect(rejParts).toHaveLength(2);
        for (const row of rejParts) {
          expect(row.part).toBe(
            TxRejectionsDB.txRejectionsPartitionName(row.created_at),
          );
        }

        const causeParts = yield* sql<{
          readonly part: string;
          readonly created_at: Date;
        }>`
          SELECT tableoid::regclass::text AS part, created_at
          FROM tx_rejection_causes
          WHERE tx_id = ${tx2}`;
        expect(causeParts).toHaveLength(1);
        expect(causeParts[0]?.part).toBe(
          TxRejectionsDB.txRejectionCausesPartitionName(
            causeParts[0]!.created_at,
          ),
        );

        const [defaultCount] = yield* sql<{ readonly count: string }>`
          SELECT COUNT(*)::text AS count FROM tx_rejections_default`;
        expect(defaultCount?.count).toBe("0");

        // Deleting traced rejections removes both rejection rows and their causes.
        const deleted = yield* TxRejectionsDB.deleteWithTracedRejections([tx1]);
        expect(deleted).toHaveLength(2);
        const [remainingLiveCauses] = yield* sql<{ readonly count: string }>`
          SELECT COUNT(*)::text AS count
          FROM tx_rejection_causes
          WHERE tx_id IN (${tx1}, ${tx2})`;
        expect(remainingLiveCauses?.count).toBe("0");
      }).pipe(
        Effect.ensuring(
          Effect.orDie(
            TxRejectionsDB.prunePartitionsOlderThan(
              new Date("2025-03-20T00:00:00.000Z"),
            ),
          ),
        ),
      ),
    );
  });

  it("migrates rows from *_default, drops expired daily partitions, and reports partition vs default pruning distinctly", async () => {
    const day0Default = new Date("2025-01-25T12:00:00.000Z");
    const day1 = new Date("2025-02-01T12:00:00.000Z");
    const day2 = new Date("2025-02-02T12:00:00.000Z");
    const day3 = new Date("2025-02-04T12:00:00.000Z");
    const cutoff = new Date("2025-02-03T06:00:00.000Z");

    const p1Rej = TxRejectionsDB.txRejectionsPartitionName(day1);
    const p2Rej = TxRejectionsDB.txRejectionsPartitionName(day2);
    const p3Rej = TxRejectionsDB.txRejectionsPartitionName(day3);
    const p1Cause = TxRejectionsDB.txRejectionCausesPartitionName(day1);
    const p2Cause = TxRejectionsDB.txRejectionCausesPartitionName(day2);
    const p3Cause = TxRejectionsDB.txRejectionCausesPartitionName(day3);

    await withReset(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;

        // First insert rows for day0Default (stays in *_default) and day1 BEFORE
        // day1's partition exists so day1 lands in *_default and gets migrated.
        const txDefaultExpired = deterministicFixtureTxHash("part-default-old");
        const txDay1 = deterministicFixtureTxHash("part-day1");
        const txDay2 = deterministicFixtureTxHash("part-day2");
        const txDay3 = deterministicFixtureTxHash("part-day3");
        const txDay3Child = deterministicFixtureTxHash("part-day3-child");

        yield* sql`
          INSERT INTO tx_rejections (tx_id, reject_code, reject_detail, created_at)
          VALUES
            (${txDefaultExpired}, 'old', 'stays-in-default', ${day0Default}),
            (${txDay1}, 'old', 'migrated-from-default', ${day1})`;
        yield* sql`
          INSERT INTO tx_rejection_causes (tx_id, cause_tx_id, created_at)
          VALUES
            (${txDefaultExpired}, ${txDay1}, ${day0Default}),
            (${txDay1}, ${txDay2}, ${day1})`;

        yield* TxRejectionsDB.ensurePartitionsForDays([day1, day2, day3]);

        // Verify both txDay1 and its cause row migrated out of *_default into p1*.
        const [migratedRow] = yield* sql<{ readonly part: string }>`
          SELECT tableoid::regclass::text AS part
          FROM tx_rejections WHERE tx_id = ${txDay1}`;
        expect(migratedRow?.part).toBe(p1Rej);
        const [migratedCause] = yield* sql<{ readonly part: string }>`
          SELECT tableoid::regclass::text AS part
          FROM tx_rejection_causes WHERE tx_id = ${txDay1}`;
        expect(migratedCause?.part).toBe(p1Cause);

        yield* sql`
          INSERT INTO tx_rejections (tx_id, reject_code, reject_detail, created_at)
          VALUES
            (${txDay2}, 'old', 'day2', ${day2}),
            (${txDay3}, 'active', 'day3', ${day3}),
            (${txDay3Child}, 'active_dep', 'day3-child', ${day3})`;
        yield* sql`
          INSERT INTO tx_rejection_causes (tx_id, cause_tx_id, created_at)
          VALUES
            (${txDay2}, ${txDay1}, ${day2}),
            (${txDay3Child}, ${txDay3}, ${day3})`;

        // Cross-partition duplicate tx_id is refused by insert() and skipped by insertUnlessAccepted().
        const dupInsert = yield* Effect.either(
          TxRejectionsDB.insert({
            [TxRejectionsDB.Columns.TX_ID]: txDay3,
            [TxRejectionsDB.Columns.REJECT_CODE]: "dup",
            [TxRejectionsDB.Columns.REJECT_DETAIL]: "should-fail",
          }),
        );
        expect(dupInsert._tag).toBe("Left");

        yield* TxRejectionsDB.insertUnlessAccepted([
          {
            [TxRejectionsDB.Columns.TX_ID]: txDay3,
            [TxRejectionsDB.Columns.REJECT_CODE]: "dup",
            [TxRejectionsDB.Columns.REJECT_DETAIL]: "should-ignore",
          },
        ]);
        const keptDay3 = yield* TxRejectionsDB.retrieveByTxId(txDay3);
        expect(keptDay3).toHaveLength(1);
        expect(keptDay3[0]?.[TxRejectionsDB.Columns.REJECT_DETAIL]).toBe(
          "day3",
        );

        // Run O(1) partition-drop retention via pruneOlderThan at cutoff = 2025-02-03T06:00:00Z.
        // day1 and day2 MUST be dropped, day0Default MUST be pruned from *_default,
        // and day3 MUST remain intact.
        const pruned = yield* TxRejectionsDB.pruneOlderThan(cutoff);
        expect(pruned.droppedRejectionPartitions).toEqual([p1Rej, p2Rej]);
        expect(pruned.droppedCausePartitions).toEqual([p1Cause, p2Cause]);
        expect(pruned.prunedDefaultRows).toBe(1);

        // Confirm the dropped partition relations no longer exist in pg_class.
        const surviving = yield* sql<{ readonly relname: string }>`
          SELECT relname FROM pg_class
          WHERE relnamespace = 'public'::regnamespace
            AND relname IN (${p1Rej}, ${p2Rej}, ${p3Rej}, ${p1Cause}, ${p2Cause}, ${p3Cause})
          ORDER BY relname`;
        expect(surviving.map((r) => r.relname)).toEqual([p3Cause, p3Rej]);

        // Active partition rows and causes survive untouched; default partitions are empty.
        const remainingRej = yield* sql<{ readonly tx_id: Buffer }>`
          SELECT tx_id FROM tx_rejections ORDER BY tx_id`;
        expect(remainingRej.map((r) => r.tx_id.toString("hex")).sort()).toEqual(
          [txDay3.toString("hex"), txDay3Child.toString("hex")].sort(),
        );
        const remainingCauses = yield* sql<{ readonly tx_id: Buffer }>`
          SELECT tx_id FROM tx_rejection_causes`;
        expect(remainingCauses.map((r) => r.tx_id.toString("hex"))).toEqual([
          txDay3Child.toString("hex"),
        ]);
      }).pipe(
        Effect.ensuring(
          Effect.orDie(
            TxRejectionsDB.prunePartitionsOlderThan(
              new Date("2025-02-10T00:00:00.000Z"),
            ),
          ),
        ),
      ),
    );
  });

  it("handles concurrent partition creation with *_default migration, partition pruning, and traced deletion without deadlock", async () => {
    const baseMs = Date.UTC(2025, 3, 1, 12, 0, 0);
    const days = Array.from(
      { length: 6 },
      (_, idx) => new Date(baseMs + idx * 86_400_000),
    );
    const cleanupCutoff = new Date(Date.UTC(2025, 3, 20, 0, 0, 0));

    await withReset(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        yield* TxRejectionsDB.ensurePartitionsForWindow(new Date());

        // Seed rows in *_default for synthetic days 0..5 before their partitions exist.
        for (let i = 0; i < days.length; i += 1) {
          const parentTx = deterministicFixtureTxHash(`conc-default-p-${i}`);
          const childTx = deterministicFixtureTxHash(`conc-default-c-${i}`);
          yield* sql`
            INSERT INTO tx_rejections (tx_id, reject_code, reject_detail, created_at)
            VALUES
              (${parentTx}, 'old', 'conc-p', ${days[i]!}),
              (${childTx}, 'dep', 'conc-c', ${days[i]!})`;
          yield* sql`
            INSERT INTO tx_rejection_causes (tx_id, cause_tx_id, created_at)
            VALUES (${childTx}, ${parentTx}, ${days[i]!})`;
        }

        // Run partition provisioning, pruning, live inserts, and traced deletes concurrently.
        yield* Effect.all(
          [
            Effect.forEach(days, (day) =>
              TxRejectionsDB.ensurePartitionsForDays([day]),
            ),
            Effect.forEach(days, (day) =>
              TxRejectionsDB.prunePartitionsOlderThan(
                new Date(day.getTime() + 86_400_000),
              ),
            ),
            Effect.forEach([0, 1, 2, 3, 4, 5], (round) =>
              Effect.gen(function* () {
                const p = deterministicFixtureTxHash(`conc-live-p-${round}`);
                const c = deterministicFixtureTxHash(`conc-live-c-${round}`);
                yield* sql.withTransaction(
                  Effect.gen(function* () {
                    yield* TxRejectionsDB.insertMany([
                      {
                        [TxRejectionsDB.Columns.TX_ID]: p,
                        [TxRejectionsDB.Columns.REJECT_CODE]: "invalid_tx",
                        [TxRejectionsDB.Columns.REJECT_DETAIL]: null,
                      },
                      {
                        [TxRejectionsDB.Columns.TX_ID]: c,
                        [TxRejectionsDB.Columns.REJECT_CODE]: "dependent_tx",
                        [TxRejectionsDB.Columns.REJECT_DETAIL]: null,
                      },
                    ]);
                    yield* TxRejectionsDB.insertCauses([
                      { txId: c, causeTxId: p },
                    ]);
                  }),
                );
                yield* sql.withTransaction(
                  TxRejectionsDB.deleteWithTracedRejections([p]),
                );
              }),
            ),
          ],
          { concurrency: "unbounded" },
        );

        // Final sweep drops any remaining synthetic April 2025 partitions cleanly.
        yield* TxRejectionsDB.prunePartitionsOlderThan(cleanupCutoff);
        const [defaultRemaining] = yield* sql<{ readonly count: string }>`
          SELECT COUNT(*)::text AS count FROM tx_rejections_default`;
        expect(defaultRemaining?.count).toBe("0");
      }).pipe(
        Effect.ensuring(
          Effect.orDie(TxRejectionsDB.prunePartitionsOlderThan(cleanupCutoff)),
        ),
      ),
    );
  });
});
