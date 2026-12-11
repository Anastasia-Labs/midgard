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
  it("routes live inserts into provisioned UTC daily partitions and leaves default empty", async () => {
    const today = new Date();
    const expectedRejPart = TxRejectionsDB.txRejectionsPartitionName(today);
    const expectedCausePart =
      TxRejectionsDB.txRejectionCausesPartitionName(today);

    await withReset(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        yield* TxRejectionsDB.ensurePartitionsForWindow(today);

        const [meta] = yield* sql<{
          readonly relkind: string;
          readonly relpersistence: string;
        }>`SELECT relkind, relpersistence FROM pg_class
           WHERE relnamespace = 'public'::regnamespace AND relname = 'tx_rejections'`;
        expect(meta).toEqual({ relkind: "p", relpersistence: "p" });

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

        const rejParts = yield* sql<{ readonly part: string }>`
          SELECT tableoid::regclass::text AS part
          FROM tx_rejections
          WHERE tx_id IN (${tx1}, ${tx2})
          ORDER BY tx_id`;
        expect(rejParts.map((r) => r.part)).toEqual([
          expectedRejPart,
          expectedRejPart,
        ]);

        const causeParts = yield* sql<{ readonly part: string }>`
          SELECT tableoid::regclass::text AS part
          FROM tx_rejection_causes
          WHERE tx_id = ${tx2}`;
        expect(causeParts.map((r) => r.part)).toEqual([expectedCausePart]);

        const [defaultCount] = yield* sql<{ readonly count: string }>`
          SELECT COUNT(*)::text AS count FROM tx_rejections_default`;
        expect(defaultCount?.count).toBe("0");

        // Deleting traced rejections removes both rejection rows and their causes.
        const deleted = yield* TxRejectionsDB.deleteWithTracedRejections([tx1]);
        expect(deleted).toHaveLength(2);
        const [remainingCauses] = yield* sql<{ readonly count: string }>`
          SELECT COUNT(*)::text AS count FROM tx_rejection_causes`;
        expect(remainingCauses?.count).toBe("0");
      }),
    );
  });

  it("drops expired daily partitions via DROP TABLE while keeping active partitions and cross-partition uniqueness", async () => {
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

        // First insert a row for day1 BEFORE its partition exists so it lands in
        // tx_rejections_default, verifying ensurePartitionsForDays migrates it cleanly.
        const txDay1 = deterministicFixtureTxHash("part-day1");
        const txDay2 = deterministicFixtureTxHash("part-day2");
        const txDay3 = deterministicFixtureTxHash("part-day3");
        const txDay3Child = deterministicFixtureTxHash("part-day3-child");

        yield* sql`
          INSERT INTO tx_rejections (tx_id, reject_code, reject_detail, created_at)
          VALUES (${txDay1}, 'old', 'migrated-from-default', ${day1})`;
        yield* sql`
          INSERT INTO tx_rejection_causes (tx_id, cause_tx_id, created_at)
          VALUES (${txDay1}, ${txDay2}, ${day1})`;

        yield* TxRejectionsDB.ensurePartitionsForDays([day1, day2, day3]);

        // Verify txDay1 was migrated out of tx_rejections_default into p1Rej.
        const [migratedRow] = yield* sql<{ readonly part: string }>`
          SELECT tableoid::regclass::text AS part
          FROM tx_rejections WHERE tx_id = ${txDay1}`;
        expect(migratedRow?.part).toBe(p1Rej);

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

        // Run O(1) partition-drop retention at cutoff = 2025-02-03T06:00:00Z.
        // day1 (ends 2025-02-02T00:00Z) and day2 (ends 2025-02-03T00:00Z) MUST be dropped;
        // day3 (ends 2025-02-05T00:00Z) MUST remain intact.
        const pruned = yield* TxRejectionsDB.prunePartitionsOlderThan(cutoff);
        expect(pruned.droppedRejectionPartitions).toEqual([p1Rej, p2Rej]);
        expect(pruned.droppedCausePartitions).toEqual([p1Cause, p2Cause]);
        expect(pruned.prunedDefaultRows).toBe(0);

        // Confirm the dropped partition relations no longer exist in pg_class.
        const surviving = yield* sql<{ readonly relname: string }>`
          SELECT relname FROM pg_class
          WHERE relnamespace = 'public'::regnamespace
            AND relname IN (${p1Rej}, ${p2Rej}, ${p3Rej}, ${p1Cause}, ${p2Cause}, ${p3Cause})
          ORDER BY relname`;
        expect(surviving.map((r) => r.relname)).toEqual([p3Cause, p3Rej]);

        // Active partition rows and causes survive untouched.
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

        // Clean up the synthetic 2025-02-04 partition so the shared test shard stays tidy.
        yield* TxRejectionsDB.prunePartitionsOlderThan(
          new Date("2025-02-10T00:00:00.000Z"),
        );
      }),
    );
  });
});
