import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import * as NodeSchema from "mg-sequencer/database/schema";
import { insertOwnJournal } from "mg-sequencer/tests/helpers/landed-blocks-sim.own";
import {
  provideDatabaseLayers,
  resetApplicationTables,
} from "mg-sequencer/tests/utils";
import { describe, expect, it } from "vitest";

import { collectGroundTruthMetricsFromSql } from "../src/commands/stress-db-metrics.js";
import { collectStressStageMetricSourcesFromSql } from "../src/commands/stress-stage-metrics.build-full-finality-metric.js";

const dbEnabled = process.env.MIDGARD_SKIP_DB_TESTS !== "1";

const txId = (byte: number) => Buffer.alloc(32, byte);
const hex = (byte: number) => txId(byte).toString("hex");
const at = (second: number) =>
  new Date(Date.UTC(2026, 0, 1, 0, 0, second)).toISOString();
const TX = Buffer.from([0x84]);
const ROOT = "11".repeat(32);

/**
 * A node's judged txs: one accepted tx in each of the mempool and
 * processed_mempool tables, one held only by a block's journal, one rejected
 * tx, and one accepted tx outside the measured window.
 */
const withJudgedTxs = <A, E>(
  read: Effect.Effect<A, E, SqlClient.SqlClient>,
): Promise<A> =>
  Effect.runPromise(
    provideDatabaseLayers(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        yield* NodeSchema.ensure;
        yield* resetApplicationTables;
        yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz)
          VALUES (${txId(1)}, ${TX}, ${at(1)}), (${txId(5)}, ${TX}, ${at(30)})`;
        yield* sql`INSERT INTO processed_mempool (tx_id, tx, time_stamp_tz)
          VALUES (${txId(2)}, ${TX}, ${at(2)})`;
        yield* insertOwnJournal({
          headerHash: "a1".repeat(28),
          baseHeaderHash: "c0".repeat(28),
          baseUtxosRoot: ROOT,
          expectedUtxosRoot: ROOT,
          spent: [],
          produced: [],
          txIds: [txId(3)],
          at: new Date(at(3)),
        });
        yield* sql`INSERT INTO tx_rejections (tx_id, reject_code, created_at)
          VALUES (${txId(4)}, 'E_TEST', ${at(4)})`;
        const result = yield* read;
        yield* resetApplicationTables;
        return result;
      }),
    ) as Effect.Effect<A, unknown, never>,
  );

describe.skipIf(!dbEnabled)("stress metric DB sources", () => {
  it("reads each accepted tx's accept time from the mempool table or journal that holds it, and rejected txs from their rejection", async () => {
    const sources = await withJudgedTxs(
      collectStressStageMetricSourcesFromSql([1, 2, 3, 4].map(hex)),
    );
    expect(
      [...sources.l2Acceptances].sort((a, b) => (a.txHash < b.txHash ? -1 : 1)),
    ).toEqual([
      { txHash: hex(1), acceptedAt: at(1) },
      { txHash: hex(2), acceptedAt: at(2) },
      { txHash: hex(3), acceptedAt: at(3) },
    ]);
    expect(sources.l2Rejections).toEqual([
      { txHash: hex(4), rejectedAt: at(4) },
    ]);
  });

  it("counts the txs judged in the window as the validation terminal stage", async () => {
    const metrics = await withJudgedTxs(
      collectGroundTruthMetricsFromSql({
        windowStart: at(0),
        windowEnd: at(10),
        trimFraction: 0,
        offeredCount: 4,
      }),
    );
    expect(metrics.stages.validationTerminal).toMatchObject({
      rawCount: 4,
      notes: ["status_breakdown_accepted_3_rejected_1"],
    });
    expect(metrics.stages.validationTerminal.rawPerSecond).toBeCloseTo(4 / 3);
  });
});
