import { SqlClient } from "@effect/sql";
import { Effect, Metric } from "effect";
import { beforeAll, describe, expect, it } from "vitest";

import {
  PendingBlockFinalizationsDB,
  WithdrawalsDB,
} from "../src/database/index.js";
import { insertRow, retrieveRows } from "../src/landed-blocks/store.js";
import { readFollowerWriteGate } from "../src/services/follower-write-gate.js";
import { validationLedgerCacheFullReloadCounter } from "../src/services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import { makeHistoryWithdrawalEntry } from "./database.test/fixtures.events.js";
import { testDriverRecompute, testWrite } from "./helpers/driver-recompute.js";
import { insertWithdrawals } from "./helpers/event-rows.js";
import { prepareUnderTestLease } from "./helpers/mutation-lease.js";
import { ownJournal } from "./landed-blocks-own-journal.fixture.js";
import {
  freshNative,
  landedRow,
  processOf,
  R0,
  R1,
  run,
  seed,
  sqlRun,
} from "./landed-blocks-rebase.fixture.js";

let journal: PendingBlockFinalizationsDB.PrepareInput;
let TX: Awaited<ReturnType<typeof ownJournal>>["tx"];
let HEADER: Buffer;
let OWN: string;
const WITHDRAWAL = makeHistoryWithdrawalEntry();
const WITHDRAWAL_ID = WITHDRAWAL[WithdrawalsDB.Columns.ID];
const SETTLEMENT = Buffer.from("d87980", "hex");
const ADMISSION_KEY = Buffer.alloc(32, 0x5a);
const ADMISSION_ORIGIN = Buffer.concat([
  Buffer.alloc(32, 0x5b),
  Buffer.alloc(2),
]);
const WITHDRAWAL_MEMBERSHIP = {
  id: WITHDRAWAL_ID.toString("hex"),
  validity: WithdrawalsDB.Validity.WithdrawalIsValid,
  detail: null,
  settlement: SETTLEMENT.toString("hex"),
} as const;

beforeAll(async () => {
  ({ journal, tx: TX } = await ownJournal());
  HEADER = journal.headerHash;
  OWN = HEADER.toString("hex");
});

describe("clean own-block landed fast path", () => {
  const exercise = async (mode: "clean" | "withdrawal" | "earlier_pending") => {
    const native = { ...freshNative(), durableRoot: R0 };
    const globals = await processOf(native);
    await seed(globals);
    await sqlRun(globals, (sql) => sql`DELETE FROM node_landed_blocks`);
    return run(
      globals,
      Effect.gen(function* () {
        yield* testWrite(prepareUnderTestLease(journal));
        const recompute = yield* testDriverRecompute();
        expect((yield* recompute.run("open-gate")).published).toBe(true);
        native.durableRoot = R1;
        yield* testWrite(
          Effect.gen(function* () {
            yield* insertRow(
              landedRow({
                headerHash: OWN,
                kind: "own",
                applied: false,
                txIds: [TX.id],
                withdrawals:
                  mode === "withdrawal" ? [WITHDRAWAL_MEMBERSHIP] : [],
              }),
            );
            const sql = yield* SqlClient.SqlClient;
            if (mode === "withdrawal") {
              yield* insertWithdrawals([WITHDRAWAL]);
              yield* sql`INSERT INTO l1_event_keys (kind, key, origin_outref, first_canonical_slot)
                VALUES ('withdrawal', ${ADMISSION_KEY}, ${ADMISSION_ORIGIN}, 1)`;
              yield* sql`UPDATE withdrawal_utxos SET l1_event_key = ${ADMISSION_KEY},
                l1_origin_outref = ${ADMISSION_ORIGIN} WHERE event_id = ${WITHDRAWAL_ID}`;
            }
            yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz, included_by)
              VALUES (${TX.id}, ${TX.cbor}, ${new Date("2026-10-01T00:00:01Z")}, ${HEADER})`;
            if (mode === "earlier_pending") {
              yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz, included_by)
                VALUES (${Buffer.alloc(32, 0xee)}, ${TX.cbor}, ${new Date("2026-10-01T00:00:00Z")}, NULL)`;
            }
          }),
        );
        const before = {
          epoch: (yield* readFollowerWriteGate).epoch,
          reloads: (yield* Metric.value(validationLedgerCacheFullReloadCounter))
            .count,
        };
        const hold = yield* recompute.rebaseIfDue(`fast-${mode}`);
        return {
          hold,
          before,
          epoch: (yield* readFollowerWriteGate).epoch,
          reloads: (yield* Metric.value(validationLedgerCacheFullReloadCounter))
            .count,
          applied: (yield* retrieveRows).map((r) => r.applied),
        };
      }),
    );
  };

  it("applies a clean own block without bumping gate epoch or reloading cache, falling back on withdrawals or earlier pending txs", async () => {
    const clean = await exercise("clean");
    expect(clean).toMatchObject({
      hold: undefined,
      epoch: clean.before.epoch,
      reloads: clean.before.reloads,
      applied: [true],
    });
    for (const mode of ["withdrawal", "earlier_pending"] as const) {
      const res = await exercise(mode);
      expect(res).toMatchObject({ hold: undefined, applied: [true] });
      expect(res.epoch).not.toBe(res.before.epoch);
    }
  });
});
