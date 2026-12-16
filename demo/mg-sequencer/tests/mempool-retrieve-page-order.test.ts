/**
 * `retrievePage` (`src/database/mempool.ts`) reads pending mempool rows in
 * the order the node accepted them: within one time stamp (one accepted
 * batch) a parent accepted before its child comes first whatever their tx
 * ids, so a page cut between them holds the parent, not the child alone.
 */

import { SqlClient } from "@effect/sql";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { beforeAll, describe, expect } from "vitest";

import { L2PeerShareDB, MempoolDB, NodeSchema } from "../src/database/index.js";
import type * as Tx from "../src/database/utils/tx.js";
import { deferAdmissions } from "./helpers/pending-pool.js";
import { provideDatabaseLayers, resetApplicationTables } from "./utils.js";

const isolatedDb = <A, E, R>(effect: Effect.Effect<A, E, R>) =>
  provideDatabaseLayers(
    Effect.gen(function* () {
      yield* resetApplicationTables;
      return yield* effect;
    }),
  );

beforeAll(async () => {
  await Effect.runPromise(provideDatabaseLayers(NodeSchema.ensure));
});

// The child's tx id sorts before its parent's.
const PARENT = Buffer.alloc(32, 0xf0);
const CHILD = Buffer.alloc(32, 0x10);
const LAST = Buffer.alloc(32, 0x01);

// Inserted in accept order: each row takes the next `accept_seq`.
const seed = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  // A literal preserves the microseconds a Date parameter would discard.
  for (const id of [PARENT, CHILD, LAST])
    yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz)
      VALUES (${id}, ${Buffer.concat([id, Buffer.from("tx")])},
              TIMESTAMPTZ '2026-10-09T12:00:00.000685Z')`;
});

const ids = (entries: readonly Tx.EntryWithTimeStamp[]) =>
  entries.map((entry) => entry.tx_id.toString("hex"));

describe("the mempool page", () => {
  it.effect(
    "bounds a peer repair at the initial pending set across table moves and new admissions",
    () =>
      isolatedDb(
        Effect.gen(function* () {
          yield* seed;
          const sql = yield* SqlClient.SqlClient;
          yield* deferAdmissions([LAST]);
          const through = yield* L2PeerShareDB.catchUpMark;
          expect(through).not.toBeNull();
          const first = yield* L2PeerShareDB.pendingIdPage(through!, 1);
          expect(first.ids).toEqual([PARENT]);

          yield* deferAdmissions([PARENT, CHILD]);
          expect(yield* L2PeerShareDB.catchUpMark).toBe(through);
          const newer = Buffer.alloc(32, 0x44);
          yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz)
            VALUES (${newer}, ${newer}, TIMESTAMPTZ '2026-10-09T12:00:00.000686Z')`;
          const rest = yield* L2PeerShareDB.pendingIdPage(
            through!,
            3,
            first.nextCursor!,
          );
          expect(rest.ids).toEqual([CHILD, LAST]);
          expect(rest.nextCursor).toBeNull();
          const delta = yield* L2PeerShareDB.nativePendingAfter(through!, 3);
          expect(delta.txs).toEqual([newer]);
        }),
      ),
  );

  it.effect(
    "reads a batch in accept order, so a cut page holds a parent and not its child alone",
    () =>
      isolatedDb(
        Effect.gen(function* () {
          yield* seed;
          yield* deferAdmissions([PARENT, CHILD, LAST]);
          expect((yield* MempoolDB.retrievePendingSummary(4)).count).toBe(3n);
          const first = yield* MempoolDB.retrievePage({ limit: 1 });
          expect(ids(first.entries)).toEqual([PARENT.toString("hex")]);

          const walked: Tx.EntryWithTimeStamp[] = [];
          let after: MempoolDB.MempoolCursor | undefined;
          do {
            const page = yield* MempoolDB.retrievePage({ after, limit: 1 });
            walked.push(...page.entries);
            after = page.nextCursor ?? undefined;
          } while (after !== undefined && walked.length <= 3);
          expect(after).toBeUndefined();
          expect(ids(walked)).toEqual(
            [PARENT, CHILD, LAST].map((id) => id.toString("hex")),
          );
          // Each entry is the row's own columns, nothing of the ordering.
          expect(Object.keys(walked[0]!).sort()).toEqual(
            ["time_stamp_tz", "tx", "tx_id"].sort(),
          );

          const two = yield* MempoolDB.retrievePage({ limit: 2 });
          expect(ids(two.entries)).toEqual(
            [PARENT, CHILD].map((id) => id.toString("hex")),
          );
        }),
      ),
  );
});
