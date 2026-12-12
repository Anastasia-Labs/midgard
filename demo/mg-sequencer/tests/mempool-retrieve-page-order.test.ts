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

import { MempoolDB, NodeSchema } from "../src/database/index.js";
import type * as Tx from "../src/database/utils/tx.js";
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

const BATCH = new Date("2026-10-09T12:00:00.000Z");
// The child's tx id sorts before its parent's.
const PARENT = Buffer.alloc(32, 0xf0);
const CHILD = Buffer.alloc(32, 0x10);
const LAST = Buffer.alloc(32, 0x01);

// Inserted in accept order: each row takes the next `accept_seq`.
const seed = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  for (const tx_id of [PARENT, CHILD, LAST])
    yield* sql`INSERT INTO mempool ${sql.insert({
      tx_id,
      tx: Buffer.concat([tx_id, Buffer.from("tx")]),
      time_stamp_tz: BATCH,
    })}`;
});

const ids = (entries: readonly Tx.EntryWithTimeStamp[]) =>
  entries.map((entry) => entry.tx_id.toString("hex"));

describe("the mempool page", () => {
  it.effect(
    "reads a batch in accept order, so a cut page holds a parent and not its child alone",
    () =>
      isolatedDb(
        Effect.gen(function* () {
          yield* seed;
          const first = yield* MempoolDB.retrievePage({ limit: 1 });
          expect(ids(first.entries)).toEqual([PARENT.toString("hex")]);

          const walked: Tx.EntryWithTimeStamp[] = [];
          let after: MempoolDB.MempoolCursor | undefined;
          do {
            const page = yield* MempoolDB.retrievePage({ after, limit: 1 });
            walked.push(...page.entries);
            after = page.nextCursor ?? undefined;
          } while (after !== undefined);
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
