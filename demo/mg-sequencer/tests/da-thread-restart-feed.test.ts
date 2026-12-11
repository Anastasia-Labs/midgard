/**
 * The DA thread's restart feed (`src/da/da-thread.restart-feed.ts`) on
 * Postgres: a restarted client is given every transaction no block includes,
 * in the order a commit round takes them, before the thread reports ready.
 */
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import { feedPendingTransactions } from "../src/da/da-thread.restart-feed.js";
import { NodeSchema } from "../src/database/index.js";
import {
  closeOpenPorts,
  deferred,
  hex,
  recordingClient,
  serveOverChannel,
  turns,
} from "./da-thread.test-support.js";
import { provideDatabaseLayers, resetApplicationTables } from "./utils.js";

beforeAll(async () => {
  await Effect.runPromise(provideDatabaseLayers(NodeSchema.ensure));
});

afterEach(closeOpenPorts);

const PAGE_SIZE = 2;
const at = (second: number) => new Date(Date.UTC(2026, 11, 1, 0, 0, second));
const id = (byte: number) => Buffer.alloc(32, byte);
const INCLUDED_BY = Buffer.alloc(28, 0x77);

type Row = {
  readonly table: "mempool" | "processed_mempool";
  readonly txId: Buffer;
  readonly second: number;
  readonly included?: true;
};

// Inserted in this order, so each row takes the next `accept_seq`.
const rows = {
  processedLate: { table: "processed_mempool", txId: id(0x01), second: 2 },
  processedEarly: { table: "processed_mempool", txId: id(0xee), second: 1 },
  processedIncluded: {
    table: "processed_mempool",
    txId: id(0x55),
    second: 0,
    included: true,
  },
  // Same time stamp: accept order, not tx id order.
  sameTimeFirst: { table: "mempool", txId: id(0xf0), second: 1 },
  sameTimeSecond: { table: "mempool", txId: id(0x10), second: 1 },
  mempoolIncluded: {
    table: "mempool",
    txId: id(0x30),
    second: 1,
    included: true,
  },
  later: { table: "mempool", txId: id(0x02), second: 2 },
  latest: { table: "mempool", txId: id(0xa0), second: 3 },
  latestSecond: { table: "mempool", txId: id(0x0a), second: 3 },
  // Accepted last, stamped first.
  earliest: { table: "mempool", txId: id(0xff), second: 0 },
} satisfies Record<string, Row>;

const seed = Effect.gen(function* () {
  yield* resetApplicationTables;
  const sql = yield* SqlClient.SqlClient;
  for (const row of Object.values(rows) as Row[]) {
    yield* sql`INSERT INTO ${sql(row.table)} ${sql.insert({
      tx_id: row.txId,
      tx: Buffer.concat([row.txId, Buffer.from("tx bytes")]),
      time_stamp_tz: at(row.second),
      included_by: row.included === true ? INCLUDED_BY : null,
    })}`;
  }
});

const batch = (...batchRows: readonly Row[]) =>
  batchRows.map((row) => hex(row.txId)).join(",");

describe("the DA thread's restart feed", () => {
  it("accepts the processed rows, then the mempool page by page, and reports ready after the last page", async () => {
    await Effect.runPromise(provideDatabaseLayers(seed));
    const lastPage = batch(rows.latest, rows.latestSecond);
    const lastAccepted = deferred();
    const { client, events, batches, record, recorded } = recordingClient({
      accept: (accepted) =>
        accepted.map((tx) => hex(tx.id)).join(",") === lastPage
          ? lastAccepted.promise
          : Promise.resolve(),
    });
    const served = serveOverChannel(client, (accept) =>
      Effect.runPromise(
        provideDatabaseLayers(feedPendingTransactions(accept, PAGE_SIZE)),
      ),
    );
    void served.envelope("ready").then(() => record("ready"));

    await recorded(`accept ${lastPage}`);
    await turns(10);
    expect(events).not.toContain("ready");
    lastAccepted.resolve();
    await served.served;
    await recorded("ready");

    const pages = [
      batch(rows.processedEarly, rows.processedLate),
      batch(rows.earliest, rows.sameTimeFirst),
      batch(rows.sameTimeSecond, rows.later),
      lastPage,
    ];
    expect(events).toEqual([
      ...pages.flatMap((page) => [`accept ${page}`, `accepted ${page}`]),
      "ready",
    ]);
    const first = batches[0]![0]!;
    expect(
      Buffer.compare(
        first.bytes,
        Buffer.concat([rows.processedEarly.txId, Buffer.from("tx bytes")]),
      ),
    ).toBe(0);
  });
});
