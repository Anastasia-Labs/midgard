/**
 * Ledger outputs and transaction deltas are written, read and deleted by id
 * in lists longer than the 65,534 bind parameters one statement may carry.
 * One block's inputs and outputs reach that size.
 */
import { SqlClient } from "@effect/sql";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { expect } from "vitest";

import * as MempoolAcceptDB from "../src/database/mempool-accept.js";
import * as MempoolLedgerDB from "../src/database/mempoolLedger.js";
import * as MempoolTxDeltasDB from "../src/database/mempoolTxDeltas.js";
import { byteaArray } from "../src/database/utils/statement-size.js";
import { isolatedDb } from "./helpers/own-journal-fixture.js";

const COUNT = 70_000;

const id = (index: number, length: number) => {
  const bytes = Buffer.alloc(length);
  bytes.writeUInt32BE(index, length - 4);
  return bytes;
};

it.effect(
  "preserves null, empty bytes and byte views in a single array bind",
  () =>
    isolatedDb(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        const view = Uint8Array.of(1, 0, 0x5c, 0xff, 2).subarray(1, 4);
        const batch = [null, Buffer.alloc(0), view];
        const rows = yield* sql<{ value: Buffer | null }>`
        SELECT unnest(${byteaArray(batch)}::bytea[]) AS value`;
        expect(rows.map(({ value }) => value)).toEqual([
          null,
          Buffer.alloc(0),
          Buffer.from([0, 0x5c, 0xff]),
        ]);
      }),
    ),
);

it.effect(
  "stores, reads and deletes more ledger outputs than one statement binds",
  () =>
    isolatedDb(
      Effect.gen(function* () {
        const outRefs = Array.from({ length: COUNT }, (_, index) =>
          id(index, 36),
        );
        yield* MempoolLedgerDB.insert(
          outRefs.map((outref, index) => ({
            tx_id: id(index, 32),
            outref,
            output: id(index, 8),
            address: "addr_test1statementsize",
          })),
        );
        const read = yield* MempoolLedgerDB.retrieve;
        expect(read).toHaveLength(COUNT);

        yield* MempoolLedgerDB.clearUTxOs(outRefs.slice(1));
        const left = yield* MempoolLedgerDB.retrieve;
        expect(left.map((entry) => entry.outref)).toEqual([outRefs[0]]);
      }),
    ),
  { timeout: 120_000 },
);

it.effect(
  "stores and reads more transaction deltas than one statement binds",
  () =>
    isolatedDb(
      Effect.gen(function* () {
        const txIds = Array.from({ length: COUNT }, (_, index) =>
          id(index, 32),
        );
        // Only the final output survives ledger compaction. Each individual
        // delta must still be available to commit the chain in order.
        const output = (txId: Buffer, index: number) => ({
          tx_id: txId,
          outref: id(index, 36),
          output: id(index, 8),
          address: "addr_test1statementsize",
        });
        yield* MempoolLedgerDB.insert([output(id(COUNT, 32), 0)]);
        yield* MempoolAcceptDB.acceptTxs(
          txIds.map((txId, index) => ({
            submitSource: "native" as const,
            tx: {
              txId,
              txCbor: Buffer.from([0x80]),
              spent: [id(index, 36)],
              produced: [output(txId, index + 1)],
            },
          })),
        );
        expect(
          (yield* MempoolLedgerDB.retrieve).map((entry) => entry.outref),
        ).toEqual([id(COUNT, 36)]);
        const read = yield* MempoolTxDeltasDB.retrieveByTxIds(txIds);
        expect(read.size).toBe(COUNT);
        expect(read.get(txIds[0]!.toString("hex"))?.produced).toEqual([
          { outref: id(1, 36), output: id(1, 8) },
        ]);
        expect(read.get(txIds[COUNT - 1]!.toString("hex"))?.spent).toEqual([
          id(COUNT - 1, 36),
        ]);
      }),
    ),
  { timeout: 120_000 },
);
