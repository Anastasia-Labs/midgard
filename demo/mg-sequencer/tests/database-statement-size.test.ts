/**
 * Ledger outputs and transaction deltas are written, read and deleted by id
 * in lists longer than the 65,534 bind parameters one statement may carry.
 * One block's inputs and outputs reach that size.
 */
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { expect } from "vitest";

import * as MempoolLedgerDB from "../src/database/mempoolLedger.js";
import * as MempoolTxDeltasDB from "../src/database/mempoolTxDeltas.js";
import { isolatedDb } from "./helpers/own-journal-fixture.js";

const COUNT = 70_000;

const id = (index: number, length: number) => {
  const bytes = Buffer.alloc(length);
  bytes.writeUInt32BE(index, length - 4);
  return bytes;
};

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
        const read = yield* MempoolLedgerDB.retrieveByTxOutRefs(outRefs);
        expect(read).toHaveLength(COUNT);

        yield* MempoolLedgerDB.clearUTxOs(outRefs.slice(1));
        const left = yield* MempoolLedgerDB.retrieveByTxOutRefs(outRefs);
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
        yield* MempoolTxDeltasDB.upsertMany(
          txIds.map((txId, index) => ({
            txId,
            spent: [id(index, 36)],
            produced: [],
          })),
        );
        const read = yield* MempoolTxDeltasDB.retrieveByTxIds(txIds);
        expect(read.size).toBe(COUNT);
        expect(read.get(txIds[COUNT - 1]!.toString("hex"))?.spent).toEqual([
          id(COUNT - 1, 36),
        ]);
      }),
    ),
  { timeout: 120_000 },
);
