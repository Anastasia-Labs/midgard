/**
 * What `MempoolAcceptDB.acceptTxs` stores for a validated batch, and that it
 * stores all of a batch or none.
 */
import { SqlClient } from "@effect/sql";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import {
  LedgerUtils,
  MempoolAcceptDB,
  MempoolDB,
  MempoolLedgerDB,
  MempoolTxDeltasDB,
} from "../../src/database/index.js";
import { seedTxDeltas } from "../helpers/tx-deltas.js";
import { accept } from "./acceptance.fixtures.js";
import {
  databaseFixtureBytes,
  databaseOutputReferenceId,
  databaseTxHash,
} from "./fixtures.bytes.js";
import { isolatedDb } from "./fixtures.environment.js";
import {
  address1,
  address2,
  ledgerEntry1,
  ledgerEntry2,
} from "./fixtures.ledger.js";
import { makeNativeSubmitTx } from "./fixtures.submission.js";

export const registerAcceptWriteTests = () => {
  describe("the accept write", () => {
    it.effect("accepts a 2048-tx batch", () =>
      isolatedDb(
        Effect.gen(function* () {
          const rowCount = 2_048;
          const sql = yield* SqlClient.SqlClient;
          const validTxCanonicalCbor = makeNativeSubmitTx().txCanonicalCbor;
          const txs = Array.from({ length: rowCount }, (_, index) => {
            const label = `accept.bulk-array-${index.toString()}`;
            const txId = databaseTxHash(label);
            const txCanonicalCbor = validTxCanonicalCbor;
            const source = {
              [LedgerUtils.Columns.TX_ID]: databaseTxHash(`${label}.source`),
              [LedgerUtils.Columns.OUTREF]: databaseOutputReferenceId(
                `${label}.source`,
              ),
              [LedgerUtils.Columns.OUTPUT]: databaseFixtureBytes(
                `${label}.source-output`,
                80,
              ),
              [LedgerUtils.Columns.ADDRESS]: address1,
            } satisfies LedgerUtils.Entry;
            const produced = {
              [LedgerUtils.Columns.TX_ID]: txId,
              [LedgerUtils.Columns.OUTREF]: databaseOutputReferenceId(
                `${label}.produced`,
              ),
              [LedgerUtils.Columns.OUTPUT]: databaseFixtureBytes(
                `${label}.produced-output`,
                80,
              ),
              [LedgerUtils.Columns.ADDRESS]: address1,
            } satisfies LedgerUtils.Entry;
            return { txId, txCanonicalCbor, source, produced };
          });
          yield* MempoolLedgerDB.insert(txs.map(({ source }) => source));
          // A previous admission may have left a cached delta. An admission
          // without material must replace it, including clearing the bytes.
          yield* seedTxDeltas([
            {
              txId: txs[0]!.txId,
              spent: [],
              produced: [],
              material: Buffer.from([1]),
            },
          ]);
          yield* MempoolAcceptDB.acceptTxs(
            txs.map<MempoolAcceptDB.AcceptedTx>(
              ({ txId, txCanonicalCbor, source, produced }, index) => ({
                tx: {
                  txId,
                  txCbor: txCanonicalCbor,
                  spent: [source.outref],
                  produced: [produced],
                },
                submitSource: index % 2 === 0 ? "native" : "peer",
                ...(index % 2 === 0 ? {} : { material: txId }),
              }),
            ),
          );

          expect(yield* MempoolDB.retrieveTxCount).toBe(BigInt(rowCount));
          const inlinePayloads = yield* sql<{
            readonly tx_id: Buffer;
            readonly tx: Buffer;
            readonly submit_source: string;
          }>`SELECT tx_id, tx, submit_source FROM mempool ORDER BY accept_seq`;
          expect(
            inlinePayloads.map(({ tx_id, tx, submit_source }) => [
              tx_id.toString("hex"),
              tx.toString("hex"),
              submit_source,
            ]),
          ).toEqual(
            txs.map(({ txId, txCanonicalCbor }, index) => [
              txId.toString("hex"),
              txCanonicalCbor.toString("hex"),
              index % 2 === 0 ? "native" : "peer",
            ]),
          );
          const ledger = yield* MempoolLedgerDB.retrieveSpendable;
          expect(ledger).toHaveLength(rowCount);
          expect(
            new Set(ledger.map((entry) => entry.outref.toString("hex"))),
          ).toEqual(
            new Set(
              txs.map(({ produced }) =>
                produced[LedgerUtils.Columns.OUTREF].toString("hex"),
              ),
            ),
          );
          const deltas = yield* MempoolTxDeltasDB.retrieveWithMaterial(
            txs.map(({ txId }) => txId),
          );
          expect(deltas.size).toBe(rowCount);
          for (const index of [0, 1, rowCount - 1]) {
            const { txId, source, produced } = txs[index]!;
            expect(deltas.get(txId.toString("hex"))).toStrictEqual({
              txId,
              spent: [source.outref],
              produced: [{ outref: produced.outref, output: produced.output }],
              ...(index % 2 === 0 ? {} : { material: txId }),
            });
          }
        }),
      ),
    );

    it.effect("stores produced outputs' bytes unchanged", () =>
      isolatedDb(
        Effect.gen(function* () {
          const binary = (length: number, seed: number): Buffer => {
            const value = Buffer.from(
              Array.from({ length }, (_, index) => (seed + index * 131) & 0xff),
            );
            value[0] = 0x00;
            value[1] = 0xff;
            value[2] = 0x80;
            return value;
          };
          const validTxCanonicalCbor = makeNativeSubmitTx().txCanonicalCbor;
          const txs = [0, 1].map((index) => {
            const txId = binary(32, 17 + index);
            const txCanonicalCbor = validTxCanonicalCbor;
            const source = {
              [LedgerUtils.Columns.TX_ID]: binary(32, 101 + index),
              [LedgerUtils.Columns.OUTREF]: binary(36, 131 + index),
              [LedgerUtils.Columns.OUTPUT]: binary(80, 151 + index),
              [LedgerUtils.Columns.ADDRESS]: address1,
            } satisfies LedgerUtils.Entry;
            return { txId, txCanonicalCbor, source };
          });
          yield* MempoolLedgerDB.insert(txs.map(({ source }) => source));
          const produced = [
            {
              [LedgerUtils.Columns.TX_ID]: txs[0]!.txId,
              [LedgerUtils.Columns.OUTREF]: binary(36, 191),
              [LedgerUtils.Columns.OUTPUT]: binary(96, 211),
              [LedgerUtils.Columns.ADDRESS]: address1,
            },
            {
              [LedgerUtils.Columns.TX_ID]: txs[1]!.txId,
              [LedgerUtils.Columns.OUTREF]: binary(36, 231),
              [LedgerUtils.Columns.OUTPUT]: binary(96, 251),
              [LedgerUtils.Columns.ADDRESS]: address2,
            },
          ] satisfies readonly LedgerUtils.Entry[];
          yield* accept(
            txs.map((tx, index) => ({
              txId: tx.txId,
              txCbor: tx.txCanonicalCbor,
              spent: [tx.source[LedgerUtils.Columns.OUTREF]],
              produced: [produced[index]!],
            })),
          );

          const producedOutRefs = new Set(
            produced.map((entry) =>
              entry[LedgerUtils.Columns.OUTREF].toString("hex"),
            ),
          );
          const persisted = (yield* MempoolLedgerDB.retrieve).filter((entry) =>
            producedOutRefs.has(
              entry[MempoolLedgerDB.Columns.OUTREF].toString("hex"),
            ),
          );
          expect(persisted).toHaveLength(2);
          const byOutref = new Map(
            persisted.map((entry) => [
              entry[MempoolLedgerDB.Columns.OUTREF].toString("hex"),
              entry,
            ]),
          );
          for (const entry of produced) {
            const actual = byOutref.get(
              entry[LedgerUtils.Columns.OUTREF].toString("hex"),
            );
            expect(actual?.[MempoolLedgerDB.Columns.TX_ID]).toEqual(
              entry[LedgerUtils.Columns.TX_ID],
            );
            expect(actual?.[MempoolLedgerDB.Columns.OUTPUT]).toEqual(
              entry[LedgerUtils.Columns.OUTPUT],
            );
            expect(actual?.[MempoolLedgerDB.Columns.ADDRESS]).toBe(
              entry[LedgerUtils.Columns.ADDRESS],
            );
          }
        }),
      ),
    );

    it.effect(
      "writes nothing when a tx of the batch already has a mempool row",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const txId = databaseTxHash("admission.membership-conflict");
            const txCanonicalCbor = databaseFixtureBytes(
              "admission.membership-conflict-cbor",
              64,
            );
            const source = {
              ...ledgerEntry1,
              [LedgerUtils.Columns.OUTREF]: databaseOutputReferenceId(
                "admission.membership-conflict-source",
              ),
            } satisfies LedgerUtils.Entry;
            const produced = {
              ...ledgerEntry2,
              [LedgerUtils.Columns.TX_ID]: txId,
              [LedgerUtils.Columns.OUTREF]: databaseOutputReferenceId(
                "admission.membership-conflict-produced",
              ),
            } satisfies LedgerUtils.Entry;
            yield* MempoolLedgerDB.insert([source]);
            const sql = yield* SqlClient.SqlClient;
            yield* sql`INSERT INTO mempool (tx_id, tx) VALUES (${txId}, ${txCanonicalCbor})`;

            const result = yield* Effect.either(
              accept([
                {
                  txId,
                  txCbor: txCanonicalCbor,
                  spent: [source[LedgerUtils.Columns.OUTREF]],
                  produced: [produced],
                },
              ]),
            );

            expect(result._tag).toBe("Left");
            expect(yield* MempoolDB.retrieveTxCount).toBe(1n);
            const ledger = yield* MempoolLedgerDB.retrieveSpendable;
            expect(
              ledger.map((entry) => entry.outref.toString("hex")),
            ).toStrictEqual([
              source[LedgerUtils.Columns.OUTREF].toString("hex"),
            ]);
            expect(
              (yield* MempoolTxDeltasDB.retrieveByTxIds([txId])).size,
            ).toBe(0);
          }),
        ),
    );
  });
};
