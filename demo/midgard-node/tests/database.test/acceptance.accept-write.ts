/**
 * What `MempoolAcceptDB.acceptTxs` stores for a validated batch, and that it
 * stores all of a batch or none.
 */
import { SqlClient } from "@effect/sql";
import { type PgClient } from "@effect/sql-pg/PgClient";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import {
  LedgerUtils,
  MempoolDB,
  MempoolLedgerDB,
} from "../../src/database/index.js";
import { WriteBehind } from "../../src/services/write-behind.summarize-write-behind-telemetry.js";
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
    it.effect("round-trips ordered bytea arrays without changing bytes", () =>
      isolatedDb(
        Effect.gen(function* () {
          const sql = yield* SqlClient.SqlClient;
          const pg = sql as PgClient;
          const duplicate = Buffer.from([
            0x00, 0xff, 0x80, 0x7f, 0x5c, 0x27, 0x00,
          ]);
          const expected = [
            Buffer.alloc(32, 0x00),
            duplicate,
            Buffer.alloc(32, 0xff),
            Buffer.from(duplicate),
          ];
          const rows = yield* sql<{
            readonly value: Buffer;
            readonly ordinal: number;
          }>`SELECT value, ordinality::int AS ordinal
          FROM unnest(${pg.array(
            expected.map((value) => `\\x${value.toString("hex")}`),
          )}::bytea[])
            WITH ORDINALITY AS input_bytes(value, ordinality)
          ORDER BY ordinality`;

          expect(rows.map((row) => row.ordinal)).toStrictEqual([1, 2, 3, 4]);
          expect(rows.map((row) => row.value)).toStrictEqual(expected);
        }),
      ),
    );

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
          yield* accept(
            txs.map(({ txId, txCanonicalCbor, source, produced }) => ({
              txId,
              txCbor: txCanonicalCbor,
              spent: [source[LedgerUtils.Columns.OUTREF]],
              produced: [produced],
            })),
          );

          expect(yield* MempoolDB.retrieveTxCount).toBe(BigInt(rowCount));
          const inlinePayloads = yield* sql<{
            readonly tx_id: Buffer;
            readonly tx: Buffer;
          }>`SELECT tx_id, tx FROM mempool`;
          expect(
            new Map(
              inlinePayloads.map((entry) => [
                entry.tx_id.toString("hex"),
                entry.tx.toString("hex"),
              ]),
            ),
          ).toEqual(
            new Map(
              txs.map((entry) => [
                entry.txId.toString("hex"),
                entry.txCanonicalCbor.toString("hex"),
              ]),
            ),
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
          expect((yield* (yield* WriteBehind).depths).totalDepth).toBe(
            rowCount * 2,
          );
        }),
      ),
    );

    it.effect(
      "preserves binary produced columns and explicit or default timestamps",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const binary = (length: number, seed: number): Buffer => {
              const value = Buffer.from(
                Array.from(
                  { length },
                  (_, index) => (seed + index * 131) & 0xff,
                ),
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
            const explicitTimestamp = new Date("2026-07-10T11:22:33.456Z");
            const produced = [
              {
                [LedgerUtils.Columns.TX_ID]: txs[0]!.txId,
                [LedgerUtils.Columns.OUTREF]: binary(36, 191),
                [LedgerUtils.Columns.OUTPUT]: binary(96, 211),
                [LedgerUtils.Columns.ADDRESS]: address1,
                [LedgerUtils.Columns.TIMESTAMPTZ]: explicitTimestamp,
              },
              {
                [LedgerUtils.Columns.TX_ID]: txs[1]!.txId,
                [LedgerUtils.Columns.OUTREF]: binary(36, 231),
                [LedgerUtils.Columns.OUTPUT]: binary(96, 251),
                [LedgerUtils.Columns.ADDRESS]: address2,
              },
            ] satisfies readonly LedgerUtils.Entry[];
            const sql = yield* SqlClient.SqlClient;
            const before = yield* sql<{
              readonly now: Date;
            }>`SELECT clock_timestamp() AS now`;
            yield* accept(
              txs.map((tx, index) => ({
                txId: tx.txId,
                txCbor: tx.txCanonicalCbor,
                spent: [tx.source[LedgerUtils.Columns.OUTREF]],
                produced: [produced[index]!],
              })),
            );
            const after = yield* sql<{
              readonly now: Date;
            }>`SELECT clock_timestamp() AS now`;

            const persisted = yield* MempoolLedgerDB.retrieveByTxOutRefs(
              produced.map((entry) => entry[LedgerUtils.Columns.OUTREF]),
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
            expect(
              byOutref
                .get(produced[0]![LedgerUtils.Columns.OUTREF].toString("hex"))
                ?.[MempoolLedgerDB.Columns.TIMESTAMPTZ].getTime(),
            ).toBe(explicitTimestamp.getTime());
            const defaultTimestamp = byOutref.get(
              produced[1]![LedgerUtils.Columns.OUTREF].toString("hex"),
            )?.[MempoolLedgerDB.Columns.TIMESTAMPTZ];
            expect(defaultTimestamp?.getTime()).toBeGreaterThanOrEqual(
              before[0]!.now.getTime(),
            );
            expect(defaultTimestamp?.getTime()).toBeLessThanOrEqual(
              after[0]!.now.getTime(),
            );
          }),
        ),
    );

    it.effect(
      "rolls back duplicate produced outrefs under strict uniqueness",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const inputs = [0, 1].map((index) => ({
              txId: databaseTxHash(
                `admission.produced-array-conflict-${index.toString()}`,
              ),
              txCanonicalCbor: databaseFixtureBytes(
                `admission.produced-array-conflict-${index.toString()}`,
                64,
              ),
              source: {
                ...ledgerEntry1,
                [LedgerUtils.Columns.OUTREF]: databaseOutputReferenceId(
                  `admission.produced-array-conflict-source-${index.toString()}`,
                ),
              } satisfies LedgerUtils.Entry,
            }));
            yield* MempoolLedgerDB.insert(inputs.map(({ source }) => source));
            const duplicateOutref = Buffer.concat([
              Buffer.from([0x00, 0xff, 0x80, 0x00]),
              databaseFixtureBytes("admission.produced-array-conflict", 32),
            ]);
            const result = yield* Effect.either(
              accept(
                inputs.map((input, index) => ({
                  txId: input.txId,
                  txCbor: input.txCanonicalCbor,
                  spent: [input.source[LedgerUtils.Columns.OUTREF]],
                  produced: [
                    {
                      [LedgerUtils.Columns.TX_ID]: input.txId,
                      [LedgerUtils.Columns.OUTREF]: duplicateOutref,
                      [LedgerUtils.Columns.OUTPUT]: databaseFixtureBytes(
                        `admission.produced-array-conflict-output-${index.toString()}`,
                        80,
                      ),
                      [LedgerUtils.Columns.ADDRESS]: address1,
                    },
                  ],
                })),
              ),
            );

            expect(result._tag).toBe("Left");
            expect(yield* MempoolDB.retrieveTxCount).toBe(0n);
            const ledger = yield* MempoolLedgerDB.retrieveSpendable;
            expect(
              new Set(ledger.map((entry) => entry.outref.toString("hex"))),
            ).toEqual(
              new Set(
                inputs.map(({ source }) =>
                  source[LedgerUtils.Columns.OUTREF].toString("hex"),
                ),
              ),
            );
            expect((yield* (yield* WriteBehind).depths).totalDepth).toBe(0);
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
            expect((yield* (yield* WriteBehind).depths).totalDepth).toBe(0);
          }),
        ),
    );
  });
};
