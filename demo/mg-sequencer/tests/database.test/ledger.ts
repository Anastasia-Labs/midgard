import { SqlClient } from "@effect/sql";
import { it } from "@effect/vitest";
import { toHex } from "@lucid-evolution/lucid";
import { Duration, Effect } from "effect";
import { describe, expect } from "vitest";

import {
  parseReconciliationResult,
  RECONCILIATION_SCHEMA_VERSION,
} from "../../src/commands/reconcile.parse-reconciliation-result.js";
import { reconcileTxCommittedProgram } from "../../src/commands/reconcile.reconcile-reference-scripts-complete-program.js";
import {
  ConfirmedLedgerDB,
  LedgerUtils,
  MempoolDB,
  MempoolLedgerDB,
  MempoolTxDeltasDB,
  ProcessedMempoolDB,
  StateQueueMutationLeasesDB,
  TxUtils,
} from "../../src/database/index.js";
import { ProcessedTx } from "../../src/utils.js";
import { seedTxDeltas } from "../helpers/tx-deltas.js";
import { resetApplicationTables } from "../utils.js";
import { accept } from "./acceptance.fixtures.js";
import { databaseFixtureBytes, databaseTxHash } from "./fixtures.bytes.js";
import { isolatedDb } from "./fixtures.environment.js";
import {
  ledgerEntry1,
  ledgerEntry2,
  removeTimestampFromLedgerEntry,
  removeTimestampFromTxEntry,
  tx1,
  tx2,
  txEntry1,
  txEntry2,
  txId1,
  txId2,
} from "./fixtures.ledger.js";
import { retrieveAllMempool } from "./fixtures.submission.js";

export const registerLedgerTests = () => {
  describe("StateQueueMutationLeasesDB", () => {
    it.effect(
      "returns Busy instead of failing when the state-queue lease is already held",
      (_) =>
        isolatedDb(
          Effect.gen(function* () {
            const first = yield* StateQueueMutationLeasesDB.tryAcquire({
              holder: "first",
            });
            expect(first._tag).toBe("Acquired");
            if (first._tag !== "Acquired") {
              return;
            }

            const second = yield* StateQueueMutationLeasesDB.tryAcquire({
              holder: "second",
            });
            expect(second._tag).toBe("Busy");
            if (second._tag === "Busy") {
              expect(
                second.activeLease?.[StateQueueMutationLeasesDB.Columns.HOLDER],
              ).toBe("first");
            }

            yield* StateQueueMutationLeasesDB.release(first.token);
            const third = yield* StateQueueMutationLeasesDB.tryAcquire({
              holder: "third",
            });
            expect(third._tag).toBe("Acquired");
            if (third._tag === "Acquired") {
              yield* StateQueueMutationLeasesDB.release(third.token);
            }
          }),
        ),
    );

    it.effect(
      "tryWithLease releases successful work and marks failed work without leaving an active lease",
      (_) =>
        isolatedDb(
          Effect.gen(function* () {
            const success = yield* StateQueueMutationLeasesDB.tryWithLease(
              "success",
              (token) => Effect.succeed(token),
            );
            expect(success._tag).toBe("Ran");
            expect(yield* StateQueueMutationLeasesDB.retrieveActive()).toBe(
              undefined,
            );

            const failure = yield* StateQueueMutationLeasesDB.tryWithLease(
              "failure",
              () => Effect.fail(new Error("boom")),
            ).pipe(Effect.either);
            expect(failure._tag).toBe("Left");
            expect(yield* StateQueueMutationLeasesDB.retrieveActive()).toBe(
              undefined,
            );

            const sql = yield* SqlClient.SqlClient;
            const rows = yield* sql<{
              status: StateQueueMutationLeasesDB.Status;
              last_error: string | null;
            }>`SELECT status, last_error FROM ${sql(
              StateQueueMutationLeasesDB.tableName,
            )}
            WHERE holder = ${"failure"}
            ORDER BY acquired_at DESC
            LIMIT 1`;
            expect(rows[0]?.status).toBe(
              StateQueueMutationLeasesDB.Status.Failed,
            );
            expect(rows[0]?.last_error).toContain("boom");
          }),
        ),
    );

    it.live(
      "tryWithLease keeps long-running state-queue work leased past the initial ttl",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const ttlMs = 1_000;
            const result = yield* StateQueueMutationLeasesDB.tryWithLease(
              "long-running-work",
              (token) =>
                Effect.sleep(Duration.millis(ttlMs + 250)).pipe(
                  Effect.andThen(StateQueueMutationLeasesDB.revalidate(token)),
                  Effect.as(token),
                ),
              {
                ttlMs,
                renewIntervalMs: 100,
              },
            );

            expect(result._tag).toBe("Ran");
            expect(yield* StateQueueMutationLeasesDB.retrieveActive()).toBe(
              undefined,
            );

            const sql = yield* SqlClient.SqlClient;
            const rows = yield* sql<{
              status: StateQueueMutationLeasesDB.Status;
            }>`
            SELECT status FROM ${sql(StateQueueMutationLeasesDB.tableName)}
            WHERE holder = ${"long-running-work"}
            ORDER BY acquired_at DESC
            LIMIT 1`;
            expect(rows[0]?.status).toBe(
              StateQueueMutationLeasesDB.Status.Released,
            );
          }),
        ),
    );
  });

  describe("MempoolDB", () => {
    it.effect(
      "insert, retrieve single, retrieve all, retrieve cbor by hash, retrieve cbors by hashes, retrieve count, clear txs, clear all",
      (_) =>
        isolatedDb(
          Effect.gen(function* () {
            const pTxId1 = databaseTxHash("mempool.tx-1");
            const pTx1 = databaseFixtureBytes("mempool.tx-1-cbor", 64);
            const processedTx1: ProcessedTx = {
              txId: pTxId1,
              txCbor: pTx1,
              spent: [],
              produced: [ledgerEntry1],
            };
            const pTxId2 = databaseTxHash("mempool.tx-2");
            const pTx2 = databaseFixtureBytes("mempool.tx-2-cbor", 64);
            const processedTx2: ProcessedTx = {
              txId: pTxId2,
              txCbor: pTx2,
              spent: [],
              produced: [ledgerEntry2],
            };

            yield* accept([processedTx1, processedTx2]);

            const sql = yield* SqlClient.SqlClient;
            const rows = yield* sql<{
              readonly tx_id: Buffer;
              readonly tx: Buffer | null;
            }>`SELECT tx_id, tx FROM mempool ORDER BY tx_id`;
            expect(rows).toHaveLength(2);
            expect(rows.every((row) => row.tx !== null)).toBe(true);

            // retrieve tx cbor by hash
            const gotOne = yield* MempoolDB.retrieveTxCborByHash(pTxId1);
            expect(toHex(gotOne)).toEqual(toHex(pTx1));

            // retrieve tx cbor by hashes
            const gotMany = yield* MempoolDB.retrieveTxCborsByHashes([
              pTxId1,
              pTxId2,
            ]);
            expect(new Set(gotMany.map((r) => toHex(r)))).toStrictEqual(
              new Set([toHex(pTx1), toHex(pTx2)]),
            );

            // retrieve all
            const gotAll = yield* retrieveAllMempool;
            expect(
              new Set(gotAll.map((e) => removeTimestampFromTxEntry(e))),
            ).toStrictEqual(
              new Set([
                {
                  [TxUtils.Columns.TX_ID]: pTxId1,
                  [TxUtils.Columns.TX]: pTx1,
                },
                {
                  [TxUtils.Columns.TX_ID]: pTxId2,
                  [TxUtils.Columns.TX]: pTx2,
                },
              ]),
            );

            // retrieve count
            const gotCount: bigint = yield* MempoolDB.retrieveTxCount;
            expect(gotCount).toEqual(2n);

            // clearTxs
            yield* MempoolDB.clearTxs([pTxId1]);
            const afterClear = yield* retrieveAllMempool;
            expect(
              new Set(afterClear.map((e) => removeTimestampFromTxEntry(e))),
            ).toStrictEqual(
              new Set([
                {
                  [TxUtils.Columns.TX_ID]: pTxId2,
                  [TxUtils.Columns.TX]: pTx2,
                },
              ]),
            );

            // clearAll
            yield* MempoolDB.clear;
            const afterClearAll = yield* retrieveAllMempool;
            expect(afterClearAll.length).toEqual(0);

            yield* resetApplicationTables;
            yield* accept([processedTx1]);
            const afterInsertOne = yield* retrieveAllMempool;
            expect(
              afterInsertOne.map((e) => removeTimestampFromTxEntry(e)),
            ).toStrictEqual([
              {
                [TxUtils.Columns.TX_ID]: pTxId1,
                [TxUtils.Columns.TX]: pTx1,
              },
            ]);
          }),
        ),
    );

    it.effect(
      "walks strict oldest-first keyset pages without skips across timestamp ties",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const sql = yield* SqlClient.SqlClient;
            const timestamps = [
              new Date("2026-07-10T12:00:00.000Z"),
              new Date("2026-07-10T12:00:00.000Z"),
              new Date("2026-07-10T12:00:00.000Z"),
              new Date("2026-07-10T12:00:01.000Z"),
              new Date("2026-07-10T12:00:01.000Z"),
              new Date("2026-07-10T12:00:02.000Z"),
            ];
            const rows = timestamps.map((time_stamp_tz, index) => ({
              tx_id: databaseTxHash(`mempool.keyset-${index.toString()}`),
              tx: databaseFixtureBytes(
                `mempool.keyset-${index.toString()}`,
                64,
              ),
              time_stamp_tz,
            }));
            yield* sql`INSERT INTO mempool ${sql.insert(rows)}`;
            const retrieved: TxUtils.EntryWithTimeStamp[] = [];
            let after: MempoolDB.MempoolCursor | undefined;
            do {
              const page = yield* MempoolDB.retrievePage({ after, limit: 2 });
              retrieved.push(...page.entries);
              after = page.nextCursor ?? undefined;
            } while (after !== undefined);

            // Rows of one timestamp read in the order they were accepted.
            const expected = rows;
            expect(retrieved.map((row) => row.tx_id.toString("hex"))).toEqual(
              expected.map((row) => row.tx_id.toString("hex")),
            );
            expect(retrieved.map((row) => row.tx.toString("hex"))).toEqual(
              expected.map((row) => row.tx.toString("hex")),
            );
            expect(
              new Set(retrieved.map((row) => row.tx_id.toString("hex"))).size,
            ).toBe(6);

            const snapshotBound = new Date("2026-07-10T12:00:01.000Z");
            const snapshotRows: TxUtils.EntryWithTimeStamp[] = [];
            let snapshotAfter: MempoolDB.MempoolCursor | undefined;
            do {
              const page = yield* MempoolDB.retrievePage({
                after: snapshotAfter,
                limit: 2,
                upTo: snapshotBound,
              });
              snapshotRows.push(...page.entries);
              snapshotAfter = page.nextCursor ?? undefined;
            } while (snapshotAfter !== undefined);
            expect(
              snapshotRows.map((row) => row.tx_id.toString("hex")),
            ).toEqual(
              expected
                .filter(
                  (row) =>
                    row.time_stamp_tz.getTime() <= snapshotBound.getTime(),
                )
                .map((row) => row.tx_id.toString("hex")),
            );
          }),
        ),
    );

    it.effect(
      "fails closed before creating a mempool membership without payload bytes",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const sql = yield* SqlClient.SqlClient;
            const txId = databaseTxHash("mempool.missing-payload");
            const result = yield* Effect.either(
              sql`INSERT INTO mempool (tx_id) VALUES (${txId})`,
            );

            expect(result._tag).toBe("Left");
            expect(yield* MempoolDB.retrieveTxCount).toBe(0n);
          }),
        ),
    );
  });

  describe("MempoolTxDeltasDB", () => {
    it.effect("removes delta rows whose mempool transaction was cleared", () =>
      isolatedDb(
        Effect.gen(function* () {
          const txId = databaseTxHash("mempool-delta.orphan");
          yield* seedTxDeltas([{ txId, spent: [], produced: [] }]);
          expect(yield* MempoolTxDeltasDB.deleteOrphans).toBe(1);
          expect((yield* MempoolTxDeltasDB.retrieveByTxIds([txId])).size).toBe(
            0,
          );
        }),
      ),
    );
  });

  describe("ProcessedMempoolDB", () => {
    it.effect(
      "retrieve all, retrieve cbor by hash, retrieve cbors by hashes, clear all",
      (_) =>
        isolatedDb(
          Effect.gen(function* () {
            const sql = yield* SqlClient.SqlClient;
            yield* sql`INSERT INTO ${sql(ProcessedMempoolDB.tableName)} ${sql.insert(
              [txEntry1, txEntry2],
            )}`;

            // retrieve tx cbor by hash
            const gotOne =
              yield* ProcessedMempoolDB.retrieveTxCborByHash(txId1);
            expect(toHex(gotOne)).toEqual(toHex(tx1));

            // retrieve tx cbors by hashes
            const gotMany = yield* ProcessedMempoolDB.retrieveTxCborsByHashes([
              txId1,
              txId2,
            ]);
            expect(new Set(gotMany.map((r) => toHex(r)))).toStrictEqual(
              new Set([toHex(tx1), toHex(tx2)]),
            );

            // retrieve all
            const gotAll = yield* ProcessedMempoolDB.retrieve;
            expect(
              new Set(gotAll.map((e) => removeTimestampFromTxEntry(e))),
            ).toStrictEqual(
              new Set([
                {
                  [TxUtils.Columns.TX_ID]: txId1,
                  [TxUtils.Columns.TX]: tx1,
                },
                {
                  [TxUtils.Columns.TX_ID]: txId2,
                  [TxUtils.Columns.TX]: tx2,
                },
              ]),
            );

            // clear all
            yield* ProcessedMempoolDB.clear;
            const afterClearAll = yield* ProcessedMempoolDB.retrieve;
            expect(afterClearAll.length).toEqual(0);

            yield* sql`INSERT INTO ${sql(ProcessedMempoolDB.tableName)} ${sql.insert(
              txEntry1,
            )}`;
            const afterInsertOne = yield* ProcessedMempoolDB.retrieve;
            expect(
              afterInsertOne.map((e) => removeTimestampFromTxEntry(e)),
            ).toStrictEqual([
              {
                [TxUtils.Columns.TX_ID]: txId1,
                [TxUtils.Columns.TX]: tx1,
              },
            ]);
          }),
        ),
    );
  });

  describe("MempoolLedgerDB", () => {
    it.effect("insert, retrieve all, clearUTxOs, clearAll", () =>
      isolatedDb(
        Effect.gen(function* () {
          // insert
          yield* MempoolLedgerDB.insert([ledgerEntry1, ledgerEntry2]);

          // retrieve all
          const all = yield* MempoolLedgerDB.retrieve;
          expect(
            new Set(all.map((e) => removeTimestampFromLedgerEntry(e))),
          ).toStrictEqual(new Set([ledgerEntry1, ledgerEntry2]));

          // clear UTxOs
          yield* MempoolLedgerDB.clearUTxOs([
            ledgerEntry1[LedgerUtils.Columns.OUTREF],
          ]);
          const afterClear = yield* MempoolLedgerDB.retrieve;
          expect(
            new Set(afterClear.map((e) => removeTimestampFromLedgerEntry(e))),
          ).toStrictEqual(new Set([ledgerEntry2]));

          // clear all
          yield* MempoolLedgerDB.clear;
          const afterClearAll = yield* MempoolLedgerDB.retrieve;
          expect(afterClearAll.length).toEqual(0);
        }),
      ),
    );
  });

  describe("ConfirmedLedgerDB", () => {
    it.effect("insert multiple, retrieve", () =>
      isolatedDb(
        Effect.gen(function* () {
          // insert
          yield* ConfirmedLedgerDB.insertMultiple([ledgerEntry1, ledgerEntry2]);

          // retrieve all
          const all = yield* ConfirmedLedgerDB.retrieve;
          expect(
            new Set(all.map((e) => removeTimestampFromLedgerEntry(e))),
          ).toStrictEqual(new Set([ledgerEntry1, ledgerEntry2]));

          // clear UTxOs
          yield* ConfirmedLedgerDB.clearUTxOs([
            ledgerEntry1[LedgerUtils.Columns.OUTREF],
          ]);
          const afterClear = yield* ConfirmedLedgerDB.retrieve;
          expect(
            new Set(afterClear.map((e) => removeTimestampFromLedgerEntry(e))),
          ).toStrictEqual(new Set([ledgerEntry2]));

          // clear all
          yield* ConfirmedLedgerDB.clear;
          const afterClearAll = yield* ConfirmedLedgerDB.retrieve;
          expect(afterClearAll.length).toEqual(0);
        }),
      ),
    );
  });

  describe("Reconciliation commands", () => {
    it.effect("returns stable JSON for an unknown tx-committed target", (_) =>
      isolatedDb(
        Effect.gen(function* () {
          const txHash = databaseTxHash("reconcile.tx-committed.unknown");
          const resolved = yield* reconcileTxCommittedProgram({ txHash });

          expect(resolved.schemaVersion).toEqual(
            "midgard-e2e-reconciliation-v1",
          );
          expect(resolved.milestone).toEqual("tx-committed");
          expect(resolved.status).toEqual("ambiguous");
          expect(resolved.safeToRetryOriginalStep).toEqual(false);
          expect(resolved.target).toEqual({ txHash: txHash.toString("hex") });
          expect(
            resolved.evidence.some((entry) => entry.kind === "tx_status"),
          ).toEqual(true);
          expect(parseReconciliationResult(resolved)).toEqual(resolved);
          const missingMilestone = {
            ...resolved,
          } as Record<string, unknown>;
          delete missingMilestone.milestone;
          expect(() => parseReconciliationResult(missingMilestone)).toThrow(
            "missing required field",
          );
          expect(() =>
            parseReconciliationResult({ ...resolved, unexpected: true }),
          ).toThrow("unknown field");
          expect(() =>
            parseReconciliationResult({
              ...resolved,
              schemaVersion: "midgard-e2e-reconciliation-v0",
            }),
          ).toThrow(RECONCILIATION_SCHEMA_VERSION);
          expect(() =>
            parseReconciliationResult({
              ...resolved,
              evidence: [
                {
                  ...resolved.evidence[0]!,
                  unexpected: true,
                },
              ],
            }),
          ).toThrow("unknown field");
          expect(() =>
            parseReconciliationResult({
              ...resolved,
              target: { ...resolved.target, milestoneSpecific: { ok: true } },
            }),
          ).toThrow("unknown field");
          expect(
            parseReconciliationResult({
              ...resolved,
              evidence: resolved.evidence.map((entry) => ({
                ...entry,
                detail: { ...entry.detail, diagnosticSpecific: ["retained"] },
              })),
            }).evidence[0]?.detail,
          ).toHaveProperty("diagnosticSpecific");
          expect(() =>
            parseReconciliationResult({
              ...resolved,
              safeToRetryOriginalStep: true,
            }),
          ).toThrow("status, retry, or repair binding is inconsistent");
          const repairedBy = (action: string) => ({
            ...resolved,
            status: "repaired",
            safeToRetryOriginalStep: true,
            nextAction: null,
            repairActions: [action],
          });
          expect(
            parseReconciliationResult(
              repairedBy("backfill_missing_da_payload"),
            ),
          ).toEqual(repairedBy("backfill_missing_da_payload"));
          expect(() =>
            parseReconciliationResult({
              ...resolved,
              evidence: [
                {
                  ...resolved.evidence[0]!,
                  detail: {
                    ...resolved.evidence[0]!.detail,
                    nonJsonObject: new Date("2026-01-01T00:00:00.000Z"),
                  },
                },
              ],
            }),
          ).toThrow("plain JSON objects");
        }),
      ),
    );
  });
};
