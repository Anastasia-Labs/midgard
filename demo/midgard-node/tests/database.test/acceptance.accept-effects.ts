/**
 * The accept write's effects outside the mempool tables: the write-behind
 * delta after a crash, and deposit consumption.
 */
import { default as path } from "node:path";

import { it } from "@effect/vitest";
import { Effect, Option } from "effect";
import { superviseHostProcess } from "midgard-node-tools/e2e/service-supervisor";
import { describe, expect } from "vitest";

import {
  AddressHistoryDB,
  DepositsDB,
  LedgerUtils,
  MempoolDB,
  MempoolLedgerDB,
  MempoolTxDeltasDB,
} from "../../src/database/index.js";
import { resolveTxDeltaForCommit } from "../../src/mpf/commit-rejection.js";
import { WriteBehind } from "../../src/services/write-behind.summarize-write-behind-telemetry.js";
import { breakDownTx } from "../../src/utils.js";
import { insertDeposits } from "../helpers/event-rows.js";
import { accept } from "./acceptance.fixtures.js";
import {
  databaseFixtureBytes,
  databaseOutputReferenceId,
  databaseTxHash,
} from "./fixtures.bytes.js";
import {
  bundleChildProcessHelper,
  databaseChildProcessEnv,
  databaseTestDirectory,
  isolatedDb,
} from "./fixtures.environment.js";
import { makeDepositEntry } from "./fixtures.events.js";
import { address1, ledgerEntry1, ledgerEntry2 } from "./fixtures.ledger.js";
import { makeNativeSubmitTx } from "./fixtures.submission.js";

export const registerAcceptEffectsTests = () => {
  describe("the accept write and the stores beside it", () => {
    it.effect(
      "survives SIGKILL after accept commit and positively decodes the lost write-behind delta after restart",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const tx = makeNativeSubmitTx();
            const processed = yield* breakDownTx(tx.txCanonicalCbor);
            expect(processed.txId).toEqual(tx.txId);
            expect(processed.spent).toHaveLength(1);
            expect(processed.produced.length).toBeGreaterThan(0);
            const source = {
              ...ledgerEntry1,
              [LedgerUtils.Columns.OUTREF]: processed.spent[0]!,
            } satisfies LedgerUtils.Entry;
            yield* MempoolLedgerDB.insert([source]);

            const helper = bundleChildProcessHelper(
              "./helpers/write-behind-crash-process.ts",
            );
            const crashInput = JSON.stringify({
              txIdHex: tx.txIdHex,
              txCanonicalCborHex: tx.txCanonicalCbor.toString("hex"),
              spentOutrefHexes: processed.spent.map((value) =>
                value.toString("hex"),
              ),
              produced: processed.produced.map((entry) => ({
                txIdHex: entry[LedgerUtils.Columns.TX_ID].toString("hex"),
                outrefHex: entry[LedgerUtils.Columns.OUTREF].toString("hex"),
                outputHex: entry[LedgerUtils.Columns.OUTPUT].toString("hex"),
                address: entry[LedgerUtils.Columns.ADDRESS],
              })),
            });
            const crashMarker = "accept_committed_before_write_behind";
            const supervised = yield* Effect.promise(() =>
              superviseHostProcess({
                service: "write-behind-crash",
                command: process.execPath,
                args: [helper],
                cwd: path.resolve(databaseTestDirectory, ".."),
                env: {
                  ...databaseChildProcessEnv(),
                  WRITE_BEHIND_CRASH_INPUT: crashInput,
                },
                envInheritance: "none",
                rawLogPath: `${helper}.log`,
                timeoutMs: 10_000,
                maxRestarts: 0,
                terminateOnOutput: { marker: crashMarker, signal: "SIGKILL" },
              }),
            );
            expect(supervised.status).toBe("restart_budget_exhausted");
            expect(supervised.attempts[0]?.signal).toBe("SIGKILL");
            expect(supervised.attempts[0]?.outputTermination).toMatchObject({
              marker: crashMarker,
              signal: "SIGKILL",
            });

            expect(yield* MempoolDB.retrieveTxCount).toBe(1n);
            expect(
              (yield* MempoolTxDeltasDB.retrieveByTxIds([tx.txId])).size,
            ).toBe(0);
            expect(yield* AddressHistoryDB.retrieve(address1)).toEqual([]);

            // A new runtime has no in-memory write-behind queue. The mempool
            // row carries the canonical CBOR, so the commit fallback
            // reconstructs the exact delta from it.
            const page = yield* MempoolDB.retrievePage({ limit: 1 });
            expect(page.entries).toHaveLength(1);
            const restarted = yield* resolveTxDeltaForCommit(
              page.entries[0]!,
              undefined,
            );
            expect(restarted._tag).toBe("Decoded");
            if (restarted._tag === "Decoded") {
              expect(restarted.spent).toStrictEqual(processed.spent);
              expect(restarted.produced).toStrictEqual(
                processed.produced.map((entry) => ({
                  [LedgerUtils.Columns.OUTREF]:
                    entry[LedgerUtils.Columns.OUTREF],
                  [LedgerUtils.Columns.OUTPUT]:
                    entry[LedgerUtils.Columns.OUTPUT],
                })),
              );
            }
            expect(yield* AddressHistoryDB.retrieve(address1)).toEqual([]);
          }),
        ),
    );

    it.effect(
      "accepts a batch and consumes the deposit one of its inputs came from",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const deposit = makeDepositEntry({
              [DepositsDB.Columns.PROJECTED_HEADER_HASH]: databaseFixtureBytes(
                "admission.array-deposit.header",
                28,
              ),
              [DepositsDB.Columns.STATUS]: DepositsDB.Status.Projected,
            });
            yield* insertDeposits([deposit]);
            const depositSource =
              yield* DepositsDB.toMempoolLedgerEntry(deposit);
            const normalSource = {
              ...ledgerEntry2,
              [LedgerUtils.Columns.OUTREF]: databaseOutputReferenceId(
                "admission.array-deposit.normal-source",
              ),
            } satisfies LedgerUtils.Entry;
            yield* MempoolLedgerDB.insert([depositSource, normalSource]);

            const validTxCanonicalCbor = makeNativeSubmitTx().txCanonicalCbor;
            const inputs = [
              {
                txId: databaseTxHash("admission.array-deposit.first"),
                txCanonicalCbor: validTxCanonicalCbor,
                source: depositSource,
              },
              {
                txId: databaseTxHash("admission.array-deposit.second"),
                txCanonicalCbor: validTxCanonicalCbor,
                source: normalSource,
              },
            ];
            const produced = inputs.map((input, index) => ({
              [LedgerUtils.Columns.TX_ID]: input.txId,
              [LedgerUtils.Columns.OUTREF]: databaseOutputReferenceId(
                `admission.array-deposit.produced-${index.toString()}`,
              ),
              [LedgerUtils.Columns.OUTPUT]: databaseFixtureBytes(
                `admission.array-deposit.output-${index.toString()}`,
                80,
              ),
              [LedgerUtils.Columns.ADDRESS]: address1,
            }));
            yield* accept(
              inputs.map((input, index) => ({
                txId: input.txId,
                txCbor: input.txCanonicalCbor,
                spent: [input.source[LedgerUtils.Columns.OUTREF]],
                produced: [produced[index]!],
              })),
            );

            const refreshedDeposit = yield* DepositsDB.retrieveByEventId(
              deposit[DepositsDB.Columns.ID],
            );
            expect(Option.isSome(refreshedDeposit)).toBe(true);
            if (Option.isSome(refreshedDeposit)) {
              expect(refreshedDeposit.value[DepositsDB.Columns.STATUS]).toBe(
                DepositsDB.Status.Consumed,
              );
            }
            expect(yield* MempoolDB.retrieveTxCount).toBe(2n);
            const ledger = yield* MempoolLedgerDB.retrieveSpendable;
            expect(
              new Set(ledger.map((entry) => entry.outref.toString("hex"))),
            ).toEqual(
              new Set(
                produced.map((entry) =>
                  entry[LedgerUtils.Columns.OUTREF].toString("hex"),
                ),
              ),
            );
          }),
        ),
    );

    it.effect(
      "rolls back the batch and its deposit consumption when a spent input is not in the ledger",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const deposit = makeDepositEntry({
              [DepositsDB.Columns.PROJECTED_HEADER_HASH]: databaseFixtureBytes(
                "admission.array-deposit-rollback.header",
                28,
              ),
              [DepositsDB.Columns.STATUS]: DepositsDB.Status.Projected,
            });
            yield* insertDeposits([deposit]);
            const depositSource =
              yield* DepositsDB.toMempoolLedgerEntry(deposit);
            const normalSource = {
              ...ledgerEntry2,
              [LedgerUtils.Columns.OUTREF]: databaseOutputReferenceId(
                "admission.array-deposit-rollback.normal-source",
              ),
            } satisfies LedgerUtils.Entry;
            // The second tx's input is not in the ledger.
            yield* MempoolLedgerDB.insert([depositSource]);
            const inputs = [
              {
                txId: databaseTxHash("admission.array-deposit-rollback.first"),
                txCanonicalCbor: databaseFixtureBytes(
                  "admission.array-deposit-rollback.first",
                  64,
                ),
                source: depositSource,
              },
              {
                txId: databaseTxHash("admission.array-deposit-rollback.second"),
                txCanonicalCbor: databaseFixtureBytes(
                  "admission.array-deposit-rollback.second",
                  64,
                ),
                source: normalSource,
              },
            ];
            const result = yield* Effect.either(
              accept(
                inputs.map((input, index) => ({
                  txId: input.txId,
                  txCbor: input.txCanonicalCbor,
                  spent: [input.source[LedgerUtils.Columns.OUTREF]],
                  produced: [
                    {
                      [LedgerUtils.Columns.TX_ID]: input.txId,
                      [LedgerUtils.Columns.OUTREF]: databaseOutputReferenceId(
                        `admission.array-deposit-rollback.produced-${index.toString()}`,
                      ),
                      [LedgerUtils.Columns.OUTPUT]: databaseFixtureBytes(
                        `admission.array-deposit-rollback.output-${index.toString()}`,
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
            const refreshedDeposit = yield* DepositsDB.retrieveByEventId(
              deposit[DepositsDB.Columns.ID],
            );
            expect(Option.isSome(refreshedDeposit)).toBe(true);
            if (Option.isSome(refreshedDeposit)) {
              expect(refreshedDeposit.value[DepositsDB.Columns.STATUS]).toBe(
                DepositsDB.Status.Projected,
              );
            }
            const ledger = yield* MempoolLedgerDB.retrieveSpendable;
            expect(
              new Set(ledger.map((entry) => entry.outref.toString("hex"))),
            ).toEqual(
              new Set(
                [depositSource].map((entry) =>
                  entry[LedgerUtils.Columns.OUTREF].toString("hex"),
                ),
              ),
            );
            expect((yield* (yield* WriteBehind).depths).totalDepth).toBe(0);
          }),
        ),
    );
  });
};
