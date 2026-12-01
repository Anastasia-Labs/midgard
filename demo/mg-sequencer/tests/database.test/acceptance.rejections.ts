/**
 * The writes that reject a transaction: `TxRejectionsDB.insertUnlessAccepted`
 * and the commit-stage rejection.
 */
import { RejectCodes } from "@al-ft/midgard-validation/types";
import { it } from "@effect/vitest";
import { CML } from "@lucid-evolution/lucid";
import { Effect, Option } from "effect";
import { describe, expect } from "vitest";

import {
  DepositsDB,
  LedgerUtils,
  MempoolDB,
  MempoolLedgerDB,
  MempoolTxDeltasDB,
  ProcessedMempoolDB,
  TxRejectionsDB,
  TxUtils,
} from "../../src/database/index.js";
import {
  COMMIT_REJECT_CODE_SPENDS_REJECTED_OUTPUT,
  COMMIT_REJECT_CODE_WITHDRAWN_REFERENCE_INPUT,
  commitStageInputPostState,
} from "../../src/mpf/commit-rejection.js";
import { persistCommitStageRejectedTransactions } from "../../src/mpf/commit-rejection.persist-commit-stage-rejected-transactions.js";
import { ProcessedTx } from "../../src/utils.js";
import {
  makeMidgardTxOutput,
  makeOutRefCbor,
} from ".././midgard-output-helpers.js";
import { insertDeposits } from "../helpers/event-rows.js";
import { accept, withoutEffects } from "./acceptance.fixtures.js";
import { databaseFixtureBytes } from "./fixtures.bytes.js";
import { isolatedDb } from "./fixtures.environment.js";
import { makeDepositEntry } from "./fixtures.events.js";
import { address1 } from "./fixtures.ledger.js";
import {
  makeScriptProofSubmitTx,
  retrieveAllMempool,
} from "./fixtures.submission.js";

export const registerRejectionTests = () => {
  describe("rejecting pending transactions", () => {
    it.effect(
      "stores each rejection once and none for a tx the node holds as accepted",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const attempts = Array.from({ length: 8 }, (_, index) =>
              makeScriptProofSubmitTx(index + 100, BigInt(index + 100)),
            );
            const [acceptedTx, ...rejected] = attempts;
            yield* accept([
              withoutEffects({
                txId: acceptedTx!.txId,
                txCbor: acceptedTx!.txCanonicalCbor,
              }),
            ]);
            const verdict = (txId: Buffer, detail: string) => ({
              [TxRejectionsDB.Columns.TX_ID]: txId,
              [TxRejectionsDB.Columns.REJECT_CODE]:
                RejectCodes.PlutusEvaluationUnavailable,
              [TxRejectionsDB.Columns.REJECT_DETAIL]: detail,
            });
            const stored = (txId: Buffer) =>
              TxRejectionsDB.retrieveByTxId(txId).pipe(
                Effect.map((rows) =>
                  rows.map((row) => [
                    row[TxRejectionsDB.Columns.REJECT_CODE],
                    row[TxRejectionsDB.Columns.REJECT_DETAIL],
                  ]),
                ),
              );

            expect(
              yield* TxRejectionsDB.insertUnlessAccepted(
                attempts.map(({ txId }) => verdict(txId, "first verdict")),
              ),
            ).toEqual([acceptedTx!.txId]);
            expect(yield* stored(acceptedTx!.txId)).toEqual([]);
            // A batch validated again finds its rejected txs judged.
            expect(
              yield* TxRejectionsDB.insertUnlessAccepted(
                rejected.map(({ txId }) => verdict(txId, "second verdict")),
              ),
            ).toEqual([]);
            for (const { txId } of rejected)
              expect(yield* stored(txId)).toEqual([
                [RejectCodes.PlutusEvaluationUnavailable, "first verdict"],
              ]);
            expect(
              (yield* TxRejectionsDB.rejectedAmong(
                attempts.map(({ txId }) => txId),
              ))
                .map((txId) => txId.toString("hex"))
                .sort(),
            ).toEqual(rejected.map(({ txIdHex }) => txIdHex).sort());
          }),
        ),
    );

    it.effect(
      "atomically removes commit-stage rejected transactions and preserves them when rejection persistence fails",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const successful = makeScriptProofSubmitTx(76);
            const conflicting = makeScriptProofSubmitTx(77);
            for (const attempt of [successful, conflicting]) {
              yield* MempoolDB.insertMultipleCore([
                {
                  txId: attempt.txId,
                  txCbor: attempt.txCanonicalCbor,
                  spent: [],
                  produced: [],
                },
              ]);
            }
            const rejectionFor = (txId: Buffer, detail: string) => ({
              [TxRejectionsDB.Columns.TX_ID]: txId,
              [TxRejectionsDB.Columns.REJECT_CODE]:
                RejectCodes.PlutusEvaluationUnavailable,
              [TxRejectionsDB.Columns.REJECT_DETAIL]: detail,
            });
            yield* persistCommitStageRejectedTransactions({
              rejectionEntries: [
                rejectionFor(successful.txId, "commit-stage rejection"),
              ],
              resolveInputPostState: () => Effect.succeed(new Map()),
            });
            expect(
              yield* MempoolDB.retrieveTxCborByHash(successful.txId).pipe(
                Effect.option,
              ),
            ).toEqual(Option.none());
            expect(
              (yield* TxRejectionsDB.retrieveByTxId(successful.txId)).map(
                (row) => [
                  row[TxRejectionsDB.Columns.REJECT_CODE],
                  row[TxRejectionsDB.Columns.REJECT_DETAIL],
                ],
              ),
            ).toEqual([
              [
                RejectCodes.PlutusEvaluationUnavailable,
                "commit-stage rejection",
              ],
            ]);

            yield* TxRejectionsDB.insert(
              rejectionFor(conflicting.txId, "preexisting conflict"),
            );
            const failed = yield* Effect.either(
              persistCommitStageRejectedTransactions({
                rejectionEntries: [
                  rejectionFor(conflicting.txId, "duplicate conflict"),
                ],
                resolveInputPostState: () => Effect.succeed(new Map()),
              }),
            );
            expect(failed._tag).toBe("Left");
            expect(
              yield* MempoolDB.retrieveTxCborByHash(conflicting.txId),
            ).toEqual(conflicting.txCanonicalCbor);
            expect(
              (yield* TxRejectionsDB.retrieveByTxId(conflicting.txId)).map(
                (row) => row[TxRejectionsDB.Columns.REJECT_DETAIL],
              ),
            ).toEqual(["preexisting conflict"]);
          }),
        ),
    );

    it.effect(
      "reverts a commit-stage rejection's admitted ledger effects and rejects its pending descendants",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const address = CML.Address.from_bech32(address1);
            const entry = (byte: number): LedgerUtils.Entry => ({
              [LedgerUtils.Columns.TX_ID]: Buffer.alloc(32, byte),
              [LedgerUtils.Columns.OUTREF]: makeOutRefCbor(byte, 0),
              [LedgerUtils.Columns.OUTPUT]: Buffer.from(
                makeMidgardTxOutput(
                  address,
                  CML.Value.from_coin(1_000_000n + BigInt(byte)),
                ).to_cbor_bytes(),
              ),
              [LedgerUtils.Columns.ADDRESS]: address1,
            });
            const outRef = (e: LedgerUtils.Entry) =>
              e[LedgerUtils.Columns.OUTREF];
            const pendingTx = (
              byte: number,
              spent: readonly LedgerUtils.Entry[],
              produced: readonly LedgerUtils.Entry[],
            ): ProcessedTx => ({
              txId: Buffer.alloc(32, byte),
              txCbor: databaseFixtureBytes(`commit-revert.tx-${byte}`, 64),
              spent: spent.map(outRef),
              produced: [...produced],
            });
            // A deposit's ledger outref is its event id; the id is the
            // serialiseData form of that OutputReference.
            const projectedDeposit = (byte: number) =>
              makeDepositEntry({
                [DepositsDB.Columns.ID]: Buffer.concat([
                  Buffer.from("d8799f5820", "hex"),
                  Buffer.alloc(32, byte),
                  Buffer.from("00ff", "hex"),
                ]),
                [DepositsDB.Columns.LEDGER_OUTPUT]:
                  entry(byte)[LedgerUtils.Columns.OUTPUT],
                [DepositsDB.Columns.STATUS]: DepositsDB.Status.Projected,
              });
            // The rejected transaction spends one deposit; its pending child
            // spends the other beside the rejected output.
            const deposit = projectedDeposit(0x13);
            const childDeposit = projectedDeposit(0x15);
            yield* insertDeposits([deposit, childDeposit]);
            const depositSource =
              yield* DepositsDB.toMempoolLedgerEntry(deposit);
            const childDepositSource =
              yield* DepositsDB.toMempoolLedgerEntry(childDeposit);
            expect(outRef(depositSource)).toEqual(makeOutRefCbor(0x13, 0));
            expect(outRef(childDepositSource)).toEqual(makeOutRefCbor(0x15, 0));
            const [spentByBlock, unspent, unrelatedInput] = [
              0x11, 0x12, 0x14,
            ].map(entry) as [
              LedgerUtils.Entry,
              LedgerUtils.Entry,
              LedgerUtils.Entry,
            ];
            const [rejectedOut0, rejectedOut1, childOut, unrelatedOut] = [
              0x21, 0x22, 0x31, 0x41,
            ].map(entry) as [
              LedgerUtils.Entry,
              LedgerUtils.Entry,
              LedgerUtils.Entry,
              LedgerUtils.Entry,
            ];
            const committed = [
              spentByBlock,
              unspent,
              depositSource,
              unrelatedInput,
              childDepositSource,
            ];
            yield* MempoolLedgerDB.insert(committed);

            const rejected = pendingTx(
              0x02,
              [spentByBlock, unspent, depositSource],
              [rejectedOut0, rejectedOut1],
            );
            const child = pendingTx(
              0x03,
              [rejectedOut0, childDepositSource],
              [childOut],
            );
            const unrelated = pendingTx(0x04, [unrelatedInput], [unrelatedOut]);
            yield* MempoolDB.insertMultipleCore([rejected, unrelated]);
            yield* ProcessedMempoolDB.insertTx({
              [TxUtils.Columns.TX_ID]: child.txId,
              [TxUtils.Columns.TX]: child.txCbor,
            });
            yield* MempoolDB.applyLedgerEffectsCore([child]);
            yield* MempoolTxDeltasDB.upsertMany(
              [rejected, child, unrelated].map(({ txId, spent, produced }) => ({
                txId,
                spent,
                produced,
              })),
            );
            const depositStatus = (id: Buffer) =>
              DepositsDB.retrieveByEventId(id).pipe(
                Effect.map((row) =>
                  Option.map(row, (value) => value[DepositsDB.Columns.STATUS]),
                ),
              );
            // Admission consumed both deposits.
            expect(
              yield* depositStatus(deposit[DepositsDB.Columns.ID]),
            ).toEqual(Option.some(DepositsDB.Status.Consumed));
            expect(
              yield* depositStatus(childDeposit[DepositsDB.Columns.ID]),
            ).toEqual(Option.some(DepositsDB.Status.Consumed));

            const outRefsHeld = MempoolLedgerDB.retrieve.pipe(
              Effect.map((rows) =>
                rows.map((row) =>
                  row[MempoolLedgerDB.Columns.OUTREF].toString("hex"),
                ),
              ),
            );
            const heldBefore = yield* outRefsHeld;
            const outcome = yield* persistCommitStageRejectedTransactions({
              rejectionEntries: [
                {
                  [TxRejectionsDB.Columns.TX_ID]: rejected.txId,
                  [TxRejectionsDB.Columns.REJECT_CODE]:
                    COMMIT_REJECT_CODE_WITHDRAWN_REFERENCE_INPUT,
                  [TxRejectionsDB.Columns.REJECT_DETAIL]: "withdrawn input",
                },
              ],
              // The block consumes `spentByBlock` and leaves every other
              // committed output unspent.
              resolveInputPostState: commitStageInputPostState({
                readBase: (outRefHexes) => {
                  const base = new Map(
                    committed.map((e) => [
                      outRef(e).toString("hex"),
                      e[LedgerUtils.Columns.OUTPUT],
                    ]),
                  );
                  return Effect.succeed(
                    new Map(
                      outRefHexes.flatMap((key) => {
                        const output = base.get(key);
                        return output === undefined
                          ? []
                          : [[key, output] as const];
                      }),
                    ),
                  );
                },
                insertedOutputs: new Map(),
                spentOutRefHexes: new Set([
                  outRef(spentByBlock).toString("hex"),
                ]),
              }),
            });

            // The outcome names every row the revert deleted or restored.
            const heldAfter = yield* outRefsHeld;
            expect(
              outcome._tag === "Persisted"
                ? [...outcome.ledgerReverted].sort()
                : outcome,
            ).toEqual(
              [
                ...heldBefore.filter((key) => !heldAfter.includes(key)),
                ...heldAfter.filter((key) => !heldBefore.includes(key)),
              ].sort(),
            );
            const ledger = (yield* MempoolLedgerDB.retrieve)
              .map((row) => ({
                [MempoolLedgerDB.Columns.TX_ID]:
                  row[MempoolLedgerDB.Columns.TX_ID],
                [MempoolLedgerDB.Columns.OUTREF]:
                  row[MempoolLedgerDB.Columns.OUTREF],
                [MempoolLedgerDB.Columns.OUTPUT]:
                  row[MempoolLedgerDB.Columns.OUTPUT],
                [MempoolLedgerDB.Columns.SOURCE_EVENT_ID]:
                  row[MempoolLedgerDB.Columns.SOURCE_EVENT_ID],
              }))
              .sort((a, b) =>
                Buffer.compare(
                  a[MempoolLedgerDB.Columns.OUTREF],
                  b[MempoolLedgerDB.Columns.OUTREF],
                ),
              );
            const expectedRow = (
              e: LedgerUtils.Entry,
              sourceEventId: Buffer | null,
            ) => ({
              [MempoolLedgerDB.Columns.TX_ID]: e[LedgerUtils.Columns.TX_ID],
              [MempoolLedgerDB.Columns.OUTREF]: outRef(e),
              [MempoolLedgerDB.Columns.OUTPUT]: e[LedgerUtils.Columns.OUTPUT],
              [MempoolLedgerDB.Columns.SOURCE_EVENT_ID]: sourceEventId,
            });
            expect(ledger).toEqual([
              expectedRow(unspent, null),
              expectedRow(depositSource, deposit[DepositsDB.Columns.ID]),
              expectedRow(
                childDepositSource,
                childDeposit[DepositsDB.Columns.ID],
              ),
              expectedRow(unrelatedOut, null),
            ]);
            // Both restored deposit outputs are spendable again.
            expect(
              yield* depositStatus(deposit[DepositsDB.Columns.ID]),
            ).toEqual(Option.some(DepositsDB.Status.Projected));
            expect(
              yield* depositStatus(childDeposit[DepositsDB.Columns.ID]),
            ).toEqual(Option.some(DepositsDB.Status.Projected));
            expect(
              (yield* retrieveAllMempool).map((row) =>
                row[TxUtils.Columns.TX_ID].toString("hex"),
              ),
            ).toEqual([unrelated.txId.toString("hex")]);
            expect(yield* ProcessedMempoolDB.retrieve).toEqual([]);
            expect(
              (yield* TxRejectionsDB.retrieveByTxId(child.txId)).map((row) => [
                row[TxRejectionsDB.Columns.REJECT_CODE],
                row[TxRejectionsDB.Columns.REJECT_DETAIL],
              ]),
            ).toEqual([
              [
                COMMIT_REJECT_CODE_SPENDS_REJECTED_OUTPUT,
                `Transaction spends L2 outref ${outRef(rejectedOut0).toString(
                  "hex",
                )}, an output of transaction ${rejected.txId.toString(
                  "hex",
                )}, which was rejected at commit`,
              ],
            ]);
          }),
        ),
    );
  });
};
