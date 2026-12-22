import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import { signedWithdrawal } from "@al-ft/midgard-sdk/test-support/signed-withdrawal";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";
import { it } from "@effect/vitest";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import { MempoolLedgerDB, WithdrawalsDB } from "../../src/database/index.js";
import { decodeWithdrawalLedgerOutRef } from "../../src/database/withdrawal-ledger-outref.decode.js";
import { reservedSpentOutRefs } from "../../src/fibers/tx-queue-processor.classify-plutus-evaluation-failure.js";
import { insertWithdrawals } from "../helpers/event-rows.js";
import {
  databaseFixtureBytes,
  databaseOutputReferenceId,
  databaseTxHash,
} from "./fixtures.bytes.js";
import { isolatedDb } from "./fixtures.environment.js";
import { makeHistoryWithdrawalEntry } from "./fixtures.events.js";
import { ledgerEntry1 } from "./fixtures.ledger.js";

const withdrawal = (
  label: string,
  status: WithdrawalsDB.Status,
  validity: WithdrawalsDB.Validity | null,
): WithdrawalsDB.Entry => ({
  ...makeHistoryWithdrawalEntry(),
  [WithdrawalsDB.Columns.ID]: databaseOutputReferenceId(`wallet-view-${label}`),
  [WithdrawalsDB.Columns.WITHDRAWAL_L1_TX_HASH]: databaseTxHash(
    `wallet-view-l1-${label}`,
  ),
  [WithdrawalsDB.Columns.L2_OUTREF]: databaseOutputReferenceId(
    `wallet-view-l2-${label}`,
    1n,
  ),
  [WithdrawalsDB.Columns.STATUS]: status,
  ...(validity === null
    ? {}
    : {
        [WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO]: databaseFixtureBytes(
          `wallet-view-${label}`,
          64,
        ),
        [WithdrawalsDB.Columns.VALIDITY]: validity,
        [WithdrawalsDB.Columns.VALIDITY_DETAIL]: { checked: true },
        [WithdrawalsDB.Columns.PROJECTED_HEADER_HASH]: databaseFixtureBytes(
          "wallet-view-header",
          28,
        ),
      }),
});

export const registerWalletViewTests = () => {
  describe("wallet view of an address", () => {
    it.effect("decodes supported output index extrema", () =>
      Effect.sync(() => {
        const txId = Buffer.alloc(32, 0x11);
        for (const outputIndex of [0, 23, 24, 255, 256, 65535]) {
          const raw = Buffer.from(
            LucidData.to(
              {
                transactionId: txId.toString("hex"),
                outputIndex: BigInt(outputIndex),
              },
              SDK.OutputReference,
            ),
            "hex",
          );
          expect(decodeWithdrawalLedgerOutRef(raw)).toEqual(
            encodeMidgardSpendInputItem({ txId, outputIndex }),
          );
        }
      }),
    );

    it.effect(
      "hides an output only from the withdrawal that would pay it out",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            yield* WithdrawalsDB.clear;
            yield* MempoolLedgerDB.clear;
            const own = signedWithdrawal({ txId: "a1".repeat(32) });
            const projected = signedWithdrawal({ txId: "a2".repeat(32) });
            const invalid = signedWithdrawal({ txId: "a3".repeat(32) });
            // Anybody can sign an order that names somebody else's output.
            const hostile = signedWithdrawal({
              txId: "a4".repeat(32),
              signer: 0x77,
              holder: 0x31,
            });
            const entry = (
              label: string,
              { order, l2OutRefCbor }: ReturnType<typeof signedWithdrawal>,
              ...state: [WithdrawalsDB.Status, WithdrawalsDB.Validity | null]
            ): WithdrawalsDB.Entry => ({
              ...withdrawal(label, ...state),
              [WithdrawalsDB.Columns.L2_OUTREF]: Buffer.from(
                l2OutRefCbor,
                "hex",
              ),
              [WithdrawalsDB.Columns.L2_OWNER]: Buffer.from(
                order.l2Owner,
                "hex",
              ),
              [WithdrawalsDB.Columns.L2_VALUE]: Buffer.from(
                order.l2ValueCbor,
                "hex",
              ),
              [WithdrawalsDB.Columns.RAW_EVENT_INFO]: Buffer.from(
                order.eventInfoCbor,
                "hex",
              ),
            });
            const { Awaiting, Projected } = WithdrawalsDB.Status;
            yield* insertWithdrawals([
              entry("own", own, Awaiting, null),
              entry(
                "projected",
                projected,
                Projected,
                WithdrawalsDB.Validity.WithdrawalIsValid,
              ),
              // Classified invalid: its output stays the user's to spend.
              entry(
                "invalid",
                invalid,
                Projected,
                WithdrawalsDB.Validity.SpentWithdrawalUtxo,
              ),
              entry("hostile", hostile, Awaiting, null),
            ]);
            const address = own.holderAddress;
            const all = [own, projected, invalid, hostile];
            yield* MempoolLedgerDB.insert(
              all.map(({ order, output }) => ({
                ...ledgerEntry1,
                [MempoolLedgerDB.Columns.OUTREF]: order.ledgerOutRef,
                [MempoolLedgerDB.Columns.OUTPUT]: output,
                [MempoolLedgerDB.Columns.ADDRESS]: address,
              })),
            );
            const visible = Effect.map(
              MempoolLedgerDB.retrieveSpendableByAddress(address),
              (rows) =>
                rows
                  .map((row) =>
                    row[MempoolLedgerDB.Columns.OUTREF].toString("hex"),
                  )
                  .sort(),
            );
            const hex = (withdrawals: typeof all) =>
              withdrawals.map(({ order }) =>
                order.ledgerOutRef.toString("hex"),
              );
            expect(yield* visible).toEqual(hex([invalid, hostile]));

            // Admission refuses the same outrefs, and judges an order again
            // when the outref it names comes to hold another output.
            const orders = yield* WithdrawalsDB.retrievePendingWithdrawalOrders;
            const reserved = (output: (order: typeof own) => Buffer) =>
              Effect.map(
                WithdrawalsDB.reservedOutRefs(
                  orders,
                  all.map((order): [string, Buffer] => [
                    order.order.ledgerOutRef.toString("hex"),
                    output(order),
                  ]),
                ),
                (outRefs) => [...outRefs].sort(),
              );
            expect(yield* reserved(({ output }) => output)).toEqual(
              hex([own, projected]),
            );
            const attackers = signedWithdrawal({ signer: 0x77 }).output;
            expect(yield* reserved(() => attackers)).toEqual(hex([hostile]));
            expect(yield* reserved(({ output }) => output)).toEqual(
              hex([own, projected]),
            );

            // An admission batch finds the outputs its transactions spend in
            // the ledger or among those the batch itself creates; one found
            // in neither is a missing input, which is not refused here.
            const spends = (withdrawals: typeof all, produced: typeof all) =>
              ({
                graph: {
                  spentOutRefHexes: hex(withdrawals),
                  produced: produced.map(({ order, output }) => ({
                    outref: order.ledgerOutRef,
                    output,
                  })),
                },
              }) as unknown as PhaseAValidatedTx;
            const ledger = new Map(
              [own, hostile].map(({ order, output }) => [
                order.ledgerOutRef.toString("hex"),
                output,
              ]),
            );
            const batch = [spends([own, hostile], []), spends([projected], [])];
            const refused = (candidates: typeof batch) =>
              Effect.map(
                reservedSpentOutRefs(candidates, orders, ledger),
                (outRefs) => [...outRefs].sort(),
              );
            expect(yield* refused(batch)).toEqual(hex([own]));
            expect(yield* refused([...batch, spends([], [projected])])).toEqual(
              hex([own, projected]),
            );
            // The per-outref reads stay unfiltered: a withdrawal of the output
            // it names must still find it.
            expect(
              yield* MempoolLedgerDB.retrieveSpendableByTxOutRefs(
                all.map(({ order }) => order.ledgerOutRef),
              ),
            ).toHaveLength(all.length);
          }),
        ),
    );

    it.effect("leaves an undecodable withdrawal out of the pending set", () =>
      isolatedDb(
        Effect.gen(function* () {
          const valid = withdrawal(
            "undecodable-valid",
            WithdrawalsDB.Status.Awaiting,
            null,
          );
          const undecodable = {
            ...withdrawal("undecodable", WithdrawalsDB.Status.Awaiting, null),
            l2_outref: Buffer.from("ff", "hex"),
          };
          yield* insertWithdrawals([valid, undecodable]);
          const pending = yield* WithdrawalsDB.retrievePendingWithdrawalOrders;
          expect(pending.size).toBe(1);
        }),
      ),
    );
  });
};
