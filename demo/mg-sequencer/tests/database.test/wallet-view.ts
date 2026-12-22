import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import { signedWithdrawal } from "@al-ft/midgard-sdk/test-support/signed-withdrawal";
import { it } from "@effect/vitest";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import { MempoolLedgerDB, WithdrawalsDB } from "../../src/database/index.js";
import { decodeWithdrawalLedgerOutRef } from "../../src/database/withdrawal-ledger-outref.decode.js";
import { insertWithdrawals } from "../helpers/event-rows.js";
import { isolatedDb } from "./fixtures.environment.js";
import { signedWithdrawalEntry } from "./fixtures.events.js";
import { ledgerEntry1 } from "./fixtures.ledger.js";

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

    it.effect("hides the outputs pending withdrawals will take", () =>
      isolatedDb(
        Effect.gen(function* () {
          yield* WithdrawalsDB.clear;
          yield* MempoolLedgerDB.clear;
          const { Awaiting, Projected, Finalized } = WithdrawalsDB.Status;
          const { WithdrawalIsValid, SpentWithdrawalUtxo } =
            WithdrawalsDB.Validity;
          const order = (byte: string) =>
            signedWithdrawal({ txId: byte.repeat(32) });
          const awaiting = order("a1");
          const projected = order("a2");
          // Classified invalid: its output stays the user's to spend.
          const invalid = order("a3");
          const finalized = order("a4");
          const unreadable = order("a5");
          yield* insertWithdrawals([
            signedWithdrawalEntry("awaiting", awaiting),
            signedWithdrawalEntry(
              "projected",
              projected,
              Projected,
              WithdrawalIsValid,
            ),
            signedWithdrawalEntry(
              "invalid",
              invalid,
              Projected,
              SpentWithdrawalUtxo,
            ),
            signedWithdrawalEntry(
              "finalized",
              finalized,
              Finalized,
              WithdrawalIsValid,
            ),
            {
              ...signedWithdrawalEntry("unreadable", unreadable, Awaiting),
              [WithdrawalsDB.Columns.RAW_EVENT_INFO]: Buffer.from("ff", "hex"),
            },
          ]);
          const all = [awaiting, projected, invalid, finalized, unreadable];
          yield* MempoolLedgerDB.insert(
            all.map(({ order, output, holderAddress }) => ({
              ...ledgerEntry1,
              [MempoolLedgerDB.Columns.OUTREF]: order.ledgerOutRef,
              [MempoolLedgerDB.Columns.OUTPUT]: output,
              [MempoolLedgerDB.Columns.ADDRESS]: holderAddress,
            })),
          );
          const visible = yield* MempoolLedgerDB.retrieveSpendableByAddress(
            awaiting.holderAddress,
          );
          expect(
            visible
              .map((row) => row[MempoolLedgerDB.Columns.OUTREF].toString("hex"))
              .sort(),
          ).toEqual(
            [invalid, finalized, unreadable].map(({ order }) =>
              order.ledgerOutRef.toString("hex"),
            ),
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
  });
};
