import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import { it } from "@effect/vitest";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import { MempoolLedgerDB, WithdrawalsDB } from "../../src/database/index.js";
import { decodeWithdrawalLedgerOutRef } from "../../src/database/withdrawal-ledger-outref.decode.js";
import { insertWithdrawals } from "../helpers/event-rows.js";
import {
  databaseFixtureBytes,
  databaseOutputReferenceId,
  databaseTxHash,
} from "./fixtures.bytes.js";
import { isolatedDb } from "./fixtures.environment.js";
import { makeHistoryWithdrawalEntry } from "./fixtures.events.js";
import { address1, ledgerEntry1 } from "./fixtures.ledger.js";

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
      "hides exactly the outrefs admission refuses as pending-withdrawal inputs",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            yield* WithdrawalsDB.clear;
            yield* MempoolLedgerDB.clear;
            const unclassified = withdrawal(
              "unclassified",
              WithdrawalsDB.Status.Awaiting,
              null,
            );
            const projectedValid = withdrawal(
              "projected-valid",
              WithdrawalsDB.Status.Projected,
              WithdrawalsDB.Validity.WithdrawalIsValid,
            );
            // Classified invalid: its output stays the user's to spend.
            const projectedInvalid = withdrawal(
              "projected-invalid",
              WithdrawalsDB.Status.Projected,
              WithdrawalsDB.Validity.SpentWithdrawalUtxo,
            );
            yield* insertWithdrawals([
              unclassified,
              projectedValid,
              projectedInvalid,
            ]);
            // Fixed ledger keys come independently from the authored logical references,
            // so mutating the extracted bridge cannot change the fixture's oracle too.
            const authored = [unclassified, projectedValid, projectedInvalid];
            const named = authored.map((entry) => {
              const logical = LucidData.from(
                entry.l2_outref.toString("hex"),
                SDK.OutputReference,
              );
              return encodeMidgardSpendInputItem({
                txId: Buffer.from(logical.transactionId, "hex"),
                outputIndex: Number(logical.outputIndex),
              });
            });
            expect(
              yield* Effect.forEach(authored, WithdrawalsDB.toLedgerOutRef),
            ).toEqual(named);
            yield* MempoolLedgerDB.insert([
              ledgerEntry1,
              ...named.map((outref) => ({ ...ledgerEntry1, outref })),
            ]);

            const hex = (entries: readonly { readonly outref: Buffer }[]) =>
              entries.map((entry) => entry.outref.toString("hex")).sort();
            const visible = hex(
              yield* MempoolLedgerDB.retrieveSpendableByAddress(address1),
            );
            expect(visible).toEqual(
              hex([ledgerEntry1, { ...ledgerEntry1, outref: named[2]! }]),
            );
            const pending =
              yield* WithdrawalsDB.retrievePendingLedgerOutRefHexes;
            expect([...pending].sort()).toEqual(
              named
                .slice(0, 2)
                .map((outref) => outref.toString("hex"))
                .sort(),
            );
            // The per-outref reads stay unfiltered: a withdrawal of the output
            // it names must still find it.
            expect(
              yield* MempoolLedgerDB.retrieveSpendableByTxOutRefs(named),
            ).toHaveLength(3);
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
          const pending = yield* WithdrawalsDB.retrievePendingLedgerOutRefHexes;
          expect(pending.size).toBe(1);
        }),
      ),
    );
  });
};
