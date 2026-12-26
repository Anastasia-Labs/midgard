import {
  deriveMidgardForcedTxFaultEvidenceMaterial,
  screenMidgardForcedTxAdmission,
} from "@al-ft/midgard-core";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { RejectCodes } from "@al-ft/midgard-validation/types";
import { replayValidationVerdictEvent } from "@al-ft/midgard-validation/validation-machine";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { ForcedTransactionsDB } from "../src/database/index.js";
import { classifyForcedTransactions } from "../src/mpf/event-window.classify-forced-transactions.js";
import {
  MINT_ADMITTED_UNDECODABLE,
  MINT_REFUSED,
} from "./forced-mint-boundary.fixtures.js";
import {
  forcedEntry,
  type makeSignedEffectfulTransaction,
} from "./forced-transactions.make-signed-effectful-transaction.js";
import { expectForcedBlockAdmission } from "./helpers/forced-block-admission.js";
import { ledgerOf } from "./helpers/ledger-of.js";

const time = new Date("2026-07-23T12:01:00.000Z");

/**
 * The tx-order mint is the forced admission boundary. A transaction it
 * refuses never becomes an order; a transaction it admits always gets a
 * forced leaf, even when its items do not decode, and the DA committee
 * accepts the block that carries that leaf.
 */
describe("forced admission at the tx-order mint", () => {
  it.each(MINT_REFUSED)(
    "the mint refuses a forced transaction with %s",
    (_name, check, bytes) => {
      const tx = bytes();
      expect(
        screenMidgardForcedTxAdmission(
          deriveMidgardForcedTxFaultEvidenceMaterial(tx).canonical,
        )?.check,
      ).toBe(check);
      expect(() =>
        SDKUsers.deriveTxOrderMaterial({
          submittedTxCbor: tx,
          owner: Buffer.alloc(28),
        }),
      ).toThrow();
    },
  );

  it.each(MINT_ADMITTED_UNDECODABLE)(
    "an admitted order with %s is rejected at its first fault and accepted by the committee",
    async (_name, reason, bytes) => {
      const tx = bytes();
      expect(
        screenMidgardForcedTxAdmission(
          deriveMidgardForcedTxFaultEvidenceMaterial(tx).canonical,
        ),
      ).toBeNull();
      expect(
        SDKUsers.deriveTxOrderMaterial({
          submittedTxCbor: tx,
          owner: Buffer.alloc(28),
        }).transactionId,
      ).toBe(
        deriveMidgardForcedTxFaultEvidenceMaterial(tx).transactionId.toString(
          "hex",
        ),
      );

      const [classified] = await Effect.runPromise(
        classifyForcedTransactions({
          entries: [
            await forcedEntry({
              label: 21,
              transaction: { canonicalCbor: tx } as ReturnType<
                typeof makeSignedEffectfulTransaction
              >,
            }),
          ],
          ledger: await ledgerOf([]),
          blockTime: time,
          validation: {
            l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
            expectedNetworkId: 0n,
            minFeeA: 0n,
            minFeeB: 0n,
            bucketConcurrency: 1,
            slotForUnixTime: () => 100n,
          },
        }),
      );
      const result = classified!;
      const leaf = Data.from(
        result.entry[
          ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE
        ].toString("hex"),
        SDK.ForcedInclusionTxV1,
      );
      expect(leaf.verdict).toEqual({ ForcedTxInvalid: { reason } });
      const code =
        typeof reason === "object" && "InputNotFound" in reason
          ? RejectCodes.InputNotFound
          : RejectCodes.InvalidFieldType;
      expect(result.rejectionCode).toBe(code);
      expect(result.ledgerOps).toEqual([]);

      // The shared verdict replay (watcher and foreign import) agrees.
      const replay = await Effect.runPromise(
        replayValidationVerdictEvent({
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          canonicalTransactionCbor: tx,
          sourceKind: "forced",
          ledgerWitnessEntries: result.ledgerWitnessEntries,
          blockTimeMs: time.getTime(),
          expectedNetworkId: 0n,
          minFeeA: 0n,
          minFeeB: 0n,
          blockSlot: 100n,
        }),
      );
      expect(replay.verdict).toBe("rejected");
      expect(replay.rejection?.code).toBe(code);

      await expectForcedBlockAdmission(result, time);
    },
  );
});
