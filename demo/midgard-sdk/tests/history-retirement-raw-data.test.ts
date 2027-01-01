import {
  plutusConstrFieldCbor,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import { Data, type TxBuilder, type TxOutput } from "@lucid-evolution/lucid";
import { describe, expect, it, vi } from "vitest";

import { CardanoDatum } from "../src/ledger-state.js";
import {
  cardanoDatumCborToOutputDatum,
  claimOutputWithCardanoDatumIndex,
  payToAddressWithCardanoDatum,
} from "../src/reserve-payout.address-data-to-bech32.js";
import { EventHistoryPayload } from "../src/user-events/history.js";

const owner = "aa".repeat(28);
const address = {
  paymentCredential: { PublicKeyCredential: [owner] as [string] },
  stakeCredential: null,
};
const payload: EventHistoryPayload = {
  WithdrawalPayload: {
    event: {
      id: { transactionId: "bb".repeat(32), outputIndex: 0n },
      info: {
        body: {
          l2_outref: { transactionId: "cc".repeat(32), outputIndex: 1n },
          l2_owner: owner,
          l2_value: new Map([["", new Map([["", 20_000_000n]])]]),
          l1_address: address,
          l1_datum: { InlineDatum: { data: 0n } },
        },
        signature: ["dd".repeat(32), "ee".repeat(64)],
        validity: "WithdrawalIsValid",
      },
    },
    refund_address: address,
    refund_datum: { InlineDatum: { data: 0n } },
  },
};

describe("direct retirement raw output assembly (no ledger evaluation)", () => {
  it.each(["a2020a010b", "a3020a010b020c"])(
    "retains direct l1_datum and refund_datum %s verbatim through output selection",
    (raw) => {
      const payloadCbor = replacePlutusConstrFieldCbor(
        replacePlutusConstrFieldCbor(
          Data.to(payload, EventHistoryPayload),
          [0, 1, 0, 4, 0],
          raw,
        ),
        [2, 0],
        raw,
      );
      const bodyCbor = plutusConstrFieldCbor(payloadCbor, [0, 1, 0]);
      const l1DatumWrapper = plutusConstrFieldCbor(bodyCbor, [4]);
      const refundWrapper = plutusConstrFieldCbor(payloadCbor, [2]);
      for (const wrapper of [l1DatumWrapper, refundWrapper]) {
        const pay = vi.fn();
        const tx = { pay: { ToAddressWithData: pay } } as unknown as TxBuilder;
        const assets = { lovelace: 20_000_000n };
        payToAddressWithCardanoDatum(tx, "destination", wrapper, assets);
        expect(pay).toHaveBeenCalledWith(
          "destination",
          { kind: "inline", value: raw },
          assets,
        );
        const expected: TxOutput = {
          address: "destination",
          assets,
          datum: raw,
        };
        const normalized: TxOutput = { ...expected, datum: "a2010b020a" };
        const used = new Set<number>();
        expect(
          claimOutputWithCardanoDatumIndex(
            [normalized, expected, expected],
            used,
            "destination",
            wrapper,
            assets,
            "first match",
          ),
        ).toBe(1n);
        // Second identical withdrawal output claims the next unused index cleanly.
        expect(
          claimOutputWithCardanoDatumIndex(
            [normalized, expected, expected],
            used,
            "destination",
            wrapper,
            assets,
            "second match",
          ),
        ).toBe(2n);
        expect(() =>
          claimOutputWithCardanoDatumIndex(
            [normalized],
            new Set(),
            "destination",
            wrapper,
            assets,
            "missing",
          ),
        ).toThrow();
      }
    },
  );

  it("preserves absent/hash datum cases", () => {
    expect(
      cardanoDatumCborToOutputDatum(Data.to("NoDatum", CardanoDatum)),
    ).toBeUndefined();
    expect(
      cardanoDatumCborToOutputDatum(
        Data.to({ DatumHash: { hash: "12".repeat(32) } }, CardanoDatum),
      ),
    ).toEqual({ kind: "hash", value: "12".repeat(32) });
  });
});
