import { CML } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  cardanoRedeemersToMidgardPreimageCbor,
  midgardRedeemersToCardano,
} from "../src/codec/native-redeemer.js";
import { encodeMidgardFieldPreimageForField } from "../src/codec/native-tx-field-items.js";

const unaryConstructorDataCborHex = (depth: number): string =>
  "d8799f".repeat(depth) + "00" + "ff".repeat(depth);

/** A one-item field-8 preimage under §5.1's envelope. */
const spendRedeemerPreimage = (dataCborHex: string): Buffer =>
  encodeMidgardFieldPreimageForField({
    fieldIndex: 8,
    items: [
      {
        purpose: "Spend",
        index: 0n,
        redeemerCbor: Buffer.from(dataCborHex, "hex"),
        executionUnits: { memory: 1n, steps: 2n },
      },
    ],
  });

/**
 * The same nesting as Cardano spells it: definite field arrays. Parsed, since
 * CML copies the whole value for each level built through its constructors.
 */
const deepCmlUnaryData = (depth: number): CML.PlutusData =>
  CML.PlutusData.from_cbor_hex(`${"d87981".repeat(depth)}00`);

const wrapInSpendRedeemers = (data: CML.PlutusData): CML.Redeemers => {
  const redeemerMap = CML.MapRedeemerKeyToRedeemerVal.new();
  redeemerMap.insert(
    CML.RedeemerKey.new(CML.RedeemerTag.Spend, 0n),
    CML.RedeemerVal.new(data, CML.ExUnits.new(1n, 2n)),
  );
  return CML.Redeemers.new_map_redeemer_key_to_redeemer_val(redeemerMap);
};

describe("redeemer Data validation without a CML probe", () => {
  it("normalizes a depth-4,043 Cardano redeemer into the exact Midgard preimage", () => {
    const redeemers = wrapInSpendRedeemers(deepCmlUnaryData(4_043));
    const preimage = cardanoRedeemersToMidgardPreimageCbor(redeemers);
    expect(preimage.toString("hex")).toBe(
      spendRedeemerPreimage(unaryConstructorDataCborHex(4_043)).toString("hex"),
    );
  });

  it("validates deep Midgard redeemer entries without parsing them through CML", () => {
    // Depth 4,043, the depth the admission row above uses, exercises the
    // recursion-free entry validation and the reverse bridge's required
    // `CML.PlutusData.from_cbor_bytes` materialization, so the round-trip
    // must be exact.
    const preimage = spendRedeemerPreimage(unaryConstructorDataCborHex(4_043));
    const redeemers = midgardRedeemersToCardano(preimage);
    expect(redeemers).toBeDefined();
    const roundTripped = cardanoRedeemersToMidgardPreimageCbor(redeemers);
    expect(roundTripped.toString("hex")).toBe(preimage.toString("hex"));
  });

  it("keeps the exact rejection classes for malformed redeemer Data", () => {
    const expectFailure = (dataCborHex: string, message: string): void => {
      expect(
        () => midgardRedeemersToCardano(spendRedeemerPreimage(dataCborHex)),
        dataCborHex,
      ).toThrow(message);
    };
    // domain violations reject at the well-formedness gate
    expectFailure("f93c00", "must contain one Plutus Data item");
    expectFailure("d8789f00ff", "must contain one Plutus Data item");
    expectFailure(
      `5841${"aa".repeat(65)}`,
      "must contain one Plutus Data item",
    );
    expectFailure("d866824080", "must contain one Plutus Data item");
    expectFailure("0000", "must contain one Plutus Data item");
    expectFailure("d879", "must contain one Plutus Data item");
    // well-formed but noncanonical encodings reject at the canonicity gate
    expectFailure("5fff", "must contain canonical Plutus Data CBOR");
    expectFailure("8100", "must contain canonical Plutus Data CBOR");
    expectFailure("d8798100", "must contain canonical Plutus Data CBOR");
  });
});
