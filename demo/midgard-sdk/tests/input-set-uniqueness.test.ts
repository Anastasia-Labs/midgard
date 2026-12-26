import { Constr, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  decodeInputSetUniquenessStep02Datum,
  InputSetUniquenessForcedStep02Datum,
  InputSetUniquenessForcedStep02State,
  InputSetUniquenessStep02Datum,
  InputSetUniquenessStep04ArgsSchema,
  type InputSetUniquenessStep04FullSpendRedeemer,
  InputSetUniquenessStep04FullSpendRedeemer as Step04FullSpendRedeemerSchema,
} from "../src/fraud-proof/input-set-uniqueness.js";

const PROVER = "aa".repeat(28);
const TX_ID = "bb".repeat(32);

describe("input-set-uniqueness v1 wire codecs", () => {
  it("decodes legacy 1-field accepted and 2-field forced step-02 datums", () => {
    const legacyCbor = Data.to(
      { fraud_prover: PROVER, data: { bad_tx_id: TX_ID } },
      InputSetUniquenessStep02Datum,
    );
    expect(decodeInputSetUniquenessStep02Datum(legacyCbor)).toEqual({
      fraud_prover: PROVER,
      data: { bad_tx_id: TX_ID, source_kind: 0n },
    });

    const forcedStateCbor = Data.to(
      { bad_tx_id: TX_ID, source_kind: 1n },
      InputSetUniquenessForcedStep02State,
    );
    expect(forcedStateCbor).toBe(`d8799f5820${TX_ID}01ff`);

    const forcedCbor = Data.to(
      {
        fraud_prover: PROVER,
        data: { bad_tx_id: TX_ID, source_kind: 1n },
      },
      InputSetUniquenessForcedStep02Datum,
    );
    expect(decodeInputSetUniquenessStep02Datum(forcedCbor)).toEqual({
      fraud_prover: PROVER,
      data: { bad_tx_id: TX_ID, source_kind: 1n },
    });

    const noneCbor = Data.to(
      { fraud_prover: PROVER, data: null },
      InputSetUniquenessStep02Datum,
    );
    expect(decodeInputSetUniquenessStep02Datum(noneCbor)).toEqual({
      fraud_prover: PROVER,
      data: null,
    });
  });

  it("rejects out-of-range source_kind and malformed step-02 state field counts", () => {
    const badKindCbor = Data.to(
      {
        fraud_prover: PROVER,
        data: { bad_tx_id: TX_ID, source_kind: 2n },
      },
      InputSetUniquenessForcedStep02Datum,
    );
    expect(() => decodeInputSetUniquenessStep02Datum(badKindCbor)).toThrow(
      /source_kind must be 0 or 1/u,
    );

    const threeFieldDatum = Data.to(
      new Constr(0, [PROVER, new Constr(0, [new Constr(0, [TX_ID, 1n, 0n])])]),
    );
    expect(() => decodeInputSetUniquenessStep02Datum(threeFieldDatum)).toThrow(
      /expects 1 or 2 fields/u,
    );
  });

  it("pins step-04 Arm 2 (ItemDistinct) wire encoding while keeping the blueprint-parity schema 2-arm", () => {
    expect(
      (InputSetUniquenessStep04ArgsSchema as { anyOf: readonly unknown[] })
        .anyOf,
    ).toHaveLength(2);

    const redeemer: InputSetUniquenessStep04FullSpendRedeemer = {
      Continue: [
        {
          ItemDistinct: {
            input_index: 0n,
            output_index: 1n,
            fraud_proof_mint_redeemer_index: 2n,
            native_tx_compact_cbor: "deadbeef",
            field1_carriage: { Inline: { preimage: "80" } },
            field2_carriage: { RawUtxo: { ref_input_index: 3n } },
          },
        },
      ],
    };
    const encoded = Data.to(redeemer, Step04FullSpendRedeemerSchema);
    // Continue (Constr 1 = d87a9f) -> ItemDistinct (Constr 2 = d87b9f) ->
    // 0, 1, 2, 0x44 deadbeef, Inline("80") (d8799f4180ff), RawUtxo(3) (d87a9f03ff)
    expect(encoded).toBe(
      "d87a9fd87b9f00010244deadbeef" + "d8799f4180ff" + "d87a9f03ffff" + "ff",
    );
    expect(Data.from(encoded, Step04FullSpendRedeemerSchema)).toEqual(redeemer);
  });
});
