import { readFileSync } from "node:fs";

import { h32 } from "@al-ft/midgard-test-support/hex";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  FieldOpening,
  fieldOpeningForField,
  isMidgardWitnessSetField,
  MIDGARD_FIELD_INDEX,
  MIDGARD_FIRST_WITNESS_SET_FIELD_INDEX,
  MidgardFieldOpeningError,
  NativeTxAnchor,
  nativeTxAnchorForField,
} from "../src/fraud-proof/field-opening.js";

/**
 * The off-chain half of the field-opening wire shapes. What it proves is that
 * the SDK and the on-chain Plutarch door agree on the wire: the constructor
 * order each sum declares, the record field order each variant carries, and
 * the §2.5 pairing a builder must not get wrong.
 *
 * The constructor orders and field tables are read out of the CIP-57 blueprint
 * schema (`onchain/plutarch/blueprint-schema.json`) and Plutarch source
 * (`FieldOpening.hs`) rather than restated, because Plutus tags a constructor
 * by its *position*.
 */

const repositoryRoot = new URL("../../../", import.meta.url);
const PLUTARCH_MODULE =
  "onchain/plutarch/src/Midgard/FaultProof/FieldOpening.hs";
const BLUEPRINT_SCHEMA_PATH = "onchain/plutarch/blueprint-schema.json";

const readRepositoryFile = (relativePath: string): string =>
  readFileSync(new URL(relativePath, repositoryRoot), "utf8");

type BlueprintVariant = Readonly<{
  title: string;
  index: number;
  fields?: readonly { readonly title?: string }[];
}>;

const blueprintDefinitions = (
  JSON.parse(readRepositoryFile(BLUEPRINT_SCHEMA_PATH)) as {
    readonly definitions: Readonly<
      Record<string, Readonly<{ anyOf?: readonly BlueprintVariant[] }>>
    >;
  }
).definitions;

const blueprintVariants = (definition: string): readonly BlueprintVariant[] => {
  const variants = blueprintDefinitions[definition]?.anyOf;
  if (variants === undefined || variants.length === 0) {
    throw new Error(`Missing blueprint definition ${definition}`);
  }
  return [...variants].sort((a, b) => a.index - b.index);
};

const blueprintConstructorOrder = (definition: string): readonly string[] =>
  blueprintVariants(definition).map((variant) => variant.title);

const blueprintVariantFieldOrder = (
  definition: string,
  variantTitle: string,
): readonly string[] => {
  const variant = blueprintVariants(definition).find(
    (entry) => entry.title === variantTitle,
  );
  if (variant?.fields === undefined || variant.fields.length === 0) {
    throw new Error(`Missing variant ${definition}.${variantTitle}`);
  }
  return variant.fields.map((field) => {
    if (field.title === undefined) {
      throw new Error(`Unnamed field on ${definition}.${variantTitle}`);
    }
    return field.title;
  });
};

const FIELD_OPENING_DEF =
  "midgard/fraud_proofs/field_opening_v1/FieldOpeningV1";

/** Plutus constructor tag for index `i` (i < 7): 121 + i, CBOR tag `d879 + i`. */
const constructorTagPrefix = (index: number): string =>
  `d8${(0x79 + index).toString(16)}`;

const TX_ID = h32(0x11);
const WITNESS_SET_HASH = h32(0x22);
const COMPACT_CBOR = "a1b2c3";
const WITNESS_SET = {
  addr_tx_wits_hash: h32(0x77),
  script_tx_wits_hash: h32(0x66),
  redeemer_tx_wits_hash: h32(0x88),
};

describe("NativeTxAnchorV1 wire contract", () => {
  it("keeps the frozen constructor order the Plutarch module declares", () => {
    const source = readRepositoryFile(PLUTARCH_MODULE);
    const bodyIndex = source.indexOf("BodyAnchor (Term s PByteString)");
    const witnessIndex = source.indexOf("WitnessAnchor (Term s PByteString)");
    expect(bodyIndex).toBeGreaterThan(-1);
    expect(witnessIndex).toBeGreaterThan(bodyIndex);
  });

  it("encodes each arm at its frozen tag with the fields flat", () => {
    // Exact CBOR, not a prefix check. Each variant carries named fields flat
    // in the constructor: `BodyAnchor { tx_id, source_kind }` is
    // `Constr 0 [B, I]`, never `Constr 0 [Constr 0 [B, I]]`.
    const body = Data.to(
      { BodyAnchor: { tx_id: TX_ID, source_kind: 0n } },
      NativeTxAnchor,
    );
    const witness = Data.to(
      {
        WitnessAnchor: {
          tx_id: TX_ID,
          witness_set_hash: WITNESS_SET_HASH,
          source_kind: 0n,
        },
      },
      NativeTxAnchor,
    );

    expect(body).toBe(`d8799f5820${TX_ID}00ff`);
    expect(witness).toBe(`d87a9f5820${TX_ID}5820${WITNESS_SET_HASH}00ff`);
    expect(body.startsWith(constructorTagPrefix(0))).toBe(true);
    expect(witness.startsWith(constructorTagPrefix(1))).toBe(true);

    expect(Data.from(body, NativeTxAnchor)).toEqual({
      BodyAnchor: { tx_id: TX_ID, source_kind: 0n },
    });
    expect(Data.from(witness, NativeTxAnchor)).toEqual({
      WitnessAnchor: {
        tx_id: TX_ID,
        witness_set_hash: WITNESS_SET_HASH,
        source_kind: 0n,
      },
    });
  });
});

describe("FieldOpeningV1 wire contract", () => {
  it("keeps the frozen constructor order the blueprint schema declares", () => {
    expect(blueprintConstructorOrder(FIELD_OPENING_DEF)).toEqual([
      "BodyFieldOpening",
      "WitnessFieldOpening",
    ]);
  });

  it("keeps each variant's frozen field order", () => {
    expect(
      blueprintVariantFieldOrder(FIELD_OPENING_DEF, "BodyFieldOpening"),
    ).toEqual(["native_tx_compact_cbor", "carriage"]);
    expect(
      blueprintVariantFieldOrder(FIELD_OPENING_DEF, "WitnessFieldOpening"),
    ).toEqual(["native_tx_compact_cbor", "witness_set", "carriage"]);
  });

  it("encodes a body opening at tag 0 with the carriage nested flat", () => {
    const opening = Data.to(
      {
        BodyFieldOpening: {
          native_tx_compact_cbor: COMPACT_CBOR,
          carriage: { Inline: { preimage: "80" } },
        },
      },
      FieldOpening,
    );
    expect(opening).toBe(`d8799f43${COMPACT_CBOR}d8799f4180ffff`);
    expect(opening.startsWith(constructorTagPrefix(0))).toBe(true);
    expect(Data.from(opening, FieldOpening)).toEqual({
      BodyFieldOpening: {
        native_tx_compact_cbor: COMPACT_CBOR,
        carriage: { Inline: { preimage: "80" } },
      },
    });
  });

  it("encodes a witness opening at tag 1 with the witness set between", () => {
    const opening = Data.to(
      {
        WitnessFieldOpening: {
          native_tx_compact_cbor: COMPACT_CBOR,
          witness_set: WITNESS_SET,
          carriage: { RawUtxo: { ref_input_index: 2n } },
        },
      },
      FieldOpening,
    );
    expect(opening).toBe(
      `d87a9f43${COMPACT_CBOR}d8799f5820${WITNESS_SET.addr_tx_wits_hash}5820${WITNESS_SET.script_tx_wits_hash}5820${WITNESS_SET.redeemer_tx_wits_hash}ffd87a9f02ffff`,
    );
    expect(opening.startsWith(constructorTagPrefix(1))).toBe(true);
    expect(Data.from(opening, FieldOpening)).toEqual({
      WitnessFieldOpening: {
        native_tx_compact_cbor: COMPACT_CBOR,
        witness_set: WITNESS_SET,
        carriage: { RawUtxo: { ref_input_index: 2n } },
      },
    });
  });
});

describe("§2.5 field table", () => {
  it("mirrors the Plutarch index constants exactly", () => {
    const source = readRepositoryFile(PLUTARCH_MODULE);
    const plutarchIndex = (name: string): number => {
      const match = new RegExp(`^${name}FieldIndex = (\\d)$`, "mu").exec(
        source,
      );
      if (match?.[1] === undefined) {
        throw new Error(`${name}FieldIndex is no longer declared`);
      }
      return Number(match[1]);
    };
    expect(MIDGARD_FIELD_INDEX).toEqual({
      spendInputs: plutarchIndex("spendInputs"),
      referenceInputs: plutarchIndex("referenceInputs"),
      outputs: plutarchIndex("outputs"),
      requiredObservers: plutarchIndex("requiredObservers"),
      requiredSigners: plutarchIndex("requiredSigners"),
      mint: plutarchIndex("mint"),
      scriptWitnesses: plutarchIndex("scriptWitnesses"),
      addressWitnesses: plutarchIndex("addressWitnesses"),
      redeemers: plutarchIndex("redeemers"),
    });
    // The boundary is named off the table on both sides rather than restated, so
    // this pins that the Plutarch module still derives it the same way.
    expect(MIDGARD_FIRST_WITNESS_SET_FIELD_INDEX).toBe(6);
    expect(
      /^firstWitnessSetFieldIndex = scriptWitnessesFieldIndex$/mu.test(source),
    ).toBe(true);
  });

  it("splits the nine fields at 6", () => {
    expect([0, 1, 2, 3, 4, 5].map(isMidgardWitnessSetField)).toEqual([
      false,
      false,
      false,
      false,
      false,
      false,
    ]);
    expect([6, 7, 8].map(isMidgardWitnessSetField)).toEqual([true, true, true]);
  });
});

describe("the §2.5 pairing is derived, not chosen", () => {
  it("anchors a body field on BodyAnchor and a witness field on WitnessAnchor", () => {
    expect(
      nativeTxAnchorForField({
        sourceKind: 0n,
        fieldIndex: MIDGARD_FIELD_INDEX.spendInputs,
        txId: TX_ID,
      }),
    ).toEqual({ BodyAnchor: { tx_id: TX_ID, source_kind: 0n } });
    expect(
      nativeTxAnchorForField({
        sourceKind: 0n,
        fieldIndex: MIDGARD_FIELD_INDEX.addressWitnesses,
        txId: TX_ID,
        witnessSetHash: WITNESS_SET_HASH,
      }),
    ).toEqual({
      WitnessAnchor: {
        tx_id: TX_ID,
        witness_set_hash: WITNESS_SET_HASH,
        source_kind: 0n,
      },
    });
  });

  it("refuses a witness anchor with no witness_set_hash to anchor", () => {
    expect(() =>
      nativeTxAnchorForField({
        sourceKind: 0n,
        fieldIndex: MIDGARD_FIELD_INDEX.scriptWitnesses,
        txId: TX_ID,
      }),
    ).toThrow(MidgardFieldOpeningError);
  });

  it("refuses a body anchor handed a witness_set_hash it cannot carry", () => {
    expect(() =>
      nativeTxAnchorForField({
        sourceKind: 0n,
        fieldIndex: MIDGARD_FIELD_INDEX.outputs,
        txId: TX_ID,
        witnessSetHash: WITNESS_SET_HASH,
      }),
    ).toThrow(MidgardFieldOpeningError);
  });

  it("opens a body field with no witness set and a witness field with one", () => {
    expect(
      fieldOpeningForField({
        fieldIndex: MIDGARD_FIELD_INDEX.spendInputs,
        nativeTxCompactCbor: COMPACT_CBOR,
        carriage: { Inline: { preimage: "80" } },
      }),
    ).toEqual({
      BodyFieldOpening: {
        native_tx_compact_cbor: COMPACT_CBOR,
        carriage: { Inline: { preimage: "80" } },
      },
    });
    expect(
      fieldOpeningForField({
        fieldIndex: MIDGARD_FIELD_INDEX.addressWitnesses,
        nativeTxCompactCbor: COMPACT_CBOR,
        carriage: { Inline: { preimage: "80" } },
        witnessSet: WITNESS_SET,
      }),
    ).toEqual({
      WitnessFieldOpening: {
        native_tx_compact_cbor: COMPACT_CBOR,
        witness_set: WITNESS_SET,
        carriage: { Inline: { preimage: "80" } },
      },
    });
  });

  it("refuses a witness opening with no witness set, and a body one carrying one", () => {
    expect(() =>
      fieldOpeningForField({
        fieldIndex: MIDGARD_FIELD_INDEX.redeemers,
        nativeTxCompactCbor: COMPACT_CBOR,
        carriage: { Inline: { preimage: "80" } },
      }),
    ).toThrow(MidgardFieldOpeningError);
    expect(() =>
      fieldOpeningForField({
        fieldIndex: MIDGARD_FIELD_INDEX.mint,
        nativeTxCompactCbor: COMPACT_CBOR,
        carriage: { Inline: { preimage: "80" } },
        witnessSet: WITNESS_SET,
      }),
    ).toThrow(MidgardFieldOpeningError);
  });

  it("refuses a field index §2.5 does not name", () => {
    for (const fieldIndex of [-1, 9, 1.5]) {
      expect(() =>
        nativeTxAnchorForField({ sourceKind: 0n, fieldIndex, txId: TX_ID }),
      ).toThrow(MidgardFieldOpeningError);
    }
  });
});

describe("tier 3 is admissible at every field", () => {
  const certified = {
    Certified: { cert_ref_input_index: 0n, chunk_ref_input_indices: [1n, 2n] },
  };

  /**
   * Door parity: this module emits exactly what the on-chain door accepts,
   * which includes tier-3 carriage of a witness-set field.
   */
  it("emits a certified carriage on every witness-set field", () => {
    for (const fieldIndex of [6, 7, 8]) {
      expect(
        fieldOpeningForField({
          fieldIndex,
          nativeTxCompactCbor: COMPACT_CBOR,
          carriage: certified,
          witnessSet: WITNESS_SET,
        }),
      ).toEqual({
        WitnessFieldOpening: {
          native_tx_compact_cbor: COMPACT_CBOR,
          witness_set: WITNESS_SET,
          carriage: certified,
        },
      });
    }
  });

  /** The body direction, pinned from the other side exactly as before. */
  it("still admits a certified carriage on every body field", () => {
    for (const fieldIndex of [0, 1, 2, 3, 4, 5]) {
      expect(
        fieldOpeningForField({
          fieldIndex,
          nativeTxCompactCbor: COMPACT_CBOR,
          carriage: certified,
        }),
      ).toEqual({
        BodyFieldOpening: {
          native_tx_compact_cbor: COMPACT_CBOR,
          carriage: certified,
        },
      });
    }
  });
});
