import { deriveMidgardTxFieldPreimages } from "@al-ft/midgard-core";
import { decodeSingleCbor } from "@al-ft/midgard-core/codec";
import { describe, expect, it } from "vitest";

import {
  type DeterministicValidationMachineTrace,
  redeemerPointerMatchesPurpose,
  redeemerTagForPurposeKind,
  type ValidationMachineWorkWitness,
} from "../src/index.js";

describe("V1 purpose-kind to redeemer-pointer mapping", () => {
  it("matches the exhaustive canonical vector and rejects adjacent values", () => {
    const canonical = [
      { purposeKind: 0, redeemerTag: 0 },
      { purposeKind: 1, redeemerTag: 1 },
      { purposeKind: 2, redeemerTag: 3 },
      { purposeKind: 3, redeemerTag: 6 },
    ] as const;

    for (const { purposeKind, redeemerTag } of canonical) {
      expect(redeemerTagForPurposeKind(purposeKind)).toBe(redeemerTag);
      expect(
        redeemerPointerMatchesPurpose({
          purposeKind,
          purposeIndex: 7n,
          redeemerTag,
          redeemerIndex: 7n,
        }),
      ).toBe(true);
      expect(
        redeemerPointerMatchesPurpose({
          purposeKind,
          purposeIndex: 7n,
          redeemerTag,
          redeemerIndex: 8n,
        }),
      ).toBe(false);
    }

    for (const purposeKind of [-1, 4]) {
      expect(redeemerTagForPurposeKind(purposeKind)).toBeNull();
      expect(
        redeemerPointerMatchesPurpose({
          purposeKind,
          purposeIndex: 7n,
          redeemerTag: 0,
          redeemerIndex: 7n,
        }),
      ).toBe(false);
    }
    for (const redeemerTag of [-1, 2, 4, 5, 7]) {
      expect(
        redeemerPointerMatchesPurpose({
          purposeKind: 0,
          purposeIndex: 7n,
          redeemerTag,
          redeemerIndex: 7n,
        }),
      ).toBe(false);
    }
  });
});

/**
 * The field index a `canonicalDecode` step is reading.
 *
 * `TransactionFieldItemWitness` carries only a `FieldCarriageV1` — the
 * phase takes both the field index and the item index from its own control, so
 * the auxiliary does not repeat them. The control is position 4 of the step's
 * work-witness array, which is where the machine writes it, so reading it here
 * asks the same question the on-chain step does.
 */
export const canonicalDecodeFieldIndex = (
  witness: ValidationMachineWorkWitness,
): number => {
  const control = decodeSingleCbor(witness.cbor);
  if (!Array.isArray(control) || control.length !== 9) {
    throw new Error("canonicalDecode control must contain nine fields");
  }
  return Number(control[4] as bigint);
};

/**
 * The carriage plan input a field-reading step carries for one field.
 *
 * A step names no tier — §8.4's partition is applied at evidence commitment,
 * where a transaction exists to resolve reference inputs against — so what is
 * worth pinning is that the step read the **real** field, byte for byte, out
 * of the transaction under test.
 */
export const expectedFieldPlanInput = (
  txCbor: Buffer,
  fieldIndex: number,
): { readonly fieldIndex: number; readonly fieldPreimage: Buffer } => ({
  fieldIndex,
  fieldPreimage:
    deriveMidgardTxFieldPreimages(txCbor)[fieldIndex]!.preimageCbor,
});

type MintFoldWitness = Extract<
  NonNullable<ValidationMachineWorkWitness["auxiliary"]>,
  {
    readonly kind: "transactionFieldChunk" | "mintFoldAsset";
  }
>;

export const collectMintFoldWitnesses = (
  trace: DeterministicValidationMachineTrace,
): readonly MintFoldWitness[] =>
  trace.witnesses
    .filter((witness) => witness.phase === "scriptSources")
    .map((witness) => witness.auxiliary)
    .filter(
      (auxiliary): auxiliary is MintFoldWitness =>
        auxiliary?.kind === "mintFoldAsset" ||
        (auxiliary?.kind === "transactionFieldChunk" &&
          auxiliary.fieldIndex === 5),
    );
