import {
  decodeMidgardRedeemerWitnessFieldPreimage,
  MIDGARD_REDEEMER_PURPOSE_TAGS,
  validateCanonicalPlutusDataCbor,
} from "@al-ft/midgard-core/codec";
import { encodeCbor } from "@al-ft/midgard-core/codec/cbor";
import { assertMidgardPlutusDataWellFormed } from "@al-ft/midgard-core/plutus-data-cbor";
import { CML, Constr } from "@lucid-evolution/lucid";

import { txOutRefData } from "./tx-out-ref.js";

export const MidgardRedeemerTag = {
  Spend: CML.RedeemerTag.Spend,
  Mint: CML.RedeemerTag.Mint,
  Reward: CML.RedeemerTag.Reward,
  Receiving: 6,
} as const;

export type MidgardRedeemerPointer = {
  readonly tag: number;
  readonly index: bigint;
};

export type DecodedMidgardRedeemer = MidgardRedeemerPointer & {
  readonly dataCborHex: string;
  readonly exUnits: {
    readonly memory: bigint;
    readonly steps: bigint;
  };
};

export const midgardRedeemerPointerKey = (
  pointer: MidgardRedeemerPointer,
): string => `${pointer.tag}:${pointer.index.toString(10)}`;

const ensureSupportedTag = (tag: number, fieldName: string): void => {
  if (
    tag !== Number(MidgardRedeemerTag.Spend) &&
    tag !== Number(MidgardRedeemerTag.Mint) &&
    tag !== Number(MidgardRedeemerTag.Reward) &&
    tag !== Number(MidgardRedeemerTag.Receiving)
  ) {
    throw new Error(`${fieldName} has unsupported redeemer tag ${tag}`);
  }
};

const decodeRedeemerDataCbor = (
  value: unknown,
  fieldName: string,
  requireCanonicalData: boolean,
): Buffer => {
  const bytes =
    value instanceof Uint8Array
      ? Buffer.isBuffer(value)
        ? value
        : Buffer.from(value)
      : encodeCbor(value);
  if (requireCanonicalData) {
    return validateCanonicalPlutusDataCbor(bytes, fieldName);
  }
  try {
    assertMidgardPlutusDataWellFormed(bytes);
  } catch (cause) {
    throw new Error(`${fieldName} must encode Plutus Data: ${String(cause)}`);
  }
  return bytes;
};

export const decodeMidgardRedeemersBytes = (
  preimageCbor: Uint8Array,
  requireCanonicalData = false,
): readonly (MidgardRedeemerPointer & {
  readonly dataCbor: Buffer;
  readonly exUnits: { readonly memory: bigint; readonly steps: bigint };
})[] =>
  decodeMidgardRedeemerWitnessFieldPreimage(preimageCbor).map(
    (witness, index) => {
      const fieldName = `redeemers[${index}]`;
      const tag = MIDGARD_REDEEMER_PURPOSE_TAGS[witness.purpose];
      ensureSupportedTag(tag, `${fieldName}.tag`);
      return {
        tag,
        index: witness.index,
        dataCbor: decodeRedeemerDataCbor(
          witness.redeemerCbor,
          `${fieldName}.data`,
          requireCanonicalData,
        ),
        exUnits: {
          memory: witness.executionUnits.memory,
          steps: witness.executionUnits.steps,
        },
      };
    },
  );

export const decodeMidgardRedeemers = (
  preimageCbor: Uint8Array,
  requireCanonicalData = false,
): readonly DecodedMidgardRedeemer[] =>
  decodeMidgardRedeemersBytes(preimageCbor, requireCanonicalData).map(
    (redeemer) => ({
      tag: redeemer.tag,
      index: redeemer.index,
      dataCborHex: redeemer.dataCbor.toString("hex"),
      exUnits: redeemer.exUnits,
    }),
  );

export const findRedeemerByPointer = <T extends MidgardRedeemerPointer>(
  redeemers: readonly T[],
  pointer: MidgardRedeemerPointer,
): T | undefined => {
  return redeemers.find(
    (redeemer) =>
      redeemer.tag === pointer.tag && redeemer.index === pointer.index,
  );
};

export type MidgardScriptPurpose =
  | {
      readonly kind: "mint";
      readonly scriptHash: string;
      readonly policyId: string;
    }
  | {
      readonly kind: "spend";
      readonly scriptHash: string;
      readonly outRefHex: string;
    }
  | { readonly kind: "observe"; readonly scriptHash: string }
  | { readonly kind: "receive"; readonly scriptHash: string };

const scriptCredentialData = (scriptHash: string): Constr<unknown> =>
  new Constr(1, [scriptHash]);

export const cardanoScriptPurposeData = (
  purpose: MidgardScriptPurpose,
): Constr<unknown> => {
  switch (purpose.kind) {
    case "mint":
      return new Constr(0, [purpose.policyId]);
    case "spend":
      return new Constr(1, [txOutRefData(purpose.outRefHex)]);
    case "observe":
      return new Constr(2, [scriptCredentialData(purpose.scriptHash)]);
    case "receive":
      throw new Error("Receiving scripts do not have a Cardano script purpose");
  }
};

export const midgardScriptPurposeData = (
  purpose: MidgardScriptPurpose,
): Constr<unknown> => {
  switch (purpose.kind) {
    case "mint":
      return new Constr(0, [purpose.policyId]);
    case "spend":
      return new Constr(1, [
        purpose.scriptHash,
        txOutRefData(purpose.outRefHex),
      ]);
    case "observe":
      return new Constr(2, [purpose.scriptHash]);
    case "receive":
      return new Constr(3, [purpose.scriptHash]);
  }
};
