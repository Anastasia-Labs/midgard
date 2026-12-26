import {
  MIDGARD_REJECTION_REASON_V1_ARMS,
  type MidgardRejectionReasonV1ArmName,
} from "@al-ft/midgard-core/validation-trace";
import type * as SDK from "@al-ft/midgard-sdk/core";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";

/** Complete wire-normative inventory of all 49 RejectionReasonV1 arms (0..48). */
export const ALL_49_REJECTION_REASON_ARMS: readonly MidgardRejectionReasonV1ArmName[] =
  Object.freeze([
    "FieldPreimageLengthMismatch",
    "FieldItemWidthIllegal",
    "EmptyInputs",
    "DuplicateInput",
    "ValidityIntervalMalformed",
    "NetworkIdMismatch",
    "FeeBelowMinimum",
    "AddressWitnessSignatureInvalid",
    "RequiredSignerUnsigned",
    "WitnessScriptHeaderMalformed",
    "WitnessNativeScriptMalformed",
    "WitnessNativeScriptNodeLimit",
    "WitnessNativeScriptDepthLimit",
    "WitnessNativeScriptFalse",
    "ScriptIntegrityHashMissing",
    "ObserversForbiddenOnUntaggedNetwork",
    "ObserverOrderInvalid",
    "ValidityIntervalExcludesBlockSlot",
    "InputNotFound",
    "InputSpentOutputNonCanonical",
    "ResolvedReferenceScriptMalformed",
    "ResolvedReferenceScriptNodeLimit",
    "ResolvedReferenceScriptDepthLimit",
    "SpendInputSignerMissing",
    "RedeemerMalformed",
    "OutputNonCanonical",
    "OutputReferenceScriptMalformed",
    "OutputReferenceScriptNodeLimit",
    "OutputReferenceScriptDepthLimit",
    "ProtectedOutputSignerMissing",
    "MintDeclaredAssetLimit",
    "ScriptSourceMissing",
    "RedeemerMissing",
    "UnusedScriptWitness",
    "UnusedRedeemer",
    "ExecutionNativeScriptMalformed",
    "ExecutionNativeScriptNodeLimit",
    "ExecutionNativeScriptDepthLimit",
    "ExecutionNativeScriptFalse",
    "ScriptIntegrityHashMismatch",
    "ReceivePurposePlutusV3Forbidden",
    "PlutusExecutionFailed",
    "InputAssetAccumulationLimit",
    "OutputAssetAccumulationLimit",
    "MintAssetAccumulationLimit",
    "OutputBelowMinAda",
    "ValueNotPreserved",
    "MintItemMalformed",
    "PlutusScriptUndecodable",
  ] as const);

/** Runtime check verifying 100% 1-to-1 coverage of `MIDGARD_REJECTION_REASON_V1_ARMS`. */
export const assertAll49RejectionReasonArmsCovered = (): void => {
  const coreNames = MIDGARD_REJECTION_REASON_V1_ARMS.map((arm) => arm.name);
  if (ALL_49_REJECTION_REASON_ARMS.length !== coreNames.length) {
    throw new Error(
      `Expected ${coreNames.length.toString()} RejectionReasonV1 arms, registered ${ALL_49_REJECTION_REASON_ARMS.length.toString()}`,
    );
  }
  for (let index = 0; index < coreNames.length; index += 1) {
    if (ALL_49_REJECTION_REASON_ARMS[index] !== coreNames[index]) {
      throw new Error(
        `Wire-index drift at arm ${index.toString()}: expected ${coreNames[index]!}, got ${ALL_49_REJECTION_REASON_ARMS[index]!}`,
      );
    }
  }
};

export const REJECTION_COORDINATE_MODES = [
  "inBounds",
  "outOfBounds",
  "negative",
  "wrongSourceKind",
  "wrongPurposeKind",
  "wrongFieldIndex",
] as const;

export type RejectionCoordinateMode =
  (typeof REJECTION_COORDINATE_MODES)[number];

export type RejectionReasonCoordinates = Readonly<{
  readonly mode?: RejectionCoordinateMode;
  readonly fieldIndex?: bigint;
  readonly itemIndex?: bigint;
  readonly firstFieldIndex?: bigint;
  readonly firstItemIndex?: bigint;
  readonly secondFieldIndex?: bigint;
  readonly secondItemIndex?: bigint;
  readonly witnessIndex?: bigint;
  readonly signerIndex?: bigint;
  readonly scriptIndex?: bigint;
  readonly observerIndex?: bigint;
  readonly sourceKind?: bigint;
  readonly inputIndex?: bigint;
  readonly redeemerIndex?: bigint;
  readonly outputIndex?: bigint;
  readonly policyIndex?: bigint;
  readonly purposeKind?: bigint;
  readonly purposeIndex?: bigint;
  readonly assetIndex?: bigint;
  readonly mintIndex?: bigint;
  readonly itemKind?: bigint;
  readonly decodeClass?: bigint;
}>;

export const randomCoordsForMode = (
  rng: ExtendedRng,
  mode: RejectionCoordinateMode,
): RejectionReasonCoordinates => {
  if (mode === "outOfBounds") {
    const oob = BigInt(rng.pick([5, 7, 42, 99]));
    return {
      mode,
      itemIndex: oob,
      firstItemIndex: oob,
      secondItemIndex: oob + 1n,
      witnessIndex: oob,
      signerIndex: oob,
      scriptIndex: oob,
      observerIndex: oob,
      inputIndex: oob,
      redeemerIndex: oob,
      outputIndex: oob,
      policyIndex: oob,
      purposeIndex: oob,
      assetIndex: oob,
      mintIndex: oob,
    };
  }
  if (mode === "wrongSourceKind") {
    return {
      mode,
      sourceKind: rng.pick([1n, 9n]),
      itemKind: rng.pick([1n, 9n]),
    };
  }
  if (mode === "wrongPurposeKind") {
    return { mode, purposeKind: rng.pick([3n, 9n]) };
  }
  if (mode === "wrongFieldIndex") {
    const f = rng.pick([8n, 99n]);
    return { mode, fieldIndex: f, firstFieldIndex: f, secondFieldIndex: 99n };
  }
  return { mode };
};

export const makeRejectionReasonByArm = (
  arm: MidgardRejectionReasonV1ArmName,
  c: RejectionReasonCoordinates = {},
): SDK.RejectionReason => {
  const mode = c.mode ?? "inBounds";
  const i = mode === "outOfBounds" ? 99n : mode === "negative" ? -1n : 0n;
  const fi =
    c.fieldIndex ??
    (mode === "wrongFieldIndex" ? 99n : mode === "negative" ? -1n : 0n);
  const sk =
    c.sourceKind ??
    (mode === "wrongSourceKind" ? 9n : mode === "negative" ? -1n : 0n);
  const resolvedSk = c.sourceKind ?? (mode === "inBounds" ? 1n : sk);
  const pk =
    c.purposeKind ??
    (mode === "wrongPurposeKind" ? 9n : mode === "negative" ? -1n : 0n);
  const ik =
    c.itemKind ??
    (mode === "wrongSourceKind" ? 9n : mode === "negative" ? -1n : 0n);
  switch (arm) {
    case "FieldPreimageLengthMismatch":
      return { FieldPreimageLengthMismatch: { field_index: fi } };
    case "FieldItemWidthIllegal":
      return {
        FieldItemWidthIllegal: {
          field_index: fi,
          item_index: c.itemIndex ?? i,
        },
      };
    case "EmptyInputs":
      return "EmptyInputs";
    case "DuplicateInput":
      return {
        DuplicateInput: {
          first_field_index:
            c.firstFieldIndex ??
            (mode === "wrongFieldIndex" ? 8n : mode === "negative" ? -1n : 0n),
          first_item_index: c.firstItemIndex ?? i,
          second_field_index:
            c.secondFieldIndex ??
            (mode === "wrongFieldIndex" ? 99n : mode === "negative" ? -1n : 1n),
          second_item_index: c.secondItemIndex ?? i,
        },
      };
    case "ValidityIntervalMalformed":
      return "ValidityIntervalMalformed";
    case "NetworkIdMismatch":
      return "NetworkIdMismatch";
    case "FeeBelowMinimum":
      return "FeeBelowMinimum";
    case "AddressWitnessSignatureInvalid":
      return {
        AddressWitnessSignatureInvalid: { witness_index: c.witnessIndex ?? i },
      };
    case "RequiredSignerUnsigned":
      return { RequiredSignerUnsigned: { signer_index: c.signerIndex ?? i } };
    case "WitnessScriptHeaderMalformed":
      return {
        WitnessScriptHeaderMalformed: { script_index: c.scriptIndex ?? i },
      };
    case "WitnessNativeScriptMalformed":
      return {
        WitnessNativeScriptMalformed: { script_index: c.scriptIndex ?? i },
      };
    case "WitnessNativeScriptNodeLimit":
      return {
        WitnessNativeScriptNodeLimit: { script_index: c.scriptIndex ?? i },
      };
    case "WitnessNativeScriptDepthLimit":
      return {
        WitnessNativeScriptDepthLimit: { script_index: c.scriptIndex ?? i },
      };
    case "WitnessNativeScriptFalse":
      return { WitnessNativeScriptFalse: { script_index: c.scriptIndex ?? i } };
    case "ScriptIntegrityHashMissing":
      return "ScriptIntegrityHashMissing";
    case "ObserversForbiddenOnUntaggedNetwork":
      return "ObserversForbiddenOnUntaggedNetwork";
    case "ObserverOrderInvalid":
      return {
        ObserverOrderInvalid: {
          observer_index: c.observerIndex ?? (mode === "inBounds" ? 1n : i),
        },
      };
    case "ValidityIntervalExcludesBlockSlot":
      return "ValidityIntervalExcludesBlockSlot";
    case "InputNotFound":
      return {
        InputNotFound: { source_kind: sk, input_index: c.inputIndex ?? i },
      };
    case "InputSpentOutputNonCanonical":
      return {
        InputSpentOutputNonCanonical: {
          source_kind: sk,
          input_index: c.inputIndex ?? i,
        },
      };
    case "ResolvedReferenceScriptMalformed":
      return {
        ResolvedReferenceScriptMalformed: {
          source_kind: resolvedSk,
          input_index: c.inputIndex ?? i,
        },
      };
    case "ResolvedReferenceScriptNodeLimit":
      return {
        ResolvedReferenceScriptNodeLimit: {
          source_kind: resolvedSk,
          input_index: c.inputIndex ?? i,
        },
      };
    case "ResolvedReferenceScriptDepthLimit":
      return {
        ResolvedReferenceScriptDepthLimit: {
          source_kind: resolvedSk,
          input_index: c.inputIndex ?? i,
        },
      };
    case "SpendInputSignerMissing":
      return { SpendInputSignerMissing: { input_index: c.inputIndex ?? i } };
    case "RedeemerMalformed":
      return { RedeemerMalformed: { redeemer_index: c.redeemerIndex ?? i } };
    case "OutputNonCanonical":
      return { OutputNonCanonical: { output_index: c.outputIndex ?? i } };
    case "OutputReferenceScriptMalformed":
      return {
        OutputReferenceScriptMalformed: { output_index: c.outputIndex ?? i },
      };
    case "OutputReferenceScriptNodeLimit":
      return {
        OutputReferenceScriptNodeLimit: { output_index: c.outputIndex ?? i },
      };
    case "OutputReferenceScriptDepthLimit":
      return {
        OutputReferenceScriptDepthLimit: { output_index: c.outputIndex ?? i },
      };
    case "ProtectedOutputSignerMissing":
      return {
        ProtectedOutputSignerMissing: { output_index: c.outputIndex ?? i },
      };
    case "MintDeclaredAssetLimit":
      return { MintDeclaredAssetLimit: { policy_index: c.policyIndex ?? i } };
    case "ScriptSourceMissing":
      return {
        ScriptSourceMissing: {
          purpose_kind: pk,
          purpose_index: c.purposeIndex ?? i,
        },
      };
    case "RedeemerMissing":
      return {
        RedeemerMissing: {
          purpose_kind: pk,
          purpose_index: c.purposeIndex ?? i,
        },
      };
    case "UnusedScriptWitness":
      return { UnusedScriptWitness: { script_index: c.scriptIndex ?? i } };
    case "UnusedRedeemer":
      return { UnusedRedeemer: { redeemer_index: c.redeemerIndex ?? i } };
    case "ExecutionNativeScriptMalformed":
      return {
        ExecutionNativeScriptMalformed: {
          purpose_kind: pk,
          purpose_index: c.purposeIndex ?? i,
        },
      };
    case "ExecutionNativeScriptNodeLimit":
      return {
        ExecutionNativeScriptNodeLimit: {
          purpose_kind: pk,
          purpose_index: c.purposeIndex ?? i,
        },
      };
    case "ExecutionNativeScriptDepthLimit":
      return {
        ExecutionNativeScriptDepthLimit: {
          purpose_kind: pk,
          purpose_index: c.purposeIndex ?? i,
        },
      };
    case "ExecutionNativeScriptFalse":
      return {
        ExecutionNativeScriptFalse: {
          purpose_kind: pk,
          purpose_index: c.purposeIndex ?? i,
        },
      };
    case "ScriptIntegrityHashMismatch":
      return "ScriptIntegrityHashMismatch";
    case "ReceivePurposePlutusV3Forbidden":
      return {
        ReceivePurposePlutusV3Forbidden: {
          purpose_kind:
            c.purposeKind ??
            (mode === "wrongPurposeKind" ? 9n : mode === "negative" ? -1n : 3n),
          purpose_index: c.purposeIndex ?? i,
        },
      };
    case "PlutusExecutionFailed":
      return {
        PlutusExecutionFailed: {
          purpose_kind: pk,
          purpose_index: c.purposeIndex ?? i,
        },
      };
    case "InputAssetAccumulationLimit":
      return {
        InputAssetAccumulationLimit: {
          input_index: c.inputIndex ?? i,
          asset_index: c.assetIndex ?? i,
        },
      };
    case "OutputAssetAccumulationLimit":
      return {
        OutputAssetAccumulationLimit: {
          output_index: c.outputIndex ?? i,
          asset_index: c.assetIndex ?? i,
        },
      };
    case "MintAssetAccumulationLimit":
      return { MintAssetAccumulationLimit: { mint_index: c.mintIndex ?? i } };
    case "OutputBelowMinAda":
      return { OutputBelowMinAda: { output_index: c.outputIndex ?? i } };
    case "ValueNotPreserved":
      return "ValueNotPreserved";
    case "MintItemMalformed":
      return { MintItemMalformed: { policy_index: c.policyIndex ?? i } };
    case "PlutusScriptUndecodable":
      return {
        PlutusScriptUndecodable: {
          item_kind: ik,
          item_index: c.itemIndex ?? i,
          class: c.decodeClass ?? (mode === "outOfBounds" ? 99n : 0n),
        },
      };
  }
};
