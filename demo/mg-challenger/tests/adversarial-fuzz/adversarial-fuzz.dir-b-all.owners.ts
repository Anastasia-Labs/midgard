import { encodeCborBytes } from "@al-ft/midgard-core/codec";
import type { MidgardRejectionReasonV1ArmName } from "@al-ft/midgard-core/validation-trace";
import type * as SDK from "@al-ft/midgard-sdk/core";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import type { SinglePartyFaultCategory } from "./adversarial-fuzz.types.js";
import { makeMultiAssetOutputCbor } from "./adversarial-fuzz.world-builder.js";

const DIR_B_OWNER_TABLE: Readonly<
  Record<MidgardRejectionReasonV1ArmName, SinglePartyFaultCategory>
> = {
  FieldPreimageLengthMismatch: "fieldPreimageLengthMismatch",
  FieldItemWidthIllegal: "fieldItemWidthIllegal",
  EmptyInputs: "zeroInput",
  DuplicateInput: "inputSetUniqueness",
  ValidityIntervalMalformed: "invalidRange",
  NetworkIdMismatch: "networkId",
  FeeBelowMinimum: "minFee",
  AddressWitnessSignatureInvalid: "invalidSignature",
  RequiredSignerUnsigned: "missingSignature",
  WitnessScriptHeaderMalformed: "witnessScriptDecoding",
  WitnessNativeScriptMalformed: "witnessScriptDecoding",
  WitnessNativeScriptNodeLimit: "witnessScriptDecoding",
  WitnessNativeScriptDepthLimit: "witnessScriptDecoding",
  WitnessNativeScriptFalse: "nativeScriptInvalid",
  ScriptIntegrityHashMissing: "scriptIntegrityHashMissing",
  ObserversForbiddenOnUntaggedNetwork: "observersForbiddenOnUntaggedNetwork",
  ObserverOrderInvalid: "observerOrderInvalid",
  ValidityIntervalExcludesBlockSlot: "invalidRange",
  InputNotFound: "nonExistentInput",
  InputSpentOutputNonCanonical: "resolvedOutputNonCanonical",
  ResolvedReferenceScriptMalformed: "nativeScriptDecoding",
  ResolvedReferenceScriptNodeLimit: "nativeScriptDecoding",
  ResolvedReferenceScriptDepthLimit: "nativeScriptDecoding",
  SpendInputSignerMissing: "spendInputSignerMissing",
  RedeemerMalformed: "redeemerCanonicity",
  OutputNonCanonical: "transactionOutputNonCanonical",
  OutputReferenceScriptMalformed: "outputReferenceScriptDecoding",
  OutputReferenceScriptNodeLimit: "outputReferenceScriptDecoding",
  OutputReferenceScriptDepthLimit: "outputReferenceScriptDecoding",
  ProtectedOutputSignerMissing: "protectedOutputSignerMissing",
  MintDeclaredAssetLimit: "mintDeclaredAssetLimit",
  ScriptSourceMissing: "missingScriptSource",
  RedeemerMissing: "missingRedeemer",
  UnusedScriptWitness: "unusedScriptWitness",
  UnusedRedeemer: "unusedRedeemer",
  ExecutionNativeScriptMalformed: "executionSourceScriptDecoding",
  ExecutionNativeScriptNodeLimit: "executionSourceScriptDecoding",
  ExecutionNativeScriptDepthLimit: "executionSourceScriptDecoding",
  ExecutionNativeScriptFalse: "executionNativeScriptInvalid",
  ScriptIntegrityHashMismatch: "scriptIntegrityHashMismatch",
  ReceivePurposePlutusV3Forbidden: "receivePurposeLanguage",
  PlutusExecutionFailed: "redeemerCanonicity",
  InputAssetAccumulationLimit: "distinctAssetAccumulationLimit",
  OutputAssetAccumulationLimit: "distinctAssetAccumulationLimit",
  MintAssetAccumulationLimit: "distinctAssetAccumulationLimit",
  OutputBelowMinAda: "minAda",
  ValueNotPreserved: "valueNotPreserved",
  MintItemMalformed: "mintItemNonCanonical",
  PlutusScriptUndecodable: "witnessScriptDecoding",
};

export const expectedDirBOwnerForArm = (
  arm: MidgardRejectionReasonV1ArmName,
  reason: SDK.RejectionReason,
): SinglePartyFaultCategory => {
  if (
    arm === "InputNotFound" &&
    typeof reason === "object" &&
    "InputNotFound" in reason &&
    reason.InputNotFound.source_kind === 1n
  ) {
    return "noReferenceInput";
  }
  if (
    arm === "PlutusScriptUndecodable" &&
    typeof reason === "object" &&
    "PlutusScriptUndecodable" in reason &&
    reason.PlutusScriptUndecodable.item_kind === 1n
  ) {
    return "outputReferenceScriptDecoding";
  }
  return DIR_B_OWNER_TABLE[arm];
};

/**
 * Builds an L1-admissible (`screenMidgardForcedTxAdmission`-passing) output
 * carrying non-canonical CBOR so it enters a forced tx and triggers
 * `OutputNonCanonical` at Phase 8 without tripping the L1 tx-order door.
 */
export const makeNonCanonicalOutputBait = (
  rng: ExtendedRng,
  addressBytes: Buffer,
  lovelace: bigint,
): Readonly<{ readonly output: Buffer; readonly label: string }> => {
  const variant = rng.int(3);
  if (variant === 0) {
    const u64 = Buffer.alloc(8);
    u64.writeBigUInt64BE(lovelace);
    return {
      output: Buffer.concat([
        Buffer.from([0xa2, 0x00]),
        encodeCborBytes(addressBytes),
        Buffer.from([0x01, 0x82, 0x1b]),
        u64,
        Buffer.from([0xa0]),
      ]),
      label: "non-minimal-u64-lovelace",
    };
  }
  if (variant === 1) {
    return {
      output: makeMultiAssetOutputCbor({
        addressBytes,
        lovelace,
        datumCbor: Buffer.from("1800", "hex"),
      }),
      label: "non-canonical-inline-datum-1800",
    };
  }
  const u64 = Buffer.alloc(8);
  u64.writeBigUInt64BE(lovelace);
  return {
    output: Buffer.concat([
      Buffer.from([0xa2, 0x00]),
      encodeCborBytes(addressBytes),
      Buffer.from([0x01, 0x82, 0x1b]),
      u64,
      Buffer.from([0xa1, 0x58, 0x1c]),
      rng.bytes(28),
      Buffer.from([0xa2, 0x41, 0x02, 0x01, 0x41, 0x01, 0x01]),
    ]),
    label: "unsorted-value-assets-cbor",
  };
};
