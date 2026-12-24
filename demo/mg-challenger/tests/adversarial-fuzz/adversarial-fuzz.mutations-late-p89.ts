import { encodeMidgardFieldPreimage } from "@al-ft/midgard-core/codec";

import {
  createLateScenarioBuilders,
  EMPTY_FIELD_PREIMAGE,
  feeFor,
  makeBalancedOutput,
  makeNativeScriptWitness,
  makePlutusV3SpendTx,
  makeRedeemerItem,
  makeSyntheticOutRef,
  makeValidNativeSpendTx,
  makeValidPubkeySpendTx,
  NON_CANONICAL_REDEEMER_DATA,
  plutusV3IntegrityHash,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.mutations-late-helpers.js";
import type {
  AdversarialScenario,
  CanonicalLedgerEntry,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export const LATE_P89_FAMILIES: readonly SinglePartyFaultCategory[] =
  Object.freeze([
    "receivePurposeLanguage",
    "unusedScriptWitness",
    "missingScriptSource",
    "redeemerCanonicity",
    "missingRedeemer",
    "unusedRedeemer",
    "executionNativeScriptInvalid",
    "scriptIntegrityHashMissing",
    "scriptIntegrityHashMismatch",
  ]);

const corruptNonZeroHash32 = (hash: Buffer): Buffer => {
  const mutated = Buffer.from(hash);
  mutated[0] = mutated[0]! ^ 0xff;
  if (mutated.every((byte) => byte === 0)) mutated[1] = 0x01;
  return mutated;
};

export const buildLatePhaseP89Scenarios = (
  baseSeed: number,
): readonly AdversarialScenario[] => {
  const { acceptedL2, forcedRejection } = createLateScenarioBuilders(
    baseSeed,
    800,
  );
  return [
    // 9. receivePurposeLanguage (Dir A + Dir B)
    acceptedL2(
      "receivePurposeLanguage",
      "plutus-v3-receive",
      "receivePurposeLanguage Dir A: protected PlutusV3 output with Receive redeemer",
      (_rng, world) => {
        const entry = world.pubkeyEntries[0]!;
        const fee = feeFor(world);
        const redeemerPreimage = encodeMidgardFieldPreimage([
          makeRedeemerItem("Receive", 0n),
        ]);
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [
              makeBalancedOutput(
                entry,
                Buffer.concat([Buffer.from([0x78]), world.plutusV3Hash]),
                fee,
              ),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
            scriptWitnesses: [world.plutusV3Witness],
            redeemerTxWitsPreimageCbor: redeemerPreimage,
            scriptLanguages: ["PlutusV3"],
            scriptDataHashOverride: plutusV3IntegrityHash(redeemerPreimage),
          }),
          mutationSummary:
            "protected PlutusV3 receive output with Receive(0) redeemer",
        };
      },
    ),
    forcedRejection(
      "receivePurposeLanguage",
      "wrongful-rejection",
      "receivePurposeLanguage Dir B: valid forced tx rejected as ReceivePurposePlutusV3Forbidden",
      {
        ReceivePurposePlutusV3Forbidden: {
          purpose_kind: 3n,
          purpose_index: 0n,
        },
      },
      "valid forced tx rejected as ReceivePurposePlutusV3Forbidden(3, 0)",
    ),

    // 10. unusedScriptWitness (Dir A + Dir B)
    acceptedL2(
      "unusedScriptWitness",
      "extra-native-witness",
      "unusedScriptWitness Dir A: satisfied unreferenced native witness in field 6",
      (_rng, world) => ({
        ...makeValidPubkeySpendTx(world, {
          scriptWitnesses: [world.nativeScriptWitness],
        }),
        mutationSummary:
          "attached satisfied NativeCardano script witness unused by any purpose",
      }),
    ),
    forcedRejection(
      "unusedScriptWitness",
      "wrongful-rejection",
      "unusedScriptWitness Dir B: used native script witness rejected as UnusedScriptWitness",
      { UnusedScriptWitness: { script_index: 0n } },
      "valid forced native-spend tx rejected as UnusedScriptWitness(0)",
      (_rng, world) => makeValidNativeSpendTx(world),
    ),

    // 11. missingScriptSource (Dir A + Dir B)
    acceptedL2(
      "missingScriptSource",
      "omitted-plutus-source",
      "missingScriptSource Dir A: spend PlutusV3 UTxO without witness or ref script",
      (_rng, world) => {
        const entry = world.plutusV3Entry;
        const fee = feeFor(world);
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [
              makeBalancedOutput(entry, world.primaryKey.addressBytes, fee),
            ],
            fee,
          }),
          mutationSummary:
            "spent PlutusV3 script UTxO with no field-6 witness or reference script",
        };
      },
    ),
    forcedRejection(
      "missingScriptSource",
      "wrongful-rejection",
      "missingScriptSource Dir B: native spend with witness rejected as ScriptSourceMissing",
      { ScriptSourceMissing: { purpose_kind: 0n, purpose_index: 0n } },
      "valid forced native-spend tx with witness rejected as ScriptSourceMissing(0, 0)",
      (_rng, world) => makeValidNativeSpendTx(world),
    ),

    // 12. redeemerCanonicity (Dir A + Dir B RedeemerMalformed + Dir B 0-redeemer PlutusExecutionFailed)
    acceptedL2(
      "redeemerCanonicity",
      "non-canonical-data",
      "redeemerCanonicity Dir A: Spend redeemer carrying non-canonical Plutus Data CBOR (1800)",
      (_rng, world) => {
        const redeemerPreimage = encodeMidgardFieldPreimage([
          makeRedeemerItem("Spend", 0n, NON_CANONICAL_REDEEMER_DATA),
        ]);
        return {
          ...makePlutusV3SpendTx(world, {
            redeemerTxWitsPreimageCbor: redeemerPreimage,
            scriptDataHashOverride: plutusV3IntegrityHash(redeemerPreimage),
          }),
          mutationSummary:
            "Spend(0) redeemer carries non-minimal CBOR integer 0x1800",
        };
      },
    ),
    forcedRejection(
      "redeemerCanonicity",
      "wrongful-rejection-malformed",
      "redeemerCanonicity Dir B: 0-redeemer forced tx rejected as RedeemerMalformed(0)",
      { RedeemerMalformed: { redeemer_index: 0n } },
      "valid 0-redeemer forced tx rejected as RedeemerMalformed(0)",
    ),
    forcedRejection(
      "redeemerCanonicity",
      "zero-redeemer-plutus-failed",
      "redeemerCanonicity Dir B: 0-redeemer forced tx rejected as PlutusExecutionFailed(0, 0)",
      { PlutusExecutionFailed: { purpose_kind: 0n, purpose_index: 0n } },
      "valid 0-redeemer forced tx rejected as PlutusExecutionFailed(0, 0)",
    ),

    // 13. missingRedeemer (Dir A + Dir B)
    acceptedL2(
      "missingRedeemer",
      "omitted-spend-redeemer",
      "missingRedeemer Dir A: PlutusV3 spend with witness + integrity hash but omitted Spend redeemer",
      (_rng, world) => ({
        ...makePlutusV3SpendTx(world, {
          redeemerTxWitsPreimageCbor: EMPTY_FIELD_PREIMAGE,
          scriptDataHashOverride: plutusV3IntegrityHash(EMPTY_FIELD_PREIMAGE),
        }),
        mutationSummary:
          "PlutusV3 spend with witness and non-zero integrity hash but empty redeemers",
      }),
    ),
    forcedRejection(
      "missingRedeemer",
      "wrongful-rejection",
      "missingRedeemer Dir B: valid native-script spend rejected as RedeemerMissing(0, 0)",
      { RedeemerMissing: { purpose_kind: 0n, purpose_index: 0n } },
      "valid forced native-spend tx (no redeemer required) rejected as RedeemerMissing(0, 0)",
      (_rng, world) => makeValidNativeSpendTx(world),
    ),

    // 14. unusedRedeemer (Dir A + Dir B)
    acceptedL2(
      "unusedRedeemer",
      "extra-spend-redeemer",
      "unusedRedeemer Dir A: extra Spend(1) redeemer when only input 0 exists",
      (_rng, world) => {
        const redeemerPreimage = encodeMidgardFieldPreimage([
          makeRedeemerItem("Spend", 0n),
          makeRedeemerItem("Spend", 1n),
        ]);
        return {
          ...makePlutusV3SpendTx(world, {
            redeemerTxWitsPreimageCbor: redeemerPreimage,
            scriptDataHashOverride: plutusV3IntegrityHash(redeemerPreimage),
          }),
          mutationSummary:
            "extra unused Spend(1) redeemer alongside valid Spend(0) redeemer",
        };
      },
    ),
    forcedRejection(
      "unusedRedeemer",
      "wrongful-rejection",
      "unusedRedeemer Dir B: 0-redeemer forced tx rejected as UnusedRedeemer(0)",
      { UnusedRedeemer: { redeemer_index: 0n } },
      "valid 0-redeemer forced tx rejected as UnusedRedeemer(0)",
    ),

    // 15. executionNativeScriptInvalid (Dir A via ref script + Dir B)
    acceptedL2(
      "executionNativeScriptInvalid",
      "unsatisfied-ref-native-spend",
      "executionNativeScriptInvalid Dir A: spend native UTxO via unsatisfied ref script",
      (rng, baseWorld) => {
        const unsatNative = makeNativeScriptWitness({
          type: "sig",
          keyHash: baseWorld.secondaryKey.keyHash,
        });
        const refEntry: CanonicalLedgerEntry = {
          outRef: makeSyntheticOutRef(rng, 0),
          output: makeMultiAssetOutputCbor({
            addressBytes: baseWorld.primaryKey.addressBytes,
            lovelace: 5_000_000n,
            referenceScriptCbor: unsatNative.witnessCbor,
          }),
        };
        const lockedEntry: CanonicalLedgerEntry = {
          outRef: makeSyntheticOutRef(rng, 1),
          output: makeMultiAssetOutputCbor({
            addressBytes: Buffer.concat([
              Buffer.from([0x70]),
              unsatNative.hashBytes,
            ]),
            lovelace: 5_000_000n,
          }),
        };
        const world = withExtraPredecessorEntries(baseWorld, [
          refEntry,
          lockedEntry,
        ]);
        const fee = feeFor(world);
        return {
          world,
          ...makeSignedNativeTx({
            spendInputs: [lockedEntry.outRef],
            referenceInputs: [refEntry.outRef],
            outputs: [
              makeBalancedOutput(
                lockedEntry,
                world.primaryKey.addressBytes,
                fee,
              ),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary:
            "native script spend resolved from ref input (empty field 6) evaluates false without secondaryKey sig",
        };
      },
    ),
    forcedRejection(
      "executionNativeScriptInvalid",
      "wrongful-rejection",
      "executionNativeScriptInvalid Dir B: satisfied native spend rejected as ExecutionNativeScriptFalse",
      { ExecutionNativeScriptFalse: { purpose_kind: 0n, purpose_index: 0n } },
      "satisfied forced native-spend tx rejected as ExecutionNativeScriptFalse(0, 0)",
      (_rng, world) => makeValidNativeSpendTx(world),
    ),

    // 16. scriptIntegrityHashMissing (Dir A + Dir B)
    acceptedL2(
      "scriptIntegrityHashMissing",
      "zero-hash-with-plutus",
      "scriptIntegrityHashMissing Dir A: PlutusV3 spend with redeemer and absent script_integrity_hash",
      (_rng, world) => ({
        ...makePlutusV3SpendTx(world, { scriptDataHashOverride: null }),
        mutationSummary:
          "PlutusV3 spend with redeemer omits script_integrity_hash (all-zero)",
      }),
    ),
    forcedRejection(
      "scriptIntegrityHashMissing",
      "wrongful-rejection",
      "scriptIntegrityHashMissing Dir B: script-free forced tx rejected as ScriptIntegrityHashMissing",
      "ScriptIntegrityHashMissing",
      "valid script-free forced tx rejected as ScriptIntegrityHashMissing",
    ),

    // 17. scriptIntegrityHashMismatch (Dir A + Dir B)
    acceptedL2(
      "scriptIntegrityHashMismatch",
      "corrupted-hash",
      "scriptIntegrityHashMismatch Dir A: PlutusV3 spend with corrupted non-zero script_integrity_hash",
      (_rng, world) => {
        const redeemerPreimage = encodeMidgardFieldPreimage([
          makeRedeemerItem("Spend", 0n),
        ]);
        return {
          ...makePlutusV3SpendTx(world, {
            redeemerTxWitsPreimageCbor: redeemerPreimage,
            scriptDataHashOverride: corruptNonZeroHash32(
              plutusV3IntegrityHash(redeemerPreimage),
            ),
          }),
          mutationSummary:
            "PlutusV3 spend commits corrupted non-zero 32-byte script_integrity_hash",
        };
      },
    ),
    forcedRejection(
      "scriptIntegrityHashMismatch",
      "wrongful-rejection",
      "scriptIntegrityHashMismatch Dir B: script-free forced tx rejected as ScriptIntegrityHashMismatch",
      "ScriptIntegrityHashMismatch",
      "valid script-free forced tx (matching empty hash) rejected as ScriptIntegrityHashMismatch",
    ),
  ];
};
