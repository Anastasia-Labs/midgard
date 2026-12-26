import {
  computeScriptIntegrityHashForLanguages,
  encodeMidgardFieldPreimage,
  midgardFieldCommitment,
} from "@al-ft/midgard-core/codec";

import { createLateScenarioBuilders } from "./adversarial-fuzz.mutations-early-helpers.js";
import {
  EMPTY_FIELD_PREIMAGE,
  feeFor,
  makeBalancedOutput,
  makeNativeScriptWitness,
  makePlutusV3SpendTx,
  makeRedeemerItem,
  makeSyntheticOutRef,
  makeValidPubkeySpendTx,
  NON_CANONICAL_REDEEMER_DATA,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.tx-helpers.js";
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
  const { acceptedL2 } = createLateScenarioBuilders(baseSeed, 800);
  return [
    // 9. receivePurposeLanguage (Dir A; Dir B covered by dir-b-all)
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
          }),
          mutationSummary:
            "protected PlutusV3 receive output with Receive(0) redeemer",
        };
      },
    ),

    // 10. unusedScriptWitness (Dir A; Dir B covered by dir-b-all)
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

    // 11. missingScriptSource (Dir A; Dir B covered by dir-b-all)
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

    // 12. redeemerCanonicity (Dir A; Dir B covered by dir-b-all)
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
          }),
          mutationSummary:
            "Spend(0) redeemer carries non-minimal CBOR integer 0x1800",
        };
      },
    ),

    // 13. missingRedeemer (Dir A; Dir B covered by dir-b-all)
    acceptedL2(
      "missingRedeemer",
      "omitted-spend-redeemer",
      "missingRedeemer Dir A: PlutusV3 spend with witness + integrity hash but omitted Spend redeemer",
      (_rng, world) => ({
        ...makePlutusV3SpendTx(world, {
          redeemerTxWitsPreimageCbor: EMPTY_FIELD_PREIMAGE,
        }),
        mutationSummary:
          "PlutusV3 spend with witness and non-zero integrity hash but empty redeemers",
      }),
    ),

    // 14. unusedRedeemer (Dir A; Dir B covered by dir-b-all)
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
          }),
          mutationSummary:
            "extra unused Spend(1) redeemer alongside valid Spend(0) redeemer",
        };
      },
    ),

    // 15. executionNativeScriptInvalid (Dir A via ref script; Dir B covered by dir-b-all)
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

    // 16. scriptIntegrityHashMissing (Dir A; Dir B covered by dir-b-all)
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

    // 17. scriptIntegrityHashMismatch (Dir A; Dir B covered by dir-b-all)
    acceptedL2(
      "scriptIntegrityHashMismatch",
      "corrupted-hash",
      "scriptIntegrityHashMismatch Dir A: PlutusV3 spend with corrupted non-zero script_integrity_hash",
      (_rng, world) => {
        const redeemerPreimage = encodeMidgardFieldPreimage([
          makeRedeemerItem("Spend", 0n),
        ]);
        const validHash = computeScriptIntegrityHashForLanguages(
          midgardFieldCommitment(redeemerPreimage),
          ["PlutusV3"],
        );
        return {
          ...makePlutusV3SpendTx(world, {
            redeemerTxWitsPreimageCbor: redeemerPreimage,
            scriptDataHashOverride: corruptNonZeroHash32(validHash),
          }),
          mutationSummary:
            "PlutusV3 spend commits corrupted non-zero 32-byte script_integrity_hash",
        };
      },
    ),
  ];
};
