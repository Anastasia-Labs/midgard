import {
  encodeMidgardFieldPreimageForField,
  protectMidgardAddress,
} from "@al-ft/midgard-core/codec";

import { createLateScenarioBuilders } from "./adversarial-fuzz.mutations-early-helpers.js";
import {
  corruptAddressWitnessAt,
  distinctHash28,
  entryValue,
  feeFor,
  makeBalancedOutput,
  makeMalformedNativeRefOutput,
  makeNativeScriptWitness,
  makeSyntheticOutRef,
  makeValidPubkeySpendTx,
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

export const LATE_P67_FAMILIES: readonly SinglePartyFaultCategory[] =
  Object.freeze([
    "invalidSignature",
    "missingSignature",
    "spendInputSignerMissing",
    "protectedOutputSignerMissing",
    "nativeScriptDecoding",
    "nativeScriptInvalid",
    "mintAuthorization",
    "executionSourceScriptDecoding",
  ]);

export const buildLatePhaseP67Scenarios = (
  baseSeed: number,
): readonly AdversarialScenario[] => {
  const { acceptedL2, forcedRejection } = createLateScenarioBuilders(
    baseSeed,
    600,
  );
  return [
    // 1. invalidSignature (Dir A; Dir B covered by dir-b-all)
    acceptedL2(
      "invalidSignature",
      "corrupt-ed25519",
      "invalidSignature Dir A: corrupt one byte of Ed25519 witness signature",
      (_rng, world) => ({
        ...corruptAddressWitnessAt(makeValidPubkeySpendTx(world).txCbor, 0),
        mutationSummary:
          "corrupted Ed25519 signature byte in address witness 0",
      }),
    ),

    // 2. missingSignature (Dir A uninvertible 28B hash; Dir B covered by dir-b-all)
    acceptedL2(
      "missingSignature",
      "uninvertible-hash",
      "missingSignature Dir A: random uninvertible 28-byte hash in required_signers",
      (rng, world) => {
        const missingHash = distinctHash28(rng, world.primaryKey.keyHash);
        const tx = makeValidPubkeySpendTx(world, {
          requiredSignerItems: [missingHash],
        });
        return {
          ...tx,
          mutationSummary: `uninvertible 28B required_signer ${missingHash.toString("hex")} with no witness`,
        };
      },
    ),

    // 3. spendInputSignerMissing (Dir A; Dir B covered by dir-b-all)
    acceptedL2(
      "spendInputSignerMissing",
      "wrong-signer",
      "spendInputSignerMissing Dir A: pubkey UTxO spent without owner signature",
      (_rng, world) => ({
        ...makeValidPubkeySpendTx(world, {
          signers: [world.secondaryKey.privateKey],
        }),
        mutationSummary: "pubkey spend signed only by non-owner secondaryKey",
      }),
    ),

    // 4. protectedOutputSignerMissing (Dir A; Dir B covered by dir-b-all)
    acceptedL2(
      "protectedOutputSignerMissing",
      "unsigned-protected-output",
      "protectedOutputSignerMissing Dir A: protected output missing owner signature",
      (_rng, world) => {
        const entry = world.pubkeyEntries[0]!;
        const fee = feeFor(world);
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [
              makeBalancedOutput(
                entry,
                protectMidgardAddress(world.secondaryKey.addressBytes),
                fee,
              ),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary:
            "protected output for secondaryKey without secondaryKey signature",
        };
      },
    ),

    // 5. nativeScriptDecoding (resolved input reference scripts: Dir A; Dir B covered by dir-b-all)
    acceptedL2(
      "nativeScriptDecoding",
      "malformed-resolved-ref",
      "nativeScriptDecoding Dir A: resolved ref input with malformed NativeCardano script_ref",
      (rng, baseWorld) => {
        const malformedRefEntry: CanonicalLedgerEntry = {
          outRef: makeSyntheticOutRef(rng),
          output: makeMalformedNativeRefOutput(
            baseWorld.primaryKey.addressBytes,
          ),
        };
        const world = withExtraPredecessorEntries(baseWorld, [
          malformedRefEntry,
        ]);
        return {
          world,
          ...makeValidPubkeySpendTx(world, {
            referenceInputs: [malformedRefEntry.outRef],
          }),
          mutationSummary:
            "accepted tx references UTxO with malformed NativeCardano script_ref (8200428109)",
        };
      },
    ),

    // 6. nativeScriptInvalid (Dir A 35-node AllOf >32-node scan; Dir B covered by dir-b-all)
    acceptedL2(
      "nativeScriptInvalid",
      "allof-35-nodes",
      "nativeScriptInvalid Dir A: 35-node AllOf native script witness missing final signer",
      (rng, world) => {
        const missingKeyHash = distinctHash28(rng, world.primaryKey.keyHash);
        const bigAllOf = makeNativeScriptWitness({
          type: "all",
          scripts: [
            ...Array.from({ length: 33 }, () => ({
              type: "sig" as const,
              keyHash: world.primaryKey.keyHash,
            })),
            { type: "sig", keyHash: missingKeyHash },
          ],
        });
        return {
          ...makeValidPubkeySpendTx(world, {
            fee: feeFor(world, 3_000n),
            scriptWitnesses: [bigAllOf.witnessCbor],
          }),
          mutationSummary:
            "35-node AllOf field-6 native script missing 34th signature (exercises >32-node scan)",
        };
      },
    ),

    // 7. mintAuthorization (Dir A script-absent + Dir A unsatisfied referenced native policy)
    acceptedL2(
      "mintAuthorization",
      "policy-absent",
      "mintAuthorization Dir A: balanced mint with no authorizing script source",
      (rng, world) => {
        const entry = world.pubkeyEntries[0]!;
        const fee = feeFor(world);
        const policyId = rng.bytes(28);
        const assetName = Buffer.from("fuzz", "ascii");
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [
              makeMultiAssetOutputCbor({
                addressBytes: world.primaryKey.addressBytes,
                lovelace: entryValue(entry).lovelace - fee,
                assets: new Map([
                  [
                    policyId.toString("hex"),
                    new Map([[assetName.toString("hex"), 1n]]),
                  ],
                ]),
              }),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
            mintPreimageCbor: encodeMidgardFieldPreimageForField({
              fieldIndex: 5,
              items: [{ policyId, assets: [{ assetName, quantity: 1n }] }],
            }),
          }),
          mutationSummary:
            "value-balanced mint under policy with no script witness or reference script",
        };
      },
    ),
    acceptedL2(
      "mintAuthorization",
      "native-policy-unsatisfied",
      "mintAuthorization Dir A: balanced mint under unsatisfied referenced native script",
      (rng, baseWorld) => {
        const unsatPolicy = makeNativeScriptWitness({
          type: "sig",
          keyHash: baseWorld.secondaryKey.keyHash,
        });
        const refEntry: CanonicalLedgerEntry = {
          outRef: makeSyntheticOutRef(rng),
          output: makeMultiAssetOutputCbor({
            addressBytes: baseWorld.primaryKey.addressBytes,
            lovelace: 5_000_000n,
            referenceScriptCbor: unsatPolicy.witnessCbor,
          }),
        };
        const world = withExtraPredecessorEntries(baseWorld, [refEntry]);
        const entry = world.pubkeyEntries[0]!;
        const fee = feeFor(world);
        const assetName = Buffer.from("tok", "ascii");
        return {
          world,
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            referenceInputs: [refEntry.outRef],
            outputs: [
              makeMultiAssetOutputCbor({
                addressBytes: world.primaryKey.addressBytes,
                lovelace: entryValue(entry).lovelace - fee,
                assets: new Map([
                  [
                    unsatPolicy.hashHex,
                    new Map([[assetName.toString("hex"), 1n]]),
                  ],
                ]),
              }),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
            mintPreimageCbor: encodeMidgardFieldPreimageForField({
              fieldIndex: 5,
              items: [
                {
                  policyId: unsatPolicy.hashBytes,
                  assets: [{ assetName, quantity: 1n }],
                },
              ],
            }),
          }),
          mutationSummary:
            "value-balanced mint under unsatisfied referenced native policy (missing secondaryKey sig)",
        };
      },
    ),

    // 8. executionSourceScriptDecoding (forced-only protocol family; all 3 arms also covered in dir-b-all)
    forcedRejection(
      "executionSourceScriptDecoding",
      "execution-malformed",
      "executionSourceScriptDecoding Dir B: valid forced tx rejected as ExecutionNativeScriptMalformed",
      {
        ExecutionNativeScriptMalformed: { purpose_kind: 0n, purpose_index: 0n },
      },
      "valid forced tx rejected as impossible ExecutionNativeScriptMalformed(0, 0)",
    ),
  ];
};
