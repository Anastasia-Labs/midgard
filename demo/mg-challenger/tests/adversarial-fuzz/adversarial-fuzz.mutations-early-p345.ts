import {
  encodeMidgardFieldPreimage,
  MIDGARD_NATIVE_NETWORK_ID_NONE,
} from "@al-ft/midgard-core/codec";

import { createEarlyScenarioFactory } from "./adversarial-fuzz.mutations-early-helpers.js";
import {
  buildDaalInputCrossingTx,
  encodeMidgardVersionedScript,
  entryValue,
  feeFor,
  makeBalancedOutput,
  makeDistinctSortedHashes28,
  makeEnterpriseAddressBytes,
  makeLovelaceOutput,
  makeValidNativeMintTx,
  makeValidNativeSpendTx,
  makeValidPubkeySpendTx,
} from "./adversarial-fuzz.mutations-early-tx.js";
import type {
  AdversarialScenario,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export const EARLY_P345_FAMILIES: readonly SinglePartyFaultCategory[] =
  Object.freeze([
    "transactionOutputNonCanonical",
    "networkId",
    "minAda",
    "minFee",
    "mintItemNonCanonical",
    "mintDeclaredAssetLimit",
    "distinctAssetAccumulationLimit",
    "valueNotPreserved",
    "witnessScriptDecoding",
    "outputReferenceScriptDecoding",
    "observersForbiddenOnUntaggedNetwork",
    "observerOrderInvalid",
  ]);

const MALFORMED_WITNESS_SCRIPTS: readonly Buffer[] = [
  Buffer.from("8201410a", "hex"),
  Buffer.from("820040", "hex"),
];

export const buildEarlyPhaseP345Scenarios = (
  baseSeed: number,
): readonly AdversarialScenario[] => {
  const {
    acceptedL2,
    forcedRejection,
    forcedRejectionMultiAsset,
    forcedRejectionPubkey,
  } = createEarlyScenarioFactory(baseSeed, 0x2200);

  return [
    // 13. transactionOutputNonCanonical (Dir A + Dir B)
    acceptedL2(
      "transactionOutputNonCanonical",
      "overlong-output-map-header",
      "transactionOutputNonCanonical Dir A: output 0 uses non-minimal 2-byte CBOR map header (0xb8 0x02)",
      (_rng, world) => {
        const entry = world.pubkeyEntries[0]!;
        const fee = feeFor(world);
        const canonicalOut = makeBalancedOutput(
          entry,
          world.primaryKey.addressBytes,
          fee,
        );
        if (canonicalOut[0] !== 0xa2) {
          throw new Error("Expected 2-entry canonical output map header 0xa2");
        }
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [
              Buffer.concat([
                Buffer.from([0xb8, 0x02]),
                canonicalOut.subarray(1),
              ]),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary:
            "output 0 replaces minimal map header 0xa2 with non-minimal 0xb8 0x02",
        };
      },
    ),
    forcedRejectionPubkey(
      "transactionOutputNonCanonical",
      "canonical-forced-output",
      "transactionOutputNonCanonical Dir B: valid forced tx rejected as OutputNonCanonical(0)",
      { OutputNonCanonical: { output_index: 0n } },
      "valid forced tx with canonical output 0 rejected as OutputNonCanonical(0)",
    ),

    // 14. networkId (Dir A + Dir B with multi-asset output)
    acceptedL2(
      "networkId",
      "wrong-output-or-body-network-id",
      "networkId Dir A: output address or body scalar carries network id 1 while header expects 0",
      (rng, world) => {
        const entry = world.pubkeyEntries[0]!;
        const fee = feeFor(world);
        const mutateBodyScalar = rng.int(2) === 0;
        const outputAddress = mutateBodyScalar
          ? world.primaryKey.addressBytes
          : makeEnterpriseAddressBytes(1, world.primaryKey.keyHash);
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [makeBalancedOutput(entry, outputAddress, fee)],
            fee,
            signers: [world.primaryKey.privateKey],
            ...(mutateBodyScalar ? { networkId: 1n } : {}),
          }),
          expectedNetworkIdOverride: 0n,
          mutationSummary: mutateBodyScalar
            ? "accepted L2 tx sets body.networkId=1 while header expects expectedNetworkId=0"
            : "accepted L2 tx output 0 address uses mainnet network tag 1 (0x61) while header expects 0",
        };
      },
    ),
    forcedRejectionMultiAsset(
      "networkId",
      "multi-asset-forced-tx",
      "networkId Dir B: valid multi-asset forced tx with matching networkId rejected as NetworkIdMismatch",
      "NetworkIdMismatch",
      "valid multi-asset forced tx with body.networkId=0 and testnet output address rejected as NetworkIdMismatch",
      { networkId: 0n },
    ),

    // 15. minAda (Dir A + Dir B)
    acceptedL2(
      "minAda",
      "output-below-min-ada",
      "minAda Dir A: value-balanced tx has output 0 below min-ADA floor",
      (rng, world) => {
        const entry = world.pubkeyEntries[0]!;
        const fee = feeFor(world);
        const dustLovelace = rng.bigintBetween(50_000n, 250_000n);
        const changeLovelace = entryValue(entry).lovelace - fee - dustLovelace;
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [
              makeLovelaceOutput(world, dustLovelace),
              makeLovelaceOutput(world, changeLovelace),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary: `value-balanced tx sets output 0 lovelace=${dustLovelace.toString()} below min-ADA floor`,
        };
      },
    ),
    forcedRejectionPubkey(
      "minAda",
      "adequate-forced-output",
      "minAda Dir B: valid forced tx meeting min-ADA rejected as OutputBelowMinAda(0)",
      { OutputBelowMinAda: { output_index: 0n } },
      "valid forced tx with output 0 >= 4 ADA rejected as OutputBelowMinAda(0)",
    ),

    // 16. minFee (Dir A + Dir B)
    acceptedL2(
      "minFee",
      "fee-below-minimum",
      "minFee Dir A: value-balanced tx pays fee below header minFeeB=200_000",
      (rng, world) => {
        const entry = world.pubkeyEntries[0]!;
        const lowFee = rng.bigintBetween(0n, 150_000n);
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [
              makeBalancedOutput(entry, world.primaryKey.addressBytes, lowFee),
            ],
            fee: lowFee,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary: `value-balanced tx pays fee=${lowFee.toString()} below header minFeeB=${world.minFeeB.toString()}`,
        };
      },
    ),
    forcedRejection(
      "minFee",
      "adequate-forced-fee",
      "minFee Dir B: valid forced tx paying adequate fee rejected as FeeBelowMinimum",
      (_rng, world) => ({
        builtTx: makeValidPubkeySpendTx(world, { fee: feeFor(world, 3_000n) }),
        reason: "FeeBelowMinimum",
        mutationSummary:
          "valid forced tx paying well above exact minimum fee rejected as FeeBelowMinimum",
      }),
    ),

    // 17. mintItemNonCanonical (Dir A + Dir B)
    acceptedL2(
      "mintItemNonCanonical",
      "non-canonical-mint-item",
      "mintItemNonCanonical Dir A: field 5 mint item has zero quantity or unsorted asset names",
      (rng, world) => {
        const useZeroQty = rng.int(2) === 0;
        const badMintItem = Buffer.concat([
          Buffer.from([0x82, 0x58, 0x1c]),
          rng.bytes(28),
          useZeroQty
            ? Buffer.from([0xa1, 0x40, 0x00])
            : Buffer.from([0xa2, 0x41, 0x02, 0x01, 0x41, 0x01, 0x01]),
        ]);
        return {
          ...makeValidPubkeySpendTx(world, {
            mintPreimageCbor: encodeMidgardFieldPreimage([badMintItem]),
          }),
          mutationSummary: useZeroQty
            ? "field 5 mint policy item encodes illegal zero asset quantity (0x00)"
            : "field 5 mint policy item encodes asset names in unsorted descending order",
        };
      },
    ),
    forcedRejection(
      "mintItemNonCanonical",
      "canonical-forced-mint",
      "mintItemNonCanonical Dir B: valid native-script mint forced tx rejected as MintItemMalformed(0)",
      (rng, world) => ({
        builtTx: makeValidNativeMintTx(world, rng),
        reason: { MintItemMalformed: { policy_index: 0n } },
        mutationSummary:
          "valid forced tx with canonical native-script mint policy 0 rejected as MintItemMalformed(0)",
      }),
    ),

    // 18. mintDeclaredAssetLimit (Dir A + Dir B)
    acceptedL2(
      "mintDeclaredAssetLimit",
      "declared-count-exceeds-16384",
      "mintDeclaredAssetLimit Dir A: field 5 mint policy declares 16,385 assets (> 16,384 limit)",
      (rng, world) => {
        const crossingItem = Buffer.concat([
          Buffer.from([0x82, 0x58, 0x1c]),
          rng.bytes(28),
          Buffer.from([0xb9, 0x40, 0x01, 0x40, 0x01]),
        ]);
        return {
          ...makeValidPubkeySpendTx(world, {
            mintPreimageCbor: encodeMidgardFieldPreimage([crossingItem]),
          }),
          mutationSummary:
            "field 5 mint policy item declares 16,385 assets (0xb94001 > 16,384 cap)",
        };
      },
    ),
    forcedRejection(
      "mintDeclaredAssetLimit",
      "singleton-forced-mint",
      "mintDeclaredAssetLimit Dir B: valid 1-asset native-script mint forced tx rejected as MintDeclaredAssetLimit(0)",
      (rng, world) => ({
        builtTx: makeValidNativeMintTx(world, rng),
        reason: { MintDeclaredAssetLimit: { policy_index: 0n } },
        mutationSummary:
          "valid forced tx minting 1 asset under policy 0 rejected as MintDeclaredAssetLimit(0)",
      }),
    ),

    // 19. distinctAssetAccumulationLimit (Dir A O(1) 11-input balanced + Dir B)
    acceptedL2(
      "distinctAssetAccumulationLimit",
      "eleven-inputs-cross-16384",
      "distinctAssetAccumulationLimit Dir A: 11 value-balanced multi-asset inputs accumulate 16,896 > 16,384 entries",
      (rng, baseWorld) => ({
        ...buildDaalInputCrossingTx(rng, baseWorld),
        mutationSummary:
          "value-balanced tx spends 11 canonical 1,536-asset inputs (16,896 > 16,384) into 1 merged output",
      }),
    ),
    forcedRejectionMultiAsset(
      "distinctAssetAccumulationLimit",
      "small-multi-asset-forced-tx",
      "distinctAssetAccumulationLimit Dir B: small multi-asset forced tx rejected as OutputAssetAccumulationLimit(0, 0)",
      { OutputAssetAccumulationLimit: { output_index: 0n, asset_index: 0n } },
      "valid small multi-asset forced tx rejected as OutputAssetAccumulationLimit(0, 0)",
    ),

    // 20. valueNotPreserved (Dir A + Dir B multi-asset)
    acceptedL2(
      "valueNotPreserved",
      "lovelace-imbalance",
      "valueNotPreserved Dir A: output lovelace differs from input lovelace minus fee",
      (rng, world) => {
        const entry = world.pubkeyEntries[0]!;
        const fee = feeFor(world);
        const balanced = entryValue(entry).lovelace - fee;
        const delta = rng.bigintBetween(1n, 500_000n);
        const inflate = rng.int(2) === 0;
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [
              makeLovelaceOutput(
                world,
                inflate ? balanced + delta : balanced - delta,
              ),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary: `output lovelace ${inflate ? "exceeds" : "falls short of"} input-fee by ${delta.toString()} lovelace`,
        };
      },
    ),
    forcedRejectionMultiAsset(
      "valueNotPreserved",
      "balanced-multi-asset-forced-tx",
      "valueNotPreserved Dir B: valid balanced multi-asset forced tx rejected as ValueNotPreserved",
      "ValueNotPreserved",
      "valid balanced multi-asset forced tx rejected as ValueNotPreserved",
    ),

    // 21. witnessScriptDecoding (Dir A + Dir B)
    acceptedL2(
      "witnessScriptDecoding",
      "malformed-witness-script",
      "witnessScriptDecoding Dir A: field 6 carries malformed witness script header or native payload",
      (rng, world) => {
        const badScript =
          MALFORMED_WITNESS_SCRIPTS[rng.int(MALFORMED_WITNESS_SCRIPTS.length)]!;
        return {
          ...makeValidPubkeySpendTx(world, { scriptWitnesses: [badScript] }),
          mutationSummary: `field 6 witness script 0 carries malformed bytes 0x${badScript.toString("hex")}`,
        };
      },
    ),
    forcedRejection(
      "witnessScriptDecoding",
      "valid-native-witness-forced-tx",
      "witnessScriptDecoding Dir B: valid native-script spend forced tx rejected as WitnessScriptHeaderMalformed(0)",
      (_rng, world) => ({
        builtTx: makeValidNativeSpendTx(world),
        reason: { WitnessScriptHeaderMalformed: { script_index: 0n } },
        mutationSummary:
          "valid forced tx with canonical native witness script 0 rejected as WitnessScriptHeaderMalformed(0)",
      }),
    ),

    // 22. outputReferenceScriptDecoding (Dir A + Dir B)
    acceptedL2(
      "outputReferenceScriptDecoding",
      "undecodable-plutus-ref-script",
      "outputReferenceScriptDecoding Dir A: output 0 carries undecodable PlutusV3 reference script",
      (rng, world) => {
        const entry = world.pubkeyEntries[0]!;
        const fee = feeFor(world);
        return {
          ...makeSignedNativeTx({
            spendInputs: [entry.outRef],
            outputs: [
              makeMultiAssetOutputCbor({
                addressBytes: world.primaryKey.addressBytes,
                lovelace: entryValue(entry).lovelace - fee,
                referenceScriptCbor: encodeMidgardVersionedScript({
                  language: "PlutusV3",
                  scriptBytes: Buffer.from([0x01 | (rng.int(127) << 1)]),
                }),
              }),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary:
            "canonical output 0 carries an undecodable PlutusV3 reference script payload",
        };
      },
    ),
    forcedRejectionPubkey(
      "outputReferenceScriptDecoding",
      "clean-forced-output",
      "outputReferenceScriptDecoding Dir B: valid forced tx with clean output 0 rejected as OutputReferenceScriptMalformed(0)",
      { OutputReferenceScriptMalformed: { output_index: 0n } },
      "valid forced tx with no reference script on output 0 rejected as OutputReferenceScriptMalformed(0)",
    ),

    // 23. observersForbiddenOnUntaggedNetwork (Dir A + Dir B)
    acceptedL2(
      "observersForbiddenOnUntaggedNetwork",
      "untagged-network-with-observer",
      "observersForbiddenOnUntaggedNetwork Dir A: untagged networkId=255 with observer and non-empty scriptIntegrityHash",
      (rng, world) => {
        const nonZeroHash = rng.bytes(32);
        nonZeroHash[0] = nonZeroHash[0]! | 0x01;
        return {
          ...makeValidPubkeySpendTx(world, {
            networkId: MIDGARD_NATIVE_NETWORK_ID_NONE,
            observerItems: [rng.bytes(28)],
            scriptDataHashOverride: nonZeroHash,
          }),
          mutationSummary:
            "accepted L2 tx has networkId=255 (untagged), 1 observer, and non-zero scriptIntegrityHash",
        };
      },
    ),
    forcedRejection(
      "observersForbiddenOnUntaggedNetwork",
      "tagged-network-forced-tx",
      "observersForbiddenOnUntaggedNetwork Dir B: valid forced tx on tagged networkId=0 rejected as ObserversForbiddenOnUntaggedNetwork",
      (_rng, world) => ({
        builtTx: makeValidPubkeySpendTx(world, { networkId: 0n }),
        reason: "ObserversForbiddenOnUntaggedNetwork",
        mutationSummary:
          "valid forced tx with tagged networkId=0 rejected as ObserversForbiddenOnUntaggedNetwork",
      }),
    ),

    // 24. observerOrderInvalid (Dir A + Dir B)
    acceptedL2(
      "observerOrderInvalid",
      "descending-or-duplicate-observers",
      "observerOrderInvalid Dir A: tagged network tx carries descending or duplicate observers",
      (rng, world) => {
        const [low, high] = makeDistinctSortedHashes28(rng);
        const duplicate = rng.int(2) === 0;
        return {
          ...makeValidPubkeySpendTx(world, {
            networkId: 0n,
            observerItems: duplicate ? [low, low] : [high, low],
            scriptDataHashOverride: null,
          }),
          mutationSummary: duplicate
            ? "tagged networkId=0 tx carries duplicate observer hashes in field 3"
            : "tagged networkId=0 tx carries descending observer hashes in field 3",
        };
      },
    ),
    forcedRejection(
      "observerOrderInvalid",
      "sorted-observers-forced-tx",
      "observerOrderInvalid Dir B: valid forced tx with strictly sorted observers rejected as ObserverOrderInvalid(1)",
      (rng, world) => {
        const [low, high] = makeDistinctSortedHashes28(rng);
        return {
          builtTx: makeValidPubkeySpendTx(world, {
            networkId: 0n,
            observerItems: [low, high],
          }),
          reason: { ObserverOrderInvalid: { observer_index: 1n } },
          mutationSummary:
            "valid forced tx with tagged networkId=0 and strictly ascending observers [low, high] rejected as ObserverOrderInvalid(1)",
        };
      },
    ),
  ];
};
