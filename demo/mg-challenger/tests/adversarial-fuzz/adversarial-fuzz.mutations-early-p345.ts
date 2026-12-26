import {
  encodeMidgardFieldPreimage,
  encodeMidgardVersionedScript,
  MIDGARD_NATIVE_NETWORK_ID_NONE,
} from "@al-ft/midgard-core/codec";

import { createEarlyScenarioFactory } from "./adversarial-fuzz.mutations-early-helpers.js";
import {
  buildDaalInputCrossingTx,
  makeDistinctSortedHashes28,
  makeLovelaceOutput,
} from "./adversarial-fuzz.mutations-early-tx.js";
import {
  entryValue,
  feeFor,
  makeBalancedOutput,
  makeValidPubkeySpendTx,
} from "./adversarial-fuzz.tx-helpers.js";
import type {
  AdversarialScenario,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  makeEnterpriseAddressBytes,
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
  const { acceptedL2 } = createEarlyScenarioFactory(baseSeed, 0x2200);

  return [
    // 13. transactionOutputNonCanonical (Dir A; Dir B covered by dir-b-all)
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

    // 14. networkId (Dir A; Dir B covered by dir-b-all)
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

    // 15. minAda (Dir A; Dir B covered by dir-b-all)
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

    // 16. minFee (Dir A; Dir B covered by dir-b-all)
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

    // 17. mintItemNonCanonical (Dir A; Dir B covered by dir-b-all)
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

    // 18. mintDeclaredAssetLimit (Dir A; Dir B covered by dir-b-all)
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

    // 19. distinctAssetAccumulationLimit (Dir A O(1) 11-input balanced; Dir B covered by dir-b-all)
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

    // 20. valueNotPreserved (Dir A; Dir B covered by dir-b-all)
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

    // 21. witnessScriptDecoding (Dir A; Dir B covered by dir-b-all)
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

    // 22. outputReferenceScriptDecoding (Dir A; Dir B covered by dir-b-all)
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

    // 23. observersForbiddenOnUntaggedNetwork (Dir A; Dir B covered by dir-b-all)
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

    // 24. observerOrderInvalid (Dir A; Dir B covered by dir-b-all)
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
  ];
};
