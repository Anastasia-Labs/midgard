import { protectMidgardAddress } from "@al-ft/midgard-core/codec";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";

import { makeExtendedRng } from "./adversarial-fuzz.config.js";
import {
  buildDaalInputCrossingTx,
  makeEnterpriseAddressBytes,
} from "./adversarial-fuzz.mutations-early-tx.js";
import {
  buildDeepMpfLateFaultBlock,
  DEEP_MPF_LATE_FAULT_FAMILIES,
} from "./adversarial-fuzz.scale.deep-mpf.js";
import {
  buildChunkedDepositTransitionBlocks,
  buildChunkedL2TransitionBlocks,
  buildHighInputDoubleSpendBlocks,
  buildHighWitnessFaultBlocks,
  buildLargeMintDeclaredLimitBlocks,
  type ScaleBuilder,
} from "./adversarial-fuzz.scale.fanout.js";
import {
  buildHighAssetTxBlocks,
  buildLargeNativeScriptBlocks,
  buildTierTxBlocks,
  corruptAddressWitnessAt,
  makeHighAssetMap,
  mutateNthAssetQuantity,
  SCALE_MIN_FEE_B,
} from "./adversarial-fuzz.scale.helpers.js";
import type {
  AdversarialScenario,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  createFuzzWorld,
} from "./adversarial-fuzz.world-builder.js";

export { corruptAddressWitnessAt };

const createScaleFactory = (baseSeed: number) => {
  let cursor = 0x5c00;
  const nextSeed = (): number => {
    cursor += 1;
    return ((baseSeed >>> 0) ^ Math.imul(cursor, 0x9e3779b1)) >>> 0;
  };
  const sc = (
    id: string,
    scaleTag: string,
    expectedCategories: readonly SinglePartyFaultCategory[],
    label: string,
    build: ScaleBuilder,
    seedOverride?: number,
  ): AdversarialScenario => {
    const seed = seedOverride ?? nextSeed();
    return {
      id,
      label,
      seed,
      family: "scale",
      direction: "scale",
      scaleTag,
      expectedCategories,
      mode: "watcher_e2e",
      build: async (ctx) => await build(ctx, makeExtendedRng(seed)),
    };
  };
  return { nextSeed, sc };
};

export const buildAdversarialScaleScenarios = (
  seed: number,
): readonly AdversarialScenario[] => {
  const { nextSeed, sc } = createScaleFactory(seed);
  const deepSeed = nextSeed();
  const deepPreview = makeExtendedRng(deepSeed);
  const deepFault = deepPreview.pick(DEEP_MPF_LATE_FAULT_FAMILIES);
  const deepExtraCount = 44 + deepPreview.int(17);

  return Object.freeze([
    sc(
      "scale:tier3:minFee:A",
      "tier3-22kb",
      ["minFee"],
      "Scale Tier-3 (~22 KB): minFee Dir A",
      async (ctx, rng) =>
        await buildTierTxBlocks({
          ctx,
          rng,
          tier: "Certified",
          targetFieldBytes: 20_000 + rng.int(4_000),
          feeOverride: rng.bigintBetween(0n, 120_000n),
          summaryLabel: "minFee Dir A",
        }),
    ),
    sc(
      "scale:tier3:minFee:B",
      "tier3-22kb",
      ["minFee"],
      "Scale Tier-3 (~22 KB): minFee Dir B",
      async (ctx, rng) =>
        await buildTierTxBlocks({
          ctx,
          rng,
          tier: "Certified",
          targetFieldBytes: 20_000 + rng.int(4_000),
          forcedReason: "FeeBelowMinimum",
          summaryLabel: "forced minFee Dir B",
        }),
    ),
    sc(
      "scale:tier3:networkId:A",
      "tier3-20kb",
      ["networkId"],
      "Scale Tier-3 (~20 KB): networkId Dir A",
      async (ctx, rng) =>
        await buildTierTxBlocks({
          ctx,
          rng,
          tier: "Certified",
          targetFieldBytes: 18_500 + rng.int(3_500),
          addressFor: (w, i) =>
            i === 1
              ? makeEnterpriseAddressBytes(1, w.secondaryKey.keyHash)
              : w.primaryKey.addressBytes,
          summaryLabel: "networkId Dir A",
        }),
    ),
    sc(
      "scale:tier3:networkId:B",
      "tier3-20kb",
      ["networkId"],
      "Scale Tier-3 (~20 KB): networkId Dir B",
      async (ctx, rng) =>
        await buildTierTxBlocks({
          ctx,
          rng,
          tier: "Certified",
          targetFieldBytes: 18_500 + rng.int(3_500),
          networkId: 0n,
          forcedReason: "NetworkIdMismatch",
          summaryLabel: "forced networkId Dir B",
        }),
    ),
    sc(
      "scale:tier3:protectedOutput:B",
      "tier3-20kb-multi-asset",
      ["protectedOutputSignerMissing"],
      "Scale Tier-3 multi-asset: protectedOutputSignerMissing Dir B",
      async (ctx, rng) =>
        await buildTierTxBlocks({
          ctx,
          rng,
          tier: "Certified",
          targetFieldBytes: 19_500 + rng.int(2_500),
          addressFor: (w, i) =>
            i === 1
              ? protectMidgardAddress(w.primaryKey.addressBytes)
              : w.primaryKey.addressBytes,
          assetsAtLast: makeHighAssetMap(rng, 3, 5),
          forcedReason: { ProtectedOutputSignerMissing: { output_index: 1n } },
          summaryLabel: "forced protected multi-asset output 1",
        }),
    ),
    sc(
      "scale:tier2:minAda:A",
      "tier2-14.8kb",
      ["minAda"],
      "Scale Tier-2 (~14.8 KB): minAda Dir A at last index",
      async (ctx, rng) =>
        await buildTierTxBlocks({
          ctx,
          rng,
          tier: "RawUtxo",
          targetFieldBytes: 14_750 + rng.int(250),
          trailingOutput: (w) =>
            makeOutput(
              rng.bigintBetween(50_000n, 200_000n),
              w.secondaryKey.addressBytes,
            ),
          summaryLabel: "minAda Dir A last output",
        }),
    ),
    sc(
      "scale:tier2:valueNotPreserved:A",
      "tier2-14.8kb",
      ["valueNotPreserved"],
      "Scale Tier-2 (~14.8 KB): valueNotPreserved Dir A",
      async (ctx, rng) =>
        await buildTierTxBlocks({
          ctx,
          rng,
          tier: "RawUtxo",
          targetFieldBytes: 14_750 + rng.int(250),
          inputDelta: rng.bigintBetween(1n, 50_000n),
          summaryLabel: "valueNotPreserved Dir A",
        }),
    ),
    sc(
      "scale:chunked:transitionTrace-12kb",
      "12kb-chunked-proof",
      ["transitionTrace"],
      "Scale Chunked Proof (>11 KB): transitionTrace L2",
      buildChunkedL2TransitionBlocks,
    ),
    sc(
      "scale:chunked:transitionTrace-deposit",
      "deposit-datum-chunked",
      ["transitionTrace"],
      "Scale Deposit Datum + Deep MPF: transitionTrace",
      buildChunkedDepositTransitionBlocks,
    ),
    sc(
      "scale:100-assets:protectedOutput:A",
      "100-assets",
      ["protectedOutputSignerMissing"],
      "Scale 100-asset: protectedOutputSignerMissing Dir A",
      async (ctx, rng) =>
        await buildHighAssetTxBlocks({
          ctx,
          rng,
          addressFor: (w) => protectMidgardAddress(w.secondaryKey.addressBytes),
          mutationSummary: "100-asset unsigned protected output",
        }),
    ),
    sc(
      "scale:100-assets:protectedOutput:B",
      "100-assets",
      ["protectedOutputSignerMissing"],
      "Scale 100-asset: protectedOutputSignerMissing Dir B",
      async (ctx, rng) =>
        await buildHighAssetTxBlocks({
          ctx,
          rng,
          addressFor: (w) => protectMidgardAddress(w.primaryKey.addressBytes),
          forcedReason: { ProtectedOutputSignerMissing: { output_index: 0n } },
          mutationSummary: "100-asset signed protected output Dir B",
        }),
    ),
    sc(
      "scale:100-assets:networkId:B",
      "100-assets",
      ["networkId"],
      "Scale 100-asset: networkId Dir B",
      async (ctx, rng) =>
        await buildHighAssetTxBlocks({
          ctx,
          rng,
          addressFor: (w) => w.primaryKey.addressBytes,
          networkId: 0n,
          forcedReason: "NetworkIdMismatch",
          mutationSummary: "100-asset valid testnet forced tx Dir B",
        }),
    ),
    sc(
      "scale:100-assets:valueNotPreserved:A",
      "100-assets",
      ["valueNotPreserved"],
      "Scale 100-asset: valueNotPreserved Dir A (asset 80)",
      async (ctx, rng) =>
        await buildHighAssetTxBlocks({
          ctx,
          rng,
          addressFor: (w) => w.primaryKey.addressBytes,
          mutateOutputAssets: (a) => mutateNthAssetQuantity(a, 79, 1n),
          mutationSummary: "100-asset valueNotPreserved off-by-1 at asset 80",
        }),
    ),
    sc(
      "scale:daal:crossing:A",
      "16896-assets-daal",
      ["distinctAssetAccumulationLimit"],
      "Scale DAAL: 16,896 assets cross 16,384 limit",
      async (ctx, rng) => {
        const built = buildDaalInputCrossingTx(
          rng,
          createFuzzWorld(rng, { minFeeB: SCALE_MIN_FEE_B }),
        );
        return await assembleAdversarialBlocks({
          ctx,
          world: built.world,
          events: [{ kind: "l2", txId: built.txId, txCbor: built.txCbor }],
          mutationSummary: "11 balanced 1,536-asset inputs cross 16,384 limit",
        });
      },
    ),
    sc(
      "scale:mint-declared-limit:A",
      "large-policy-mint",
      ["mintDeclaredAssetLimit"],
      "Scale mintDeclaredAssetLimit: multi-policy mint",
      buildLargeMintDeclaredLimitBlocks,
    ),
    sc(
      "scale:30-witnesses:missingSig:A",
      "30-witnesses",
      ["missingSignature"],
      "Scale 30 witnesses: missingSignature Dir A",
      buildHighWitnessFaultBlocks("missing"),
    ),
    sc(
      "scale:30-witnesses:invalidSig:A",
      "30-witnesses",
      ["invalidSignature"],
      "Scale 30 witnesses: invalidSignature Dir A",
      buildHighWitnessFaultBlocks("invalid"),
    ),
    sc(
      "scale:20x2-inputs:doubleSpend",
      "20x2-inputs",
      ["doubleSpend"],
      "Scale 20x2 inputs: doubleSpend",
      buildHighInputDoubleSpendBlocks,
    ),
    sc(
      "scale:140-node-ns:nativeScriptInvalid:A",
      "140-node-ns",
      ["nativeScriptInvalid"],
      "Scale 140-node NS (>4,095 B): nativeScriptInvalid Dir A",
      async (ctx, rng) =>
        await buildLargeNativeScriptBlocks({
          ctx,
          rng,
          satisfied: false,
          useRefScript: false,
        }),
    ),
    sc(
      "scale:140-node-ns:nativeScriptInvalid:B",
      "140-node-ns",
      ["nativeScriptInvalid"],
      "Scale 140-node NS (>4,095 B): nativeScriptInvalid Dir B",
      async (ctx, rng) =>
        await buildLargeNativeScriptBlocks({
          ctx,
          rng,
          satisfied: true,
          useRefScript: false,
          forcedReason: { WitnessNativeScriptFalse: { script_index: 0n } },
        }),
    ),
    sc(
      "scale:140-node-ns:executionNativeScriptInvalid:A",
      "140-node-ns",
      ["executionNativeScriptInvalid"],
      "Scale 140-node ref NS (>4,095 B): executionNativeScriptInvalid Dir A",
      async (ctx, rng) =>
        await buildLargeNativeScriptBlocks({
          ctx,
          rng,
          satisfied: false,
          useRefScript: true,
        }),
    ),
    sc(
      "scale:140-node-ns:executionNativeScriptInvalid:B",
      "140-node-ns",
      ["executionNativeScriptInvalid"],
      "Scale 140-node ref NS (>4,095 B): executionNativeScriptInvalid Dir B",
      async (ctx, rng) =>
        await buildLargeNativeScriptBlocks({
          ctx,
          rng,
          satisfied: true,
          useRefScript: true,
          forcedReason: {
            ExecutionNativeScriptFalse: { purpose_kind: 0n, purpose_index: 0n },
          },
        }),
    ),
    sc(
      `scale:deep-mpf:${deepFault}`,
      "64-utxo-deep-mpf",
      [deepFault],
      `Scale Deep MPF (~60 UTxOs, 9 events): ${deepFault} at step 6`,
      async (ctx, rng) =>
        await buildDeepMpfLateFaultBlock({
          ctx,
          rng,
          faultFamily: deepFault,
          extraUtxoCount: deepExtraCount,
        }),
      deepSeed,
    ),
  ]);
};

export const generateRandomizedScaleScenario = (
  seed: number,
  index: number,
): AdversarialScenario => {
  const caseSeed = ((seed >>> 0) ^ Math.imul(index + 1, 0x9e3779b1)) >>> 0;
  const rng = makeExtendedRng(caseSeed);
  const chosen = rng.pick(buildAdversarialScaleScenarios(caseSeed));
  return { ...chosen, id: `scale-rand-${index.toString()}-${chosen.id}` };
};
