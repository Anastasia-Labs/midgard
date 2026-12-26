import { protectMidgardAddress } from "@al-ft/midgard-core/codec";
import type { MidgardRejectionReasonV1ArmName } from "@al-ft/midgard-core/validation-trace";

import {
  type ExtendedRng,
  makeExtendedRng,
} from "./adversarial-fuzz.config.js";
import {
  buildCrossFieldNonCanonicalBait,
  buildSamePhaseWrongCoord,
  buildWrongPhaseMasking,
} from "./adversarial-fuzz.dir-b-all.attacks.js";
import { expectedDirBOwnerForArm } from "./adversarial-fuzz.dir-b-all.owners.js";
import {
  ALL_49_REJECTION_REASON_ARMS,
  assertAll49RejectionReasonArmsCovered,
  makeRejectionReasonByArm,
  randomCoordsForMode,
  REJECTION_COORDINATE_MODES,
} from "./adversarial-fuzz.dir-b-all.reasons.js";
import { EARLY_DEFAULT_MIN_FEE_B } from "./adversarial-fuzz.mutations-early-helpers.js";
import {
  makeBalancedMultiAssetSpendTx,
  makeDistinctSortedHashes28,
  makeValidNativeMintTx,
} from "./adversarial-fuzz.mutations-early-tx.js";
import {
  buildForcedRejectionBlocks,
  feeFor,
  makeBalancedOutput,
  makeSyntheticOutRef,
  makeValidNativeSpendTx,
  makeValidPubkeySpendTx,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.tx-helpers.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  AdversarialScenario,
  CanonicalLedgerEntry,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  createFuzzWorld,
  type FuzzWorld,
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export { assertAll49RejectionReasonArmsCovered };

type BuiltForcedTx = Readonly<{
  readonly world: FuzzWorld;
  readonly builtTx: Readonly<{
    readonly txId: Buffer;
    readonly forcedCbor: Buffer;
  }>;
}>;

const NATIVE_SPEND_ARMS: ReadonlySet<MidgardRejectionReasonV1ArmName> = new Set(
  [
    "WitnessScriptHeaderMalformed",
    "WitnessNativeScriptMalformed",
    "WitnessNativeScriptNodeLimit",
    "WitnessNativeScriptDepthLimit",
    "WitnessNativeScriptFalse",
    "ScriptSourceMissing",
    "RedeemerMissing",
    "UnusedScriptWitness",
    "ExecutionNativeScriptFalse",
    "PlutusScriptUndecodable",
  ],
);
const NATIVE_MINT_ARMS: ReadonlySet<MidgardRejectionReasonV1ArmName> = new Set([
  "MintDeclaredAssetLimit",
  "MintAssetAccumulationLimit",
  "MintItemMalformed",
]);
const MULTI_ASSET_ARMS: ReadonlySet<MidgardRejectionReasonV1ArmName> = new Set([
  "InputAssetAccumulationLimit",
  "OutputAssetAccumulationLimit",
  "ValueNotPreserved",
  "NetworkIdMismatch",
]);
const REF_INPUT_ARMS: ReadonlySet<MidgardRejectionReasonV1ArmName> = new Set([
  "DuplicateInput",
  "InputNotFound",
  "InputSpentOutputNonCanonical",
  "ResolvedReferenceScriptMalformed",
  "ResolvedReferenceScriptNodeLimit",
  "ResolvedReferenceScriptDepthLimit",
]);

const buildValidForcedTxForArm = (
  arm: MidgardRejectionReasonV1ArmName,
  rng: ExtendedRng,
  baseWorld: FuzzWorld,
): BuiltForcedTx => {
  if (NATIVE_SPEND_ARMS.has(arm)) {
    return {
      world: baseWorld,
      builtTx: makeValidNativeSpendTx(baseWorld, { networkId: 0n }),
    };
  }
  if (NATIVE_MINT_ARMS.has(arm)) {
    return { world: baseWorld, builtTx: makeValidNativeMintTx(baseWorld, rng) };
  }
  if (MULTI_ASSET_ARMS.has(arm)) {
    return {
      world: baseWorld,
      builtTx: makeBalancedMultiAssetSpendTx(baseWorld, { networkId: 0n }),
    };
  }
  if (arm === "ObserverOrderInvalid") {
    const [low, high] = makeDistinctSortedHashes28(rng);
    return {
      world: baseWorld,
      builtTx: makeValidPubkeySpendTx(baseWorld, {
        networkId: 0n,
        observerItems: [low, high],
      }),
    };
  }
  if (arm === "ProtectedOutputSignerMissing") {
    const entry = baseWorld.multiAssetEntry;
    const fee = feeFor(baseWorld);
    return {
      world: baseWorld,
      builtTx: makeSignedNativeTx({
        spendInputs: [entry.outRef],
        outputs: [
          makeBalancedOutput(
            entry,
            protectMidgardAddress(baseWorld.primaryKey.addressBytes),
            fee,
          ),
        ],
        fee,
        signers: [baseWorld.primaryKey.privateKey],
      }),
    };
  }
  if (REF_INPUT_ARMS.has(arm)) {
    const refEntry: CanonicalLedgerEntry = {
      outRef: makeSyntheticOutRef(rng, 0),
      output: makeMultiAssetOutputCbor({
        addressBytes: baseWorld.primaryKey.addressBytes,
        lovelace: 6_000_000n,
        referenceScriptCbor: baseWorld.nativeScriptWitness,
      }),
    };
    const world = withExtraPredecessorEntries(baseWorld, [refEntry]);
    return {
      world,
      builtTx: makeValidPubkeySpendTx(world, {
        referenceInputs: [refEntry.outRef],
        networkId: 0n,
        requiredSignerItems: [world.primaryKey.keyHash],
      }),
    };
  }
  return {
    world: baseWorld,
    builtTx: makeValidPubkeySpendTx(baseWorld, {
      networkId: 0n,
      requiredSignerItems: [baseWorld.primaryKey.keyHash],
    }),
  };
};

/**
 * Authoritative 51-case Dir-B sweep covering all 49/49 RejectionReasonV1 wire arms
 * plus both multi-owner Dir-B secondary routes (`noReferenceInput` and
 * `outputReferenceScriptDecoding` for `PlutusScriptUndecodable(item_kind=1)`).
 */
export const buildAll49DirBMatrixScenarios = (
  seed: number,
): readonly AdversarialScenario[] => {
  assertAll49RejectionReasonArmsCovered();
  const armScenarios: AdversarialScenario[] = ALL_49_REJECTION_REASON_ARMS.map(
    (arm, armIndex): AdversarialScenario => {
      const caseSeed =
        ((seed >>> 0) ^ Math.imul(armIndex + 1, 0x9e3779b1)) >>> 0;
      const reason = makeRejectionReasonByArm(arm, { mode: "inBounds" });
      return {
        id: `dir-b-all:arm-${armIndex.toString().padStart(2, "0")}:${arm}`,
        label: `Dir-B-All arm ${armIndex.toString()}/48 (${arm}) on valid forced tx`,
        seed: caseSeed,
        family: "dir_b_all",
        direction: "dir_b_all",
        expectedCategories: [expectedDirBOwnerForArm(arm, reason)],
        mode: "watcher_e2e",
        build: async (ctx) => {
          const rng = makeExtendedRng(caseSeed);
          const baseWorld = createFuzzWorld(rng, {
            minFeeB: EARLY_DEFAULT_MIN_FEE_B,
          });
          const { world, builtTx } = buildValidForcedTxForArm(
            arm,
            rng,
            baseWorld,
          );
          return await buildForcedRejectionBlocks({
            ctx,
            world,
            builtTx,
            reason,
            mutationSummary: `valid forced tx falsely rejected with arm ${armIndex.toString()} (${arm})`,
          });
        },
      };
    },
  );

  const refInputNotFoundSeed = ((seed >>> 0) ^ Math.imul(50, 0x9e3779b1)) >>> 0;
  const refInputNotFoundReason = makeRejectionReasonByArm("InputNotFound", {
    mode: "inBounds",
    sourceKind: 1n,
    inputIndex: 0n,
  });
  const refInputNotFoundScenario: AdversarialScenario = {
    id: "dir-b-all:extra-00:InputNotFound:noReferenceInput",
    label:
      "Dir-B-All multi-owner InputNotFound(source_kind=1, input_index=0) -> noReferenceInput",
    seed: refInputNotFoundSeed,
    family: "dir_b_all",
    direction: "dir_b_all",
    expectedCategories: [
      expectedDirBOwnerForArm("InputNotFound", refInputNotFoundReason),
    ],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(refInputNotFoundSeed);
      const baseWorld = createFuzzWorld(rng, {
        minFeeB: EARLY_DEFAULT_MIN_FEE_B,
      });
      const { world, builtTx } = buildValidForcedTxForArm(
        "InputNotFound",
        rng,
        baseWorld,
      );
      return await buildForcedRejectionBlocks({
        ctx,
        world,
        builtTx,
        reason: refInputNotFoundReason,
        mutationSummary:
          "valid forced tx with live referenceInputs[0] falsely rejected as InputNotFound(source_kind=1, input_index=0)",
      });
    },
  };

  const outputRefPlutusSeed = ((seed >>> 0) ^ Math.imul(51, 0x9e3779b1)) >>> 0;
  const outputRefPlutusReason = makeRejectionReasonByArm(
    "PlutusScriptUndecodable",
    {
      mode: "inBounds",
      itemKind: 1n,
      itemIndex: 0n,
      decodeClass: 0n,
    },
  );
  const outputRefPlutusScenario: AdversarialScenario = {
    id: "dir-b-all:extra-01:PlutusScriptUndecodable:outputReferenceScriptDecoding",
    label:
      "Dir-B-All multi-owner PlutusScriptUndecodable(item_kind=1, item_index=0) -> outputReferenceScriptDecoding",
    seed: outputRefPlutusSeed,
    family: "dir_b_all",
    direction: "dir_b_all",
    expectedCategories: [
      expectedDirBOwnerForArm("PlutusScriptUndecodable", outputRefPlutusReason),
    ],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(outputRefPlutusSeed);
      const baseWorld = createFuzzWorld(rng, {
        minFeeB: EARLY_DEFAULT_MIN_FEE_B,
      });
      const builtTx = makeValidPubkeySpendTx(baseWorld, { networkId: 0n });
      return await buildForcedRejectionBlocks({
        ctx,
        world: baseWorld,
        builtTx,
        reason: outputRefPlutusReason,
        mutationSummary:
          "valid admissible forced tx (no output reference script) falsely rejected as PlutusScriptUndecodable(item_kind=1, item_index=0, class=0)",
      });
    },
  };

  return Object.freeze([
    ...armScenarios,
    refInputNotFoundScenario,
    outputRefPlutusScenario,
  ]);
};

const pickValid49ArmSpoof = (rng: ExtendedRng) => {
  const arm = rng.pick(ALL_49_REJECTION_REASON_ARMS);
  const mode = rng.pick(REJECTION_COORDINATE_MODES);
  const reason = makeRejectionReasonByArm(arm, randomCoordsForMode(rng, mode));
  return { arm, mode, reason };
};

const buildValid49ArmSpoof = async (
  ctx: AdversarialBuildContext,
  rng: ExtendedRng,
): Promise<AdversarialBuiltBlocks> => {
  const { arm, mode, reason } = pickValid49ArmSpoof(rng);
  const baseWorld = createFuzzWorld(rng, { minFeeB: EARLY_DEFAULT_MIN_FEE_B });
  const { world, builtTx } = buildValidForcedTxForArm(arm, rng, baseWorld);
  return await buildForcedRejectionBlocks({
    ctx,
    world,
    builtTx,
    reason,
    mutationSummary: `dir-b-spoof(valid): arm=${arm} mode=${mode}`,
  });
};

const ATTACK_TAGS = [
  "valid-49-arm-spoof",
  "wrong-phase-masking",
  "same-phase-wrong-coord",
  "non-canonical-cbor-bait",
] as const;

export const generateOneDirBAttackScenario = (
  seed: number,
  index: number,
): AdversarialScenario => {
  const caseSeed = ((seed >>> 0) ^ Math.imul(index + 1, 0x9e3779b1)) >>> 0;
  const attackClass = index % 4;
  const tag = ATTACK_TAGS[attackClass]!;
  let expectedCategories: readonly SinglePartyFaultCategory[] = [];
  if (attackClass === 0) {
    const { arm, reason } = pickValid49ArmSpoof(makeExtendedRng(caseSeed));
    expectedCategories = [expectedDirBOwnerForArm(arm, reason)];
  }
  return {
    id: `dir-b-attack:${index.toString()}:${tag}`,
    label: `Dir-B-All adversarial attack #${index.toString()} (${tag})`,
    seed: caseSeed,
    family: "dir_b_all",
    direction: "dir_b_all",
    expectedCategories,
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(caseSeed);
      if (attackClass === 0) return await buildValid49ArmSpoof(ctx, rng);
      if (attackClass === 1) return await buildWrongPhaseMasking(ctx, rng);
      if (attackClass === 2) return await buildSamePhaseWrongCoord(ctx, rng);
      return await buildCrossFieldNonCanonicalBait(ctx, rng);
    },
  };
};

export const buildAdversarialDirBAttackScenarios = (
  seed: number,
  count: number,
): readonly AdversarialScenario[] => {
  assertAll49RejectionReasonArmsCovered();
  return Object.freeze(
    Array.from({ length: count }, (_, index) =>
      generateOneDirBAttackScenario(seed, index),
    ),
  );
};
