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
import {
  ALL_49_REJECTION_REASON_ARMS,
  assertAll49RejectionReasonArmsCovered,
  expectedDirBOwnerForArm,
  makeRejectionReasonByArm,
  randomCoordsForMode,
  REJECTION_COORDINATE_MODES,
  type RejectionCoordinateMode,
  type RejectionReasonCoordinates,
} from "./adversarial-fuzz.dir-b-all.reasons.js";
import {
  buildForcedRejectionBlocks,
  EARLY_DEFAULT_MIN_FEE_B,
} from "./adversarial-fuzz.mutations-early-helpers.js";
import {
  feeFor,
  makeBalancedMultiAssetSpendTx,
  makeBalancedOutput,
  makeSyntheticOutRef,
  makeValidNativeMintTx,
  makeValidNativeSpendTx,
  makeValidPubkeySpendTx,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.mutations-early-tx.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  AdversarialScenario,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";
import {
  createFuzzWorld,
  type FuzzWorld,
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export {
  ALL_49_REJECTION_REASON_ARMS,
  assertAll49RejectionReasonArmsCovered,
  expectedDirBOwnerForArm,
  makeRejectionReasonByArm,
  REJECTION_COORDINATE_MODES,
  type RejectionCoordinateMode,
  type RejectionReasonCoordinates,
};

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
    return { world: baseWorld, builtTx: makeValidNativeSpendTx(baseWorld) };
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

/** Deterministic sweep covering all 49/49 RejectionReasonV1 arms on valid forced txs. */
export const buildAll49DirBMatrixScenarios = (
  seed: number,
): readonly AdversarialScenario[] => {
  assertAll49RejectionReasonArmsCovered();
  return Object.freeze(
    ALL_49_REJECTION_REASON_ARMS.map((arm, armIndex): AdversarialScenario => {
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
    }),
  );
};

const buildValid49ArmSpoof = async (
  ctx: AdversarialBuildContext,
  rng: ExtendedRng,
): Promise<AdversarialBuiltBlocks> => {
  const arm = rng.pick(ALL_49_REJECTION_REASON_ARMS);
  const mode = rng.pick(REJECTION_COORDINATE_MODES);
  const reason = makeRejectionReasonByArm(arm, randomCoordsForMode(rng, mode));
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
  return {
    id: `dir-b-attack:${index.toString()}:${tag}`,
    label: `Dir-B-All adversarial attack #${index.toString()} (${tag})`,
    seed: caseSeed,
    family: "dir_b_all",
    direction: "dir_b_all",
    expectedCategories: [],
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
