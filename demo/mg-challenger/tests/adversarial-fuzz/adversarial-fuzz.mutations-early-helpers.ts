import type * as SDK from "@al-ft/midgard-sdk/core";

import {
  type ExtendedRng,
  makeExtendedRng,
} from "./adversarial-fuzz.config.js";
import {
  makeBalancedMultiAssetSpendTx,
  makeValidPubkeySpendTx,
  mutateForcedFieldPreimageLength,
} from "./adversarial-fuzz.mutations-early-tx.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  AdversarialScenario,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  type BlockAssemblyEvent,
  computeBlockWindow,
  createFuzzWorld,
  type FuzzWorld,
} from "./adversarial-fuzz.world-builder.js";

export const EARLY_DEFAULT_MIN_FEE_B = 200_000n;

type AcceptedL2BuildResult = Readonly<{
  readonly world?: FuzzWorld;
  readonly txId?: Buffer;
  readonly txCbor?: Buffer;
  readonly skipReplay?: boolean;
  readonly feeOverride?: bigint;
  readonly events?: readonly BlockAssemblyEvent[];
  readonly mutationSummary: string;
  readonly startTimeOverride?: bigint;
  readonly endTimeOverride?: bigint;
  readonly expectedNetworkIdOverride?: bigint;
  readonly minFeeBOverride?: bigint;
}>;

export const buildForcedRejectionBlocks = async (input: {
  readonly ctx: AdversarialBuildContext;
  readonly world: FuzzWorld;
  readonly builtTx: Readonly<{
    readonly txId: Buffer;
    readonly forcedCbor: Buffer;
  }>;
  readonly reason: SDK.RejectionReason;
  readonly mutationSummary: string;
}): Promise<AdversarialBuiltBlocks> => {
  const order = await input.ctx.mintForcedTxOrder({
    submittedTxCbor: input.builtTx.forcedCbor,
  });
  const { startTime, endTime } = await computeBlockWindow(input.ctx, [
    order.inclusionTimeMs,
  ]);
  return await assembleAdversarialBlocks({
    ctx: input.ctx,
    world: input.world,
    events: [
      {
        kind: "forced",
        txOrderId: order.txOrderId,
        txId: input.builtTx.txId,
        forcedCbor: input.builtTx.forcedCbor,
        verdict: { ForcedTxInvalid: { reason: input.reason } },
      },
    ],
    startTimeOverride: startTime,
    endTimeOverride: endTime,
    mutationSummary: input.mutationSummary,
  });
};

export const createEarlyScenarioFactory = (
  baseSeed: number,
  seedOffset: number,
) => {
  let cursor = seedOffset;
  const nextSeed = (): number => {
    cursor += 1;
    return ((baseSeed >>> 0) ^ Math.imul(cursor, 0x9e3779b1)) >>> 0;
  };
  const makeWorld = (
    rng: ExtendedRng,
    options?: Parameters<typeof createFuzzWorld>[1],
  ): FuzzWorld =>
    createFuzzWorld(rng, { minFeeB: EARLY_DEFAULT_MIN_FEE_B, ...options });

  const acceptedL2 = (
    family: SinglePartyFaultCategory,
    slug: string,
    label: string,
    buildSpec: (
      rng: ExtendedRng,
      baseWorld: FuzzWorld,
      ctx: AdversarialBuildContext,
    ) => Promise<AcceptedL2BuildResult> | AcceptedL2BuildResult,
    expectedCategories: readonly SinglePartyFaultCategory[] = [family],
  ): AdversarialScenario => {
    const seed = nextSeed();
    return {
      id: `${family}:A:${slug}`,
      label,
      seed,
      family,
      direction: "A",
      expectedCategories,
      build: async (ctx) => {
        const rng = makeExtendedRng(seed);
        const baseWorld = makeWorld(rng);
        const built = await buildSpec(rng, baseWorld, ctx);
        const events: readonly BlockAssemblyEvent[] = built.events ?? [
          {
            kind: "l2",
            txId: built.txId!,
            txCbor: built.txCbor!,
            ...(built.skipReplay === undefined
              ? {}
              : { skipReplay: built.skipReplay }),
            ...(built.feeOverride === undefined
              ? {}
              : { feeOverride: built.feeOverride }),
          },
        ];
        return await assembleAdversarialBlocks({
          ctx,
          world: built.world ?? baseWorld,
          events,
          mutationSummary: built.mutationSummary,
          ...(built.startTimeOverride === undefined
            ? {}
            : { startTimeOverride: built.startTimeOverride }),
          ...(built.endTimeOverride === undefined
            ? {}
            : { endTimeOverride: built.endTimeOverride }),
          ...(built.expectedNetworkIdOverride === undefined
            ? {}
            : { expectedNetworkIdOverride: built.expectedNetworkIdOverride }),
          ...(built.minFeeBOverride === undefined
            ? {}
            : { minFeeBOverride: built.minFeeBOverride }),
        });
      },
    };
  };

  const forcedRejection = (
    family: SinglePartyFaultCategory,
    slug: string,
    label: string,
    buildTxAndReason: (
      rng: ExtendedRng,
      baseWorld: FuzzWorld,
    ) => {
      readonly world?: FuzzWorld;
      readonly builtTx: Readonly<{
        readonly txId: Buffer;
        readonly forcedCbor: Buffer;
      }>;
      readonly reason: SDK.RejectionReason;
      readonly mutationSummary: string;
    },
    expectedCategories: readonly SinglePartyFaultCategory[] = [family],
  ): AdversarialScenario => {
    const seed = nextSeed();
    return {
      id: `${family}:B:${slug}`,
      label,
      seed,
      family,
      direction: "B",
      expectedCategories,
      build: async (ctx) => {
        const rng = makeExtendedRng(seed);
        const baseWorld = makeWorld(rng);
        const built = buildTxAndReason(rng, baseWorld);
        return await buildForcedRejectionBlocks({
          ctx,
          world: built.world ?? baseWorld,
          builtTx: built.builtTx,
          reason: built.reason,
          mutationSummary: built.mutationSummary,
        });
      },
    };
  };

  const forcedRejectionPubkey = (
    family: SinglePartyFaultCategory,
    slug: string,
    label: string,
    reason: SDK.RejectionReason,
    mutationSummary: string,
  ): AdversarialScenario =>
    forcedRejection(family, slug, label, (_rng, world) => ({
      builtTx: makeValidPubkeySpendTx(world),
      reason,
      mutationSummary,
    }));

  const buildFieldPreimageLengthDirAScenario = (): AdversarialScenario => {
    const seed = nextSeed();
    return {
      id: "fieldPreimageLengthMismatch:A:forced-valid-length-mismatch",
      label:
        "fieldPreimageLengthMismatch Dir A: ForcedTxValid leaf declares wrong field_preimage_lengths_cbor",
      seed,
      family: "fieldPreimageLengthMismatch",
      direction: "A",
      expectedCategories: ["fieldPreimageLengthMismatch"],
      build: async (ctx) => {
        const rng = makeExtendedRng(seed);
        const world = makeWorld(rng);
        const builtTx = makeValidPubkeySpendTx(world);
        const fieldIndex = rng.int(9);
        const order = await ctx.mintForcedTxOrder({
          submittedTxCbor: builtTx.forcedCbor,
        });
        const { startTime, endTime } = await computeBlockWindow(ctx, [
          order.inclusionTimeMs,
        ]);
        return await assembleAdversarialBlocks({
          ctx,
          world,
          events: [
            {
              kind: "forced",
              txOrderId: order.txOrderId,
              txId: builtTx.txId,
              forcedCbor: builtTx.forcedCbor,
              verdict: "ForcedTxValid",
            },
          ],
          startTimeOverride: startTime,
          endTimeOverride: endTime,
          mutationSummary: `ForcedTxValid leaf increments field_preimage_lengths[${fieldIndex.toString()}] by 1`,
          mutateAssembled: async ({ view, header }) =>
            await mutateForcedFieldPreimageLength({ view, header, fieldIndex }),
        });
      },
    };
  };

  const forcedRejectionMultiAsset = (
    family: SinglePartyFaultCategory,
    slug: string,
    label: string,
    reason: SDK.RejectionReason,
    mutationSummary: string,
    extra: Parameters<typeof makeBalancedMultiAssetSpendTx>[1] = {},
  ): AdversarialScenario =>
    forcedRejection(family, slug, label, (_rng, world) => ({
      builtTx: makeBalancedMultiAssetSpendTx(world, extra),
      reason,
      mutationSummary,
    }));

  return {
    nextSeed,
    makeWorld,
    acceptedL2,
    forcedRejection,
    forcedRejectionPubkey,
    forcedRejectionMultiAsset,
    buildFieldPreimageLengthDirAScenario,
  };
};
