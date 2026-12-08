import { compareOutRefs, outRefLabel } from "@al-ft/midgard-core/out-ref";
import {
  type Assets,
  type BuildTxWithRedeemer,
  credentialToAddress,
  Data,
  type LucidEvolution,
  type Network,
  type RedeemerContext,
  type TxBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  claimDistinctOutputIndex,
  outputHasNoDatum,
} from "../reserve-payout.address-data-to-bech32.js";
import {
  requireInputIndex,
  requireOwnMintPurpose,
} from "../tx-context-redeemer.js";
import { outputDatumCborMatches } from "../tx-output-utils.js";
import type { EventHistoryRemovalSegment } from "../user-events/history.js";
import { eventHistoryMinimumOutputLovelace } from "../user-events/history-funding.js";
import { assetsEqual } from "./assets.js";
import { fail, ReservePayoutTxError } from "./errors.js";
import { fetchHubOracleReferenceProgram } from "./hub-reference.js";
import * as SDK from "./primitives.js";
import { reserveInputShapeRejection } from "./reserve-inputs.js";
import type { PreparedRemovalSegment } from "./segments.js";

export const validateExplicitReserveInputsProgram = (
  inputs: readonly UTxO[],
  reserveAddress: string,
  label: string,
): Effect.Effect<void, ReservePayoutTxError> =>
  Effect.gen(function* () {
    for (const u of inputs) {
      if (u.address !== reserveAddress) {
        return yield* fail(`${label} is not at reserve spending address`, {
          address: u.address,
        });
      }
      const shape = reserveInputShapeRejection(u);
      if (shape !== undefined) {
        return yield* fail(`${label} ${shape}`, {
          txHash: u.txHash,
          outputIndex: u.outputIndex,
        });
      }
    }
  });

export type StructuralRefundPlan = Readonly<{
  address: string;
  assets: Assets;
}>;

export const fetchHubOracleOrFail = (
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  explicit: UTxO | undefined,
): Effect.Effect<UTxO, ReservePayoutTxError> =>
  fetchHubOracleReferenceProgram(lucid, contracts, explicit).pipe(
    Effect.mapError((cause) =>
      cause instanceof ReservePayoutTxError
        ? cause
        : new ReservePayoutTxError({
            message: "Failed to resolve hub oracle reference UTxO",
            cause,
          }),
    ),
  );

export const planStructuralRefund = (
  network: Network,
  facts: Readonly<{
    structural_lovelace: bigint;
    structural_refund_key: string;
  }>,
): StructuralRefundPlan | undefined => {
  if (facts.structural_lovelace === 0n) return undefined;
  const address = credentialToAddress(network, {
    type: "Key",
    hash: facts.structural_refund_key,
  });
  const minimum = eventHistoryMinimumOutputLovelace(
    { lovelace: facts.structural_lovelace },
    "NoDatum",
  );
  const lovelace =
    facts.structural_lovelace > minimum ? facts.structural_lovelace : minimum;
  return { address, assets: { lovelace } };
};

export const resolveRemovalSegments = <TRequest>(
  ctx: RedeemerContext,
  usedOutputs: Set<number>,
  historyAddress: string,
  segments: readonly PreparedRemovalSegment<TRequest>[],
  label: string,
): EventHistoryRemovalSegment[] =>
  segments.map((seg, segIdx) => {
    const predecessorInputIndex = requireInputIndex(
      ctx,
      seg.predecessor.utxo,
      `${label} predecessor input #${segIdx}`,
    );
    const predecessorOutputIndex = claimDistinctOutputIndex(
      ctx.outputs,
      usedOutputs,
      (out) =>
        out.address === historyAddress &&
        out.scriptRef === undefined &&
        outputDatumCborMatches(out, seg.continuedCbor) &&
        assetsEqual(out.assets, seg.predecessor.utxo.assets),
      `continued ${label} predecessor output #${segIdx}`,
    );
    const removedInputIndices = seg.items.map((item, itemIdx) =>
      requireInputIndex(
        ctx,
        item.event.utxo,
        `${label} order input #${segIdx}.${itemIdx}`,
      ),
    );
    return {
      predecessor_input_index: predecessorInputIndex,
      predecessor_output_index: predecessorOutputIndex,
      removed_input_indices: removedInputIndices,
    };
  });

export const resolveStructuralRefundOutputIndex = (
  ctx: RedeemerContext,
  usedOutputs: Set<number>,
  refundPlan: StructuralRefundPlan | undefined,
  label: string,
): bigint | null =>
  refundPlan === undefined
    ? null
    : claimDistinctOutputIndex(
        ctx.outputs,
        usedOutputs,
        (out) =>
          out.address === refundPlan.address &&
          outputHasNoDatum(out) &&
          out.scriptRef === undefined &&
          assetsEqual(out.assets, refundPlan.assets),
        label,
      );

export const collectHistoryInputs = (
  tx: TxBuilder,
  inputs: readonly UTxO[],
  label: string,
): TxBuilder => {
  let next = tx;
  for (let i = 0; i < inputs.length; i += 1) {
    const input = inputs[i]!;
    next = next.collectFrom([input], ((ctx) =>
      Data.to(
        requireInputIndex(ctx, input, `${label} input #${i}`),
      )) satisfies BuildTxWithRedeemer);
  }
  return next;
};

export const makeBurnRedeemer = (
  policyId: string,
  label: string,
): BuildTxWithRedeemer =>
  ((ctx) => {
    requireOwnMintPurpose(ctx, policyId, label);
    return Data.void();
  }) satisfies BuildTxWithRedeemer;

export const buildBurnAssets = (
  policyId: string,
  items: readonly Readonly<{ event: Readonly<{ assetName: string }> }>[],
): Record<string, bigint> => {
  const burnAssets: Record<string, bigint> = {};
  for (const item of items) {
    burnAssets[policyId + item.event.assetName] = -1n;
  }
  return burnAssets;
};

/**
 * Memoizes `resolve` within one Lucid balancing pass (keyed by ctx array
 * references) so multi-redeemer batches compute layout once per pass instead
 * of 2x-3x.
 */
export const memoizeLayoutPerPass = <L>(
  resolve: (ctx: RedeemerContext) => L,
): ((ctx: RedeemerContext) => L) => {
  let lastCtx: RedeemerContext | undefined;
  let lastLayout: L | undefined;
  return (ctx) => {
    if (
      lastCtx !== undefined &&
      lastLayout !== undefined &&
      lastCtx.inputs === ctx.inputs &&
      lastCtx.outputs === ctx.outputs &&
      lastCtx.referenceInputs === ctx.referenceInputs &&
      lastCtx.redeemers === ctx.redeemers
    ) {
      return lastLayout;
    }
    lastCtx = ctx;
    lastLayout = resolve(ctx);
    return lastLayout;
  };
};

/** Sorts `ctx.referenceInputs` once and returns an O(1) index lookup. */
export const createReferenceInputIndexLookup = (
  ctx: RedeemerContext,
): ((target: UTxO, label: string) => bigint) => {
  const sorted = [...ctx.referenceInputs].sort(compareOutRefs);
  const indexByKey = new Map<string, bigint>();
  for (let i = 0; i < sorted.length; i += 1) {
    indexByKey.set(outRefLabel(sorted[i]!), BigInt(i));
  }
  return (target, label) => {
    const idx = indexByKey.get(outRefLabel(target));
    if (idx === undefined) {
      throw new Error(`Missing ${label} in transaction reference inputs.`);
    }
    return idx;
  };
};
