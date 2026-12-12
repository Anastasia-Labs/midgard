import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  type Assets,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  addressDataToBech32,
  type SettleWithdrawalBatchItem,
  type SettleWithdrawalsBatchConfig,
} from "../reserve-payout.address-data-to-bech32.js";
import type { EventHistoryWithdrawalPurpose } from "../user-events/history.js";
import {
  addAssets,
  assertAssetsNonNegative,
  hasNonZeroAssetQuantity,
  normalizeAssets,
  subtractAssets,
  valueToAssets,
} from "./assets.js";
import { validateExplicitReserveInputsProgram } from "./batch-helpers.js";
import { fail, ReservePayoutTxError } from "./errors.js";
import * as SDK from "./primitives.js";
import {
  partitionReserveChangeOutputs,
  selectReserveFundingInputs,
} from "./reserve-inputs.js";
import type { PreparedRemovalItem } from "./segments.js";

export type FundsOutputPlan = Readonly<{
  address: string;
  datumCbor: string;
  assets: Assets;
  purpose: EventHistoryWithdrawalPurpose;
}>;

export type WithdrawalBatchPlan = Readonly<{
  fundsPlans: readonly FundsOutputPlan[];
  normalizedDeficit: Assets;
  needsReserve: boolean;
}>;

export const planWithdrawalBatch = (
  network: Network,
  orderedItems: readonly PreparedRemovalItem<SettleWithdrawalBatchItem>[],
): WithdrawalBatchPlan => {
  let totalDeficit: Assets = {};
  const fundsPlans: FundsOutputPlan[] = [];

  for (const item of orderedItems) {
    const withdrawal = item.event as SDK.WithdrawalUTxO;
    const req = item.request;
    if (req.kind === "direct_payout") {
      const body = withdrawal.event.info.body;
      const target = valueToAssets(body.l2_value);
      const itemDeficit = subtractAssets(target, withdrawal.originalAssets);
      assertAssetsNonNegative(itemDeficit, "withdrawal reserve deficit");
      totalDeficit = addAssets(totalDeficit, itemDeficit);
      fundsPlans.push({
        address: addressDataToBech32(network, body.l1_address),
        datumCbor: plutusConstrFieldCbor(
          withdrawal.history.payloadCbor,
          [0, 1, 0, 4],
        ),
        assets: target,
        purpose: "DirectPayout",
      });
    } else {
      fundsPlans.push({
        address: addressDataToBech32(network, withdrawal.refundAddress),
        datumCbor: plutusConstrFieldCbor(withdrawal.history.payloadCbor, [2]),
        assets: withdrawal.originalAssets,
        purpose: { RefundInvalid: { validity: req.validityOverride } },
      });
    }
  }

  const normalizedDeficit = normalizeAssets(totalDeficit);
  return {
    fundsPlans,
    normalizedDeficit,
    needsReserve: hasNonZeroAssetQuantity(normalizedDeficit),
  };
};

export const resolveReserveSelectionProgram = (
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  config: SettleWithdrawalsBatchConfig,
  normalizedDeficit: Assets,
  needsReserve: boolean,
): Effect.Effect<
  Readonly<{
    selectedReserveInputs: readonly UTxO[];
    reserveChangeOutputs: readonly Assets[];
  }>,
  ReservePayoutTxError
> =>
  Effect.gen(function* () {
    if (!needsReserve) {
      if ((config.reserveInputs?.length ?? 0) > 0) {
        return yield* fail(
          "Zero-deficit withdrawal settlement must not spend reserve inputs",
          { reserveInputCount: config.reserveInputs!.length },
        );
      }
      return { selectedReserveInputs: [], reserveChangeOutputs: [] };
    }
    if (config.reserveInputs !== undefined) {
      if (config.reserveInputs.length === 0) {
        return yield* fail(
          "Non-zero withdrawal deficit requires at least one reserve input",
          { deficit: normalizedDeficit },
        );
      }
      yield* validateExplicitReserveInputsProgram(
        config.reserveInputs,
        contracts.reserve.spendingScriptAddress,
        "Explicit reserve input",
      );
      if (config.reserveChangeOutputs !== undefined) {
        return {
          selectedReserveInputs: config.reserveInputs,
          reserveChangeOutputs:
            config.reserveChangeOutputs.map(normalizeAssets),
        };
      }
      const totalIn = config.reserveInputs.reduce<Assets>(
        (acc, u) => addAssets(acc, u.assets),
        {},
      );
      const rawChange = subtractAssets(totalIn, normalizedDeficit);
      for (const [unit, qty] of Object.entries(rawChange)) {
        if (qty < 0n) {
          return yield* fail(
            `Explicit reserve inputs do not cover withdrawal deficit for ${unit} (short by ${-qty})`,
            { unit, deficit: normalizedDeficit },
          );
        }
      }
      const partitioned = partitionReserveChangeOutputs(
        rawChange,
        config.reserveInputs.length,
        contracts.reserve.spendingScriptAddress,
        BigInt(MIDGARD_CONSENSUS_LIMITS.coinsPerUtxoByte),
      );
      return {
        selectedReserveInputs: config.reserveInputs,
        reserveChangeOutputs: partitioned.outputs,
      };
    }
    const liveReserveUtxos = yield* Effect.tryPromise({
      try: () => lucid.utxosAt(contracts.reserve.spendingScriptAddress),
      catch: (cause) =>
        new ReservePayoutTxError({
          message: "Failed to query live reserve UTxOs for withdrawal batch",
          cause,
        }),
    });
    const selection = selectReserveFundingInputs(
      liveReserveUtxos,
      normalizedDeficit,
      BigInt(MIDGARD_CONSENSUS_LIMITS.coinsPerUtxoByte),
    );
    if (!selection.ok) {
      return yield* fail(
        selection.reason === "insufficient_assets"
          ? "Reserve lacks sufficient assets for withdrawal batch"
          : "Reserve is too fragmented for direct withdrawal; consolidate reserve first",
        selection,
      );
    }
    return {
      selectedReserveInputs: selection.inputs,
      reserveChangeOutputs: selection.changeOutputs,
    };
  });
