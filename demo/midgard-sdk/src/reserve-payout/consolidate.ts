import {
  type Assets,
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type RedeemerContext,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { scriptRewardAddress } from "../cardano-addresses.js";
import {
  claimReserveOutputIndex,
  type ConsolidateReserveConfig,
  requireNetwork,
  requireResolvedLayout,
} from "../reserve-payout.address-data-to-bech32.js";
import {
  requireInputIndex,
  requireReferenceInputIndex,
  requireWithdrawalRedeemerIndex,
} from "../tx-context-redeemer.js";
import { normalizeAssets } from "./assets.js";
import {
  fetchHubOracleOrFail,
  validateExplicitReserveInputsProgram,
} from "./batch-helpers.js";
import {
  type BuiltReservePayoutTx,
  completeWithFinalLayoutProgram,
} from "./completion.js";
import { fail, ReservePayoutTxError } from "./errors.js";
import { selectFeeInputProgram } from "./inputs.js";
import type { ConsolidateReserveLayout } from "./layout.js";
import * as SDK from "./primitives.js";
import {
  attachIfMissing,
  mergeReferenceScripts,
  referenceInputs,
  resolveReferenceScriptsProgram,
} from "./references.js";

/**
 * Builds a permissionless `ConsolidateReserve` transaction:
 * - Compacts `N` fragmented reserve UTxOs into `M` (`1 <= M < N`) UTxOs, OR
 * - Splits 1 over-packed multi-asset reserve UTxO (`> 2,400 B` Value CBOR) into
 *   2 strictly smaller reserve UTxOs.
 */
export const buildConsolidateReserveTxProgram = (
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  config: ConsolidateReserveConfig,
): Effect.Effect<
  BuiltReservePayoutTx<ConsolidateReserveLayout>,
  ReservePayoutTxError
> =>
  Effect.gen(function* () {
    const network = yield* requireNetwork(lucid);
    if (
      config.reserveInputs.length === 0 ||
      config.reserveOutputs.length === 0
    ) {
      return yield* fail(
        "ConsolidateReserve requires non-empty reserve inputs and outputs",
        {
          inputCount: config.reserveInputs.length,
          outputCount: config.reserveOutputs.length,
        },
      );
    }
    const validCompaction =
      config.reserveOutputs.length >= 1 &&
      config.reserveOutputs.length < config.reserveInputs.length;
    const validSplit =
      config.reserveInputs.length === 1 && config.reserveOutputs.length === 2;
    if (!validCompaction && !validSplit) {
      return yield* fail(
        "ConsolidateReserve requires strict compaction (1 <= out < in) or over-packed 1 -> 2 split",
        {
          inputCount: config.reserveInputs.length,
          outputCount: config.reserveOutputs.length,
        },
      );
    }
    yield* validateExplicitReserveInputsProgram(
      config.reserveInputs,
      contracts.reserve.spendingScriptAddress,
      "Reserve consolidation input",
    );

    const hub = yield* fetchHubOracleOrFail(
      lucid,
      contracts,
      config.hubOracleRefInput,
    );
    const feeInput = yield* selectFeeInputProgram(
      lucid,
      config.feeInput,
      config.reserveInputs,
      config.walletInputs,
    ).pipe(
      Effect.mapError(
        (cause) =>
          new ReservePayoutTxError({
            message: "Failed to select fee input for reserve consolidation",
            cause,
          }),
      ),
    );
    const resolvedRefs = yield* resolveReferenceScriptsProgram(
      lucid,
      config.referenceScriptsAddress,
      [
        { name: "reserve spending", script: contracts.reserve.spendingScript },
        {
          name: "reserve observer",
          script: contracts.reserve.withdrawalScript,
        },
      ],
      contracts.referenceScriptAuth,
      config.referenceScripts,
    ).pipe(
      Effect.mapError(
        (cause) =>
          new ReservePayoutTxError({
            message:
              "Failed to resolve reference scripts for reserve consolidation",
            cause,
          }),
      ),
    );
    const refs = mergeReferenceScripts(config.referenceScripts, resolvedRefs);
    const reserveObserverRewardAddress = scriptRewardAddress(
      network,
      contracts.reserve.withdrawalScript,
    );
    const normalizedOutputs: readonly Assets[] =
      config.reserveOutputs.map(normalizeAssets);

    let resolvedLayout: ConsolidateReserveLayout | undefined;

    const resolveLayout = (ctx: RedeemerContext): ConsolidateReserveLayout => {
      const usedOutputs = new Set<number>();
      const hubRefInputIndex = requireReferenceInputIndex(
        ctx,
        hub,
        "hub oracle reference input",
      );
      const reserveInputIndices = config.reserveInputs.map((u, idx) =>
        requireInputIndex(ctx, u, `reserve consolidation input #${idx}`),
      );
      const reserveOutputIndices = normalizedOutputs.map((assets, idx) =>
        claimReserveOutputIndex(
          ctx.outputs,
          usedOutputs,
          contracts.reserve.spendingScriptAddress,
          assets,
          `reserve consolidation output #${idx}`,
        ),
      );
      const layout: ConsolidateReserveLayout = {
        hubRefInputIndex,
        reserveInputIndices,
        reserveOutputIndices,
        reserveObserverWithdrawalRedeemerIndex: requireWithdrawalRedeemerIndex(
          ctx,
          reserveObserverRewardAddress,
          "reserve observer withdrawal redeemer",
        ),
      };
      resolvedLayout = layout;
      return layout;
    };

    const observerRedeemer: BuildTxWithRedeemer = (ctx) => {
      const layout = resolveLayout(ctx);
      return Data.to(
        {
          ConsolidateReserve: {
            hub_ref_input_index: layout.hubRefInputIndex,
            reserve_output_indices: [...layout.reserveOutputIndices],
          },
        },
        SDK.ReserveObserverRedeemer,
      );
    };

    const refInputs = referenceInputs(hub, [
      refs.reserveSpending,
      refs.reserveObserver,
    ]);

    return yield* completeWithFinalLayoutProgram({
      label: "consolidate reserve",
      lucid,
      walletInputExclusions: config.reserveInputs,
      walletInputs: config.walletInputs,
      makeTx: () => {
        let tx = lucid
          .newTx()
          .readFrom([...refInputs])
          .collectFrom([feeInput])
          .collectFrom([...config.reserveInputs], Data.void())
          .withdraw(reserveObserverRewardAddress, 0n, observerRedeemer);
        for (const outAssets of normalizedOutputs) {
          tx = tx.pay.ToAddress(
            contracts.reserve.spendingScriptAddress,
            outAssets,
          );
        }
        tx = attachIfMissing(
          tx,
          contracts.reserve.spendingScript,
          refs.reserveSpending,
        );
        tx = attachIfMissing(
          tx,
          contracts.reserve.withdrawalScript,
          refs.reserveObserver,
        );
        return config.validTo === undefined ? tx : tx.validTo(config.validTo);
      },
      resolveLayout: () =>
        requireResolvedLayout(resolvedLayout, "consolidate reserve"),
    });
  });
