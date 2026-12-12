import {
  type Assets,
  credentialToAddress,
  type LucidEvolution,
  type Network,
  type RedeemerContext,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { scriptRewardAddress } from "../cardano-addresses.js";
import {
  type AbsorbConfirmedDepositConfig,
  type AbsorbDepositsBatchConfig,
  claimDistinctOutputIndex,
  claimReserveOutputIndex,
  outputHasNoDatum,
  requireNetwork,
  requireResolvedLayout,
} from "../reserve-payout.address-data-to-bech32.js";
import {
  requireMintRedeemerIndex,
  requireWithdrawalRedeemerIndex,
} from "../tx-context-redeemer.js";
import { type EventHistoryBatchAction } from "../user-events/history.js";
import { eventHistoryMinimumOutputLovelace } from "../user-events/history-funding.js";
import { addAssets, assetsEqual } from "./assets.js";
import {
  buildBurnAssets,
  collectHistoryInputs,
  createReferenceInputIndexLookup,
  fetchHubOracleOrFail,
  makeBurnRedeemer,
  makeRetirementRedeemers,
  memoizeLayoutPerPass,
  resolveRemovalSegments,
} from "./batch-helpers.js";
import {
  type BuiltReservePayoutTx,
  completeWithFinalLayoutProgram,
} from "./completion.js";
import { ReservePayoutTxError } from "./errors.js";
import { selectFeeInputProgram } from "./inputs.js";
import type { AbsorbDepositsBatchLayout } from "./layout.js";
import * as SDK from "./primitives.js";
import {
  attachIfMissing,
  mergeReferenceScripts,
  referenceInputs,
  resolveReferenceScriptsProgram,
} from "./references.js";
import { prepareHistoryRetirementBatch } from "./segments.js";

type StructuralRefundPlan = Readonly<{
  address: string;
  assets: Assets;
}>;

const planStructuralRefund = (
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

const resolveStructuralRefundOutputIndex = (
  ctx: RedeemerContext,
  usedOutputs: Set<number>,
  refundPlan: StructuralRefundPlan | undefined,
  label: string,
): bigint =>
  refundPlan === undefined
    ? -1n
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

/**
 * Retires 1..N confirmed deposit orders across arbitrary blocks and segments,
 * summing all `original_assets` into one consolidated reserve UTxO.
 */
export const buildAbsorbDepositsBatchTxProgram = (
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  config: AbsorbDepositsBatchConfig,
): Effect.Effect<
  BuiltReservePayoutTx<AbsorbDepositsBatchLayout>,
  ReservePayoutTxError
> =>
  Effect.gen(function* () {
    const network = yield* requireNetwork(lucid);
    const hub = yield* fetchHubOracleOrFail(
      lucid,
      contracts,
      config.hubOracleRefInput,
    );
    const prepared = yield* Effect.tryPromise({
      try: () =>
        prepareHistoryRetirementBatch(
          lucid,
          contracts,
          "Deposit",
          config.deposits,
          (deposit) => deposit,
          { confirmedRefInput: config.confirmedRefInput, nowMs: config.nowMs },
        ),
      catch: (cause) =>
        new ReservePayoutTxError({
          message:
            "Failed to resolve authenticated deposit batch for absorption",
          cause,
        }),
    });

    const history = prepared.history;
    const allProtocolInputs: UTxO[] = [
      ...prepared.segments.map((s) => s.predecessor.utxo),
      ...prepared.orderedItems.map((item) => item.event.utxo),
    ];
    const feeInput = yield* selectFeeInputProgram(
      lucid,
      config.feeInput,
      allProtocolInputs,
      config.walletInputs,
    ).pipe(
      Effect.mapError(
        (cause) =>
          new ReservePayoutTxError({
            message: "Failed to select fee input for deposit absorption batch",
            cause,
          }),
      ),
    );
    const resolvedRefs = yield* resolveReferenceScriptsProgram(
      lucid,
      config.referenceScriptsAddress,
      [
        { name: "deposit spending", script: history.list.spendingScript },
        {
          name: "deposit history retirement",
          script: history.retirement.withdrawalScript,
        },
      ],
      contracts.referenceScriptAuth,
      config.referenceScripts,
    ).pipe(
      Effect.mapError(
        (cause) =>
          new ReservePayoutTxError({
            message:
              "Failed to resolve reference scripts for deposit absorption batch",
            cause,
          }),
      ),
    );
    const refs = mergeReferenceScripts(config.referenceScripts, resolvedRefs);
    const listScriptRef = refs.historyList ?? refs.depositSpending;
    const retirementScriptRef = refs.historyRetirement;
    const listRewardAddress = scriptRewardAddress(
      network,
      history.list.withdrawalScript,
    );
    const retirementRewardAddress = scriptRewardAddress(
      network,
      history.retirement.withdrawalScript,
    );

    const totalAbsorbed = prepared.orderedItems.reduce<Assets>(
      (acc, item) => addAssets(acc, item.event.originalAssets),
      {},
    );
    const structuralRefundPlans = prepared.orderedItems.map((item) =>
      planStructuralRefund(network, item.event.facts),
    );
    const burnAssets = buildBurnAssets(
      history.list.policyId,
      prepared.orderedItems,
    );

    let resolvedLayout: AbsorbDepositsBatchLayout | undefined;

    const resolveLayout = memoizeLayoutPerPass(
      (ctx: RedeemerContext): AbsorbDepositsBatchLayout => {
        const usedOutputs = new Set<number>();
        const refIdx = createReferenceInputIndexLookup(ctx);
        const hubRefInputIndex = refIdx(hub, "hub oracle reference input");
        const confirmedRefInputIndex = refIdx(
          prepared.confirmed,
          "confirmed state reference input",
        );
        const segments = resolveRemovalSegments(
          ctx,
          usedOutputs,
          history.list.spendingScriptAddress,
          prepared.segments,
          "deposit",
        );
        const consolidatedReserveOutputIndex = claimReserveOutputIndex(
          ctx.outputs,
          usedOutputs,
          contracts.reserve.spendingScriptAddress,
          totalAbsorbed,
          "consolidated deposit reserve output",
        );
        const structuralRefundOutputIndices: bigint[] =
          prepared.orderedItems.map((_, idx) =>
            resolveStructuralRefundOutputIndex(
              ctx,
              usedOutputs,
              structuralRefundPlans[idx],
              `deposit structural refund output #${idx}`,
            ),
          );

        const action: EventHistoryBatchAction = {
          AbsorbDeposits: {
            confirmed_reference_index: confirmedRefInputIndex,
            segments,
            structural_refund_output_indices: structuralRefundOutputIndices,
            consolidated_reserve_output_index: consolidatedReserveOutputIndex,
          },
        };
        const layout: AbsorbDepositsBatchLayout = {
          hubRefInputIndex,
          confirmedRefInputIndex,
          consolidatedReserveOutputIndex,
          segments,
          action,
          burnRedeemerIndex: requireMintRedeemerIndex(
            ctx,
            history.list.policyId,
            "deposit burn mint redeemer",
          ),
          retirementWithdrawalRedeemerIndex: requireWithdrawalRedeemerIndex(
            ctx,
            retirementRewardAddress,
            "deposit retirement withdrawal redeemer",
          ),
          listWithdrawalRedeemerIndex: requireWithdrawalRedeemerIndex(
            ctx,
            listRewardAddress,
            "deposit list withdrawal redeemer",
          ),
        };
        resolvedLayout = layout;
        return layout;
      },
    );

    const burnRedeemer = makeBurnRedeemer(
      history.list.policyId,
      "deposit burn",
    );
    const { retirementRedeemer, listWithdrawRedeemer } =
      makeRetirementRedeemers(resolveLayout);

    const refInputs = referenceInputs(hub, [
      prepared.confirmed,
      listScriptRef,
      retirementScriptRef,
    ]);

    return yield* completeWithFinalLayoutProgram({
      label: "absorb deposits batch",
      lucid,
      walletInputExclusions: allProtocolInputs,
      walletInputs: config.walletInputs,
      makeTx: () => {
        let tx = lucid
          .newTx()
          .readFrom([...refInputs])
          .collectFrom([feeInput]);
        tx = collectHistoryInputs(tx, allProtocolInputs, "deposit history");
        tx = tx
          .mintAssets(burnAssets, burnRedeemer)
          .withdraw(listRewardAddress, 0n, listWithdrawRedeemer)
          .withdraw(retirementRewardAddress, 0n, retirementRedeemer)
          .pay.ToAddress(
            contracts.reserve.spendingScriptAddress,
            totalAbsorbed,
          );

        for (const seg of prepared.segments) {
          tx = tx.pay.ToContract(
            history.list.spendingScriptAddress,
            { kind: "inline", value: seg.continuedCbor },
            seg.predecessor.utxo.assets,
          );
        }
        for (const refundPlan of structuralRefundPlans) {
          if (refundPlan !== undefined) {
            tx = tx.pay.ToAddress(refundPlan.address, refundPlan.assets);
          }
        }
        tx = attachIfMissing(tx, history.list.spendingScript, listScriptRef);
        tx = attachIfMissing(
          tx,
          history.retirement.withdrawalScript,
          retirementScriptRef,
        );
        return tx.validFrom(prepared.validFrom).validTo(prepared.validTo);
      },
      resolveLayout: () =>
        requireResolvedLayout(resolvedLayout, "absorb deposits batch"),
    });
  });

/** Convenience single-deposit wrapper over `buildAbsorbDepositsBatchTxProgram`. */
export const buildAbsorbConfirmedDepositToReserveTxProgram = (
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  config: AbsorbConfirmedDepositConfig,
): Effect.Effect<
  BuiltReservePayoutTx<AbsorbDepositsBatchLayout>,
  ReservePayoutTxError
> =>
  buildAbsorbDepositsBatchTxProgram(lucid, contracts, {
    ...config,
    deposits: [config.deposit],
  });
