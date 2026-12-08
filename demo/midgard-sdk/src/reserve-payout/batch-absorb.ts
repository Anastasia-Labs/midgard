import {
  type Assets,
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type RedeemerContext,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { scriptRewardAddress } from "../cardano-addresses.js";
import {
  type AbsorbConfirmedDepositConfig,
  type AbsorbDepositsBatchConfig,
  claimReserveOutputIndex,
  requireNetwork,
  requireResolvedLayout,
} from "../reserve-payout.address-data-to-bech32.js";
import {
  requireMintRedeemerIndex,
  requireWithdrawalRedeemerIndex,
} from "../tx-context-redeemer.js";
import {
  type EventHistoryBatchAction,
  type EventHistoryDepositRetirementItem,
  EventHistoryObserve,
  EventHistoryRetirementArgs,
  eventHistoryRetirementOperation,
} from "../user-events/history.js";
import { addAssets } from "./assets.js";
import {
  buildBurnAssets,
  collectHistoryInputs,
  createReferenceInputIndexLookup,
  fetchHubOracleOrFail,
  makeBurnRedeemer,
  memoizeLayoutPerPass,
  planStructuralRefund,
  resolveRemovalSegments,
  resolveStructuralRefundOutputIndex,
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
          config.items,
          (item) => item.deposit,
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
        const items: EventHistoryDepositRetirementItem[] =
          prepared.orderedItems.map((item, idx) => {
            const settlementRefIndex = refIdx(
              item.settlement,
              `deposit settlement reference input #${idx}`,
            );
            const externalRefIndex =
              item.retainedRef === undefined
                ? null
                : refIdx(
                    item.retainedRef,
                    `deposit external payload reference input #${idx}`,
                  );
            const structuralRefundOutputIndex =
              resolveStructuralRefundOutputIndex(
                ctx,
                usedOutputs,
                structuralRefundPlans[idx],
                `deposit structural refund output #${idx}`,
              );
            return {
              settlement_reference_index: settlementRefIndex,
              external_reference_index: externalRefIndex,
              structural_refund_output_index: structuralRefundOutputIndex,
              membership: {
                phas_root: item.request.membershipProof.phas_root,
                count: item.request.membershipProof.count,
                proof: item.request.membershipProof.proof,
              },
            };
          });

        const action: EventHistoryBatchAction = {
          AbsorbDeposits: {
            confirmed_reference_index: confirmedRefInputIndex,
            segments,
            items,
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
    const retirementRedeemer: BuildTxWithRedeemer = (ctx) => {
      const layout = resolveLayout(ctx);
      return Data.to(
        {
          hub_reference_index: layout.hubRefInputIndex,
          action: layout.action,
        },
        EventHistoryRetirementArgs,
      );
    };
    const listWithdrawRedeemer: BuildTxWithRedeemer = (ctx) => {
      const layout = resolveLayout(ctx);
      return Data.to(
        {
          Apply: {
            hub_reference_index: layout.hubRefInputIndex,
            operation: eventHistoryRetirementOperation(layout.action),
          },
        },
        EventHistoryObserve,
      );
    };

    const refInputs = referenceInputs(hub, [
      prepared.confirmed,
      ...prepared.uniqueSettlementRefs,
      ...prepared.uniqueExternalRefs,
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
    items: [
      {
        deposit: config.deposit,
        settlementRefInput: config.settlementRefInput,
        membershipProof: config.membershipProof,
      },
    ],
  });
