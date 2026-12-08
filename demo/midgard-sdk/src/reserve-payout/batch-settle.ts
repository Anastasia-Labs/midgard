import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type RedeemerContext,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { scriptRewardAddress } from "../cardano-addresses.js";
import {
  claimOutputWithCardanoDatumIndex,
  claimReserveOutputIndex,
  payToAddressWithCardanoDatum,
  type RefundInvalidWithdrawalConfig,
  requireNetwork,
  requireResolvedLayout,
  type SettleWithdrawalConfig,
  type SettleWithdrawalsBatchConfig,
} from "../reserve-payout.address-data-to-bech32.js";
import {
  requireMintRedeemerIndex,
  requireWithdrawalRedeemerIndex,
} from "../tx-context-redeemer.js";
import {
  type EventHistoryBatchAction,
  EventHistoryObserve,
  EventHistoryRetirementArgs,
  eventHistoryRetirementOperation,
  type EventHistoryWithdrawalRetirementItem,
} from "../user-events/history.js";
import { assetsToValue } from "./assets.js";
import {
  buildBurnAssets,
  collectHistoryInputs,
  createReferenceInputIndexLookup,
  fetchHubOracleOrFail,
  makeBurnRedeemer,
  memoizeLayoutPerPass,
  resolveRemovalSegments,
} from "./batch-helpers.js";
import {
  planWithdrawalBatch,
  resolveReserveSelectionProgram,
} from "./batch-settle-plan.js";
import {
  type BuiltReservePayoutTx,
  completeWithFinalLayoutProgram,
} from "./completion.js";
import { ReservePayoutTxError } from "./errors.js";
import { selectFeeInputProgram } from "./inputs.js";
import type { SettleWithdrawalsBatchLayout } from "./layout.js";
import * as SDK from "./primitives.js";
import {
  attachIfMissing,
  mergeReferenceScripts,
  referenceInputs,
  resolveReferenceScriptsProgram,
} from "./references.js";
import { prepareHistoryRetirementBatch } from "./segments.js";

/**
 * Retires 1..N finalized withdrawals (mixed valid `DirectPayout` and invalid
 * `RefundInvalid`) across arbitrary blocks and segments in one atomic L1 tx.
 * When total deficit > 0, draws directly from `reserve_addr` via withdraw-zero
 * `reserve_observer` (`DirectWithdrawal`), placing reserve change output(s) at
 * the front of `tx.outputs` to minimize `drop_8x` hops on chain.
 */
export const buildSettleWithdrawalsBatchTxProgram = (
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  config: SettleWithdrawalsBatchConfig,
): Effect.Effect<
  BuiltReservePayoutTx<SettleWithdrawalsBatchLayout>,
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
          "Withdrawal",
          config.items,
          (item) => item.withdrawal,
          { confirmedRefInput: config.confirmedRefInput, nowMs: config.nowMs },
        ),
      catch: (cause) =>
        new ReservePayoutTxError({
          message:
            "Failed to resolve authenticated withdrawal batch for settlement",
          cause,
        }),
    });

    const history = prepared.history;
    const { fundsPlans, normalizedDeficit, needsReserve } = planWithdrawalBatch(
      network,
      prepared.orderedItems,
    );
    const { selectedReserveInputs, reserveChangeOutputs } =
      yield* resolveReserveSelectionProgram(
        lucid,
        contracts,
        config,
        normalizedDeficit,
        needsReserve,
      );

    const historyInputs: UTxO[] = [
      ...prepared.segments.map((s) => s.predecessor.utxo),
      ...prepared.orderedItems.map((item) => item.event.utxo),
    ];
    const allProtocolInputs: UTxO[] = [
      ...historyInputs,
      ...selectedReserveInputs,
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
            message:
              "Failed to select fee input for withdrawal settlement batch",
            cause,
          }),
      ),
    );

    const resolvedRefs = yield* resolveReferenceScriptsProgram(
      lucid,
      config.referenceScriptsAddress,
      [
        { name: "withdrawal spending", script: history.list.spendingScript },
        {
          name: "withdrawal history retirement",
          script: history.retirement.withdrawalScript,
        },
        ...(needsReserve
          ? [
              {
                name: "reserve spending",
                script: contracts.reserve.spendingScript,
              },
              {
                name: "reserve observer",
                script: contracts.reserve.withdrawalScript,
              },
            ]
          : []),
      ],
      contracts.referenceScriptAuth,
      config.referenceScripts,
    ).pipe(
      Effect.mapError(
        (cause) =>
          new ReservePayoutTxError({
            message:
              "Failed to resolve reference scripts for withdrawal settlement batch",
            cause,
          }),
      ),
    );
    const refs = mergeReferenceScripts(config.referenceScripts, resolvedRefs);
    const listScriptRef = refs.historyList ?? refs.withdrawalSpending;
    const retirementScriptRef = refs.historyRetirement;
    const listRewardAddress = scriptRewardAddress(
      network,
      history.list.withdrawalScript,
    );
    const retirementRewardAddress = scriptRewardAddress(
      network,
      history.retirement.withdrawalScript,
    );
    const reserveObserverRewardAddress = scriptRewardAddress(
      network,
      contracts.reserve.withdrawalScript,
    );
    const burnAssets = buildBurnAssets(
      history.list.policyId,
      prepared.orderedItems,
    );

    let resolvedLayout: SettleWithdrawalsBatchLayout | undefined;

    const resolveLayout = memoizeLayoutPerPass(
      (ctx: RedeemerContext): SettleWithdrawalsBatchLayout => {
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
          "withdrawal",
        );
        const reserveOutputIndices = reserveChangeOutputs.map(
          (changeAssets, idx) =>
            claimReserveOutputIndex(
              ctx.outputs,
              usedOutputs,
              contracts.reserve.spendingScriptAddress,
              changeAssets,
              `reserve change output #${idx}`,
            ),
        );

        const fundsOutputIndices: bigint[] = [];
        const items: EventHistoryWithdrawalRetirementItem[] =
          prepared.orderedItems.map((item, idx) => {
            const plan = fundsPlans[idx]!;
            const fundsOutputIndex = claimOutputWithCardanoDatumIndex(
              ctx.outputs,
              usedOutputs,
              plan.address,
              plan.datumCbor,
              plan.assets,
              `withdrawal funds output #${idx}`,
            );
            fundsOutputIndices.push(fundsOutputIndex);
            const settlementRefIndex = refIdx(
              item.settlement,
              `withdrawal settlement reference input #${idx}`,
            );
            const externalRefIndex =
              item.retainedRef === undefined
                ? null
                : refIdx(
                    item.retainedRef,
                    `withdrawal external payload reference input #${idx}`,
                  );
            return {
              funds_output_index: fundsOutputIndex,
              settlement_reference_index: settlementRefIndex,
              external_reference_index: externalRefIndex,
              membership: {
                phas_root: item.request.membershipProof.phas_root,
                count: item.request.membershipProof.count,
                proof: item.request.membershipProof.proof,
              },
              purpose: plan.purpose,
            };
          });

        const action: EventHistoryBatchAction = {
          SettleWithdrawals: {
            confirmed_reference_index: confirmedRefInputIndex,
            segments,
            items,
          },
        };
        const layout: SettleWithdrawalsBatchLayout = {
          hubRefInputIndex,
          confirmedRefInputIndex,
          fundsOutputIndices,
          reserveOutputIndices,
          segments,
          action,
          burnRedeemerIndex: requireMintRedeemerIndex(
            ctx,
            history.list.policyId,
            "withdrawal burn mint redeemer",
          ),
          retirementWithdrawalRedeemerIndex: requireWithdrawalRedeemerIndex(
            ctx,
            retirementRewardAddress,
            "withdrawal retirement withdrawal redeemer",
          ),
          listWithdrawalRedeemerIndex: requireWithdrawalRedeemerIndex(
            ctx,
            listRewardAddress,
            "withdrawal list withdrawal redeemer",
          ),
          reserveObserverWithdrawalRedeemerIndex: needsReserve
            ? requireWithdrawalRedeemerIndex(
                ctx,
                reserveObserverRewardAddress,
                "reserve observer withdrawal redeemer",
              )
            : null,
        };
        resolvedLayout = layout;
        return layout;
      },
    );

    const burnRedeemer = makeBurnRedeemer(
      history.list.policyId,
      "withdrawal burn",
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
    const reserveObserverRedeemer: BuildTxWithRedeemer = (ctx) => {
      const layout = resolveLayout(ctx);
      return Data.to(
        {
          DirectWithdrawal: {
            hub_ref_input_index: layout.hubRefInputIndex,
            authorized_deficit: assetsToValue(normalizedDeficit),
            reserve_output_indices: [...layout.reserveOutputIndices],
          },
        },
        SDK.ReserveObserverRedeemer,
      );
    };

    const refInputs = referenceInputs(hub, [
      prepared.confirmed,
      ...prepared.uniqueSettlementRefs,
      ...prepared.uniqueExternalRefs,
      listScriptRef,
      retirementScriptRef,
      ...(needsReserve ? [refs.reserveSpending, refs.reserveObserver] : []),
    ]);

    return yield* completeWithFinalLayoutProgram({
      label: "settle withdrawals batch",
      lucid,
      walletInputExclusions: allProtocolInputs,
      walletInputs: config.walletInputs,
      makeTx: () => {
        let tx = lucid
          .newTx()
          .readFrom([...refInputs])
          .collectFrom([feeInput]);
        tx = collectHistoryInputs(tx, historyInputs, "withdrawal history");
        tx = tx
          .mintAssets(burnAssets, burnRedeemer)
          .withdraw(listRewardAddress, 0n, listWithdrawRedeemer)
          .withdraw(retirementRewardAddress, 0n, retirementRedeemer);

        if (needsReserve) {
          tx = tx
            .collectFrom([...selectedReserveInputs], Data.void())
            .withdraw(
              reserveObserverRewardAddress,
              0n,
              reserveObserverRedeemer,
            );
        }

        for (const changeAssets of reserveChangeOutputs) {
          tx = tx.pay.ToAddress(
            contracts.reserve.spendingScriptAddress,
            changeAssets,
          );
        }
        for (const seg of prepared.segments) {
          tx = tx.pay.ToContract(
            history.list.spendingScriptAddress,
            { kind: "inline", value: seg.continuedCbor },
            seg.predecessor.utxo.assets,
          );
        }
        for (const plan of fundsPlans) {
          tx = payToAddressWithCardanoDatum(
            tx,
            plan.address,
            plan.datumCbor,
            plan.assets,
          );
        }
        tx = attachIfMissing(tx, history.list.spendingScript, listScriptRef);
        tx = attachIfMissing(
          tx,
          history.retirement.withdrawalScript,
          retirementScriptRef,
        );
        if (needsReserve) {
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
        }
        return tx.validFrom(prepared.validFrom).validTo(prepared.validTo);
      },
      resolveLayout: () =>
        requireResolvedLayout(resolvedLayout, "settle withdrawals batch"),
    });
  });

/** Convenience single valid withdrawal direct-settlement wrapper. */
export const buildSettleWithdrawalTxProgram = (
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  config: SettleWithdrawalConfig,
): Effect.Effect<
  BuiltReservePayoutTx<SettleWithdrawalsBatchLayout>,
  ReservePayoutTxError
> =>
  buildSettleWithdrawalsBatchTxProgram(lucid, contracts, {
    ...config,
    items: [
      {
        kind: "direct_payout",
        withdrawal: config.withdrawal,
        settlementRefInput: config.settlementRefInput,
        membershipProof: config.membershipProof,
      },
    ],
  });

/** Convenience single invalid withdrawal refund wrapper. */
export const buildRefundInvalidWithdrawalTxProgram = (
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  config: RefundInvalidWithdrawalConfig,
): Effect.Effect<
  BuiltReservePayoutTx<SettleWithdrawalsBatchLayout>,
  ReservePayoutTxError
> =>
  buildSettleWithdrawalsBatchTxProgram(lucid, contracts, {
    ...config,
    items: [
      {
        kind: "refund_invalid",
        withdrawal: config.withdrawal,
        settlementRefInput: config.settlementRefInput,
        membershipProof: config.membershipProof,
        validityOverride: config.validityOverride,
      },
    ],
  });
