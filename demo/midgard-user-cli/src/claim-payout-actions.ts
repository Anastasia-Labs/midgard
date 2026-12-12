/**
 * L1 transaction execution steps for `midgard-user claim-payout`:
 * reference-script resolution, automatic targeted deposit absorption, reactive
 * reserve consolidation, and atomic 1-tx withdrawal settlement / refund.
 */
import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  type Assets,
  type LucidEvolution,
  type OutRef,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type InvalidWithdrawalValidity } from "./claim-payout-files.js";
import { type PayoutDeployment } from "./manifest.js";
import { refuse } from "./options.js";

const MAX_ABSORB_STEPS = 8;
const MAX_ABSORB_DEPOSITS_PER_BATCH = 16;
const MAX_CONSOLIDATION_STEPS = 8;

export const assetsToStrings = (
  assets: Readonly<Record<string, bigint>>,
): Record<string, string> =>
  Object.fromEntries(
    Object.entries(assets)
      .filter(([, qty]) => qty > 0n)
      .map(([unit, qty]) => [unit, qty.toString()]),
  );

export type ClaimReferenceScriptSets = Readonly<{
  depositRefs: SDKUsers.ReservePayoutReferenceScripts;
  withdrawalRefs: SDKUsers.ReservePayoutReferenceScripts;
  reserveRefs: SDKUsers.ReservePayoutReferenceScripts;
}>;

/**
 * Resolves all 6 reference scripts in one batched `utxosByOutRef` RPC and
 * partitions them per role so deposit and withdrawal retirement scripts never
 * collide on SDK key `historyRetirement`.
 */
export const resolveClaimReferenceScripts = async (
  lucid: LucidEvolution,
  deployment: PayoutDeployment,
): Promise<ClaimReferenceScriptSets> => {
  const refOutRefs = deployment.referenceScriptOutRefs;
  const requested = [
    refOutRefs.depositSpending,
    refOutRefs.depositHistoryRetirement,
    refOutRefs.withdrawalSpending,
    refOutRefs.withdrawalHistoryRetirement,
    refOutRefs.reserveSpending,
    refOutRefs.reserveObserver,
  ].filter((ref): ref is OutRef => ref !== undefined);
  const byKey = new Map<string, UTxO>();
  if (requested.length > 0) {
    const fetched = await lucid.utxosByOutRef(requested);
    for (const utxo of fetched) {
      if (utxo.scriptRef != null) byKey.set(outRefLabel(utxo), utxo);
    }
  }
  const pick = (outRef: OutRef | undefined): UTxO | undefined =>
    outRef === undefined ? undefined : byKey.get(outRefLabel(outRef));

  const depositSpendingRef = pick(refOutRefs.depositSpending);
  const depositHistoryRetirementRef = pick(refOutRefs.depositHistoryRetirement);
  const withdrawalSpendingRef = pick(refOutRefs.withdrawalSpending);
  const withdrawalHistoryRetirementRef = pick(
    refOutRefs.withdrawalHistoryRetirement,
  );
  const reserveSpendingRef = pick(refOutRefs.reserveSpending);
  const reserveObserverRef = pick(refOutRefs.reserveObserver);

  return {
    depositRefs: {
      ...(depositSpendingRef ? { depositSpending: depositSpendingRef } : {}),
      ...(depositHistoryRetirementRef
        ? { historyRetirement: depositHistoryRetirementRef }
        : {}),
    },
    withdrawalRefs: {
      ...(withdrawalSpendingRef
        ? { withdrawalSpending: withdrawalSpendingRef }
        : {}),
      ...(withdrawalHistoryRetirementRef
        ? { historyRetirement: withdrawalHistoryRetirementRef }
        : {}),
      ...(reserveSpendingRef ? { reserveSpending: reserveSpendingRef } : {}),
      ...(reserveObserverRef ? { reserveObserver: reserveObserverRef } : {}),
    },
    reserveRefs: {
      ...(reserveSpendingRef ? { reserveSpending: reserveSpendingRef } : {}),
      ...(reserveObserverRef ? { reserveObserver: reserveObserverRef } : {}),
    },
  };
};

export const ensureReserveReadyForDeficit = async (input: {
  readonly lucid: LucidEvolution;
  readonly deployment: PayoutDeployment;
  readonly eventHistory: SDKUsers.EventHistoryContractPair;
  readonly contracts: SDKCore.MidgardValidators;
  readonly deficit: Assets;
  readonly coinsPerUtxoByte: bigint;
  readonly now: () => number;
  readonly confirmedRefInput: UTxO;
  readonly confirmedStateEndTime: bigint;
  readonly refs: ClaimReferenceScriptSets;
}): Promise<
  Readonly<{
    absorbedDepositTxHashes: readonly string[];
    consolidationTxHashes: readonly string[];
  }>
> => {
  const {
    lucid,
    deployment,
    eventHistory,
    contracts,
    deficit,
    coinsPerUtxoByte,
    now,
    confirmedRefInput,
    confirmedStateEndTime,
    refs,
  } = input;
  const absorbedDepositTxHashes: string[] = [];
  const consolidationTxHashes: string[] = [];

  const readReserveSelection = async () => {
    const reserveUtxos = await lucid.utxosAt(
      deployment.reserve.spendingScriptAddress,
    );
    const selection = SDKUsers.selectReserveFundingInputs(
      reserveUtxos,
      deficit,
      coinsPerUtxoByte,
    );
    return { reserveUtxos, selection };
  };

  let state = await readReserveSelection();

  for (
    let step = 0;
    step < MAX_ABSORB_STEPS &&
    !state.selection.ok &&
    state.selection.reason === "insufficient_assets";
    step += 1
  ) {
    const missing = state.selection.missingAssets;
    const depositHistory = eventHistory.deposit;
    const depositOrders = await Effect.runPromise(
      SDKUsers.fetchDepositUTxOsProgram(lucid, {
        policyId: depositHistory.list.policyId,
        address: depositHistory.list.spendingScriptAddress,
        retentionAddress: depositHistory.retention.spendingScriptAddress,
        inlineLimitBytes: depositHistory.recipe.inlineLimitBytes,
      }),
    );
    const remaining: Record<string, bigint> = Object.fromEntries(
      Object.entries(missing).filter(([, qty]) => qty > 0n),
    );
    const selectedDeposits: SDKUsers.DepositUTxO[] = [];
    for (const deposit of depositOrders) {
      if (selectedDeposits.length >= MAX_ABSORB_DEPOSITS_PER_BATCH) break;
      if (deposit.facts.inclusion_time > confirmedStateEndTime) continue;
      let contributes = false;
      for (const [unit, need] of Object.entries(remaining)) {
        if (need <= 0n) continue;
        const avail = deposit.originalAssets[unit] ?? 0n;
        if (avail > 0n) {
          contributes = true;
          remaining[unit] = avail >= need ? 0n : need - avail;
        }
      }
      if (!contributes) continue;
      selectedDeposits.push(deposit);
      if (Object.values(remaining).every((need) => need <= 0n)) break;
    }
    if (selectedDeposits.length === 0) {
      return refuse(
        `Reserve lacks required withdrawal assets (${JSON.stringify(assetsToStrings(missing))}) and no confirmed contributing deposit (inclusion_time <= ConfirmedState.end_time) was found to absorb.`,
      );
    }
    let builtAbsorb:
      | SDKUsers.BuiltReservePayoutTx<SDKUsers.AbsorbDepositsBatchLayout>
      | undefined;
    let absorbSize = selectedDeposits.length;
    for (;;) {
      const attempt = await Effect.runPromise(
        Effect.either(
          SDKUsers.buildAbsorbDepositsBatchTxProgram(lucid, contracts, {
            deposits: selectedDeposits.slice(0, absorbSize),
            confirmedRefInput,
            nowMs: now(),
            referenceScripts: refs.depositRefs,
          }),
        ),
      );
      if (attempt._tag === "Right") {
        builtAbsorb = attempt.right;
        break;
      }
      if (absorbSize <= 1) throw attempt.left;
      absorbSize = Math.max(1, Math.floor(absorbSize / 2));
    }
    const signedAbsorb = await builtAbsorb.tx.sign.withWallet().complete();
    const absorbHash = await signedAbsorb.submit();
    await lucid.awaitTx(absorbHash);
    absorbedDepositTxHashes.push(absorbHash);
    state = await readReserveSelection();
  }

  for (
    let step = 0;
    step < MAX_CONSOLIDATION_STEPS && !state.selection.ok;
    step += 1
  ) {
    if (state.selection.reason === "insufficient_assets") {
      return refuse(
        `Reserve still lacks required withdrawal assets after deposit absorption: ${JSON.stringify(assetsToStrings(state.selection.missingAssets))}.`,
      );
    }
    const priorityUnits = Object.keys(deficit).filter(
      (unit) => unit !== "lovelace",
    );
    const plan = SDKUsers.planReserveConsolidation(
      state.reserveUtxos,
      coinsPerUtxoByte,
      priorityUnits.length > 0 ? { priorityUnits } : undefined,
    );
    if (!plan) {
      return refuse(
        "Reserve UTxOs are fragmented for DirectWithdrawal, but no valid ConsolidateReserve compaction plan could be built.",
      );
    }
    const floor = plan.kind === "split_overpacked" ? plan.inputs.length : 2;
    let builtConsolidate:
      | SDKUsers.BuiltReservePayoutTx<SDKUsers.ConsolidateReserveLayout>
      | undefined;
    let size = plan.inputs.length;
    for (;;) {
      const slice = plan.inputs.slice(0, size);
      const outputs =
        size === plan.inputs.length
          ? plan.outputs
          : [SDKUsers.compactedReserveOutput(slice, coinsPerUtxoByte).output];
      const attempt = await Effect.runPromise(
        Effect.either(
          SDKUsers.buildConsolidateReserveTxProgram(lucid, contracts, {
            reserveInputs: slice,
            reserveOutputs: outputs,
            referenceScripts: refs.reserveRefs,
          }),
        ),
      );
      if (attempt._tag === "Right") {
        builtConsolidate = attempt.right;
        break;
      }
      if (size <= floor) throw attempt.left;
      size = Math.max(floor, Math.floor(size / 2));
    }
    const signedConsolidate = await builtConsolidate.tx.sign
      .withWallet()
      .complete();
    const consolidateHash = await signedConsolidate.submit();
    await lucid.awaitTx(consolidateHash);
    consolidationTxHashes.push(consolidateHash);
    state = await readReserveSelection();
  }

  if (!state.selection.ok) {
    return refuse(
      `Reserve could not be made spendable for DirectWithdrawal within ${MAX_CONSOLIDATION_STEPS} consolidation step(s) (reason=${state.selection.reason}).`,
    );
  }

  return { absorbedDepositTxHashes, consolidationTxHashes };
};

export const submitWithdrawalSettlementTx = async (input: {
  readonly lucid: LucidEvolution;
  readonly contracts: SDKCore.MidgardValidators;
  readonly withdrawal: SDKUsers.WithdrawalUTxO;
  readonly confirmedRefInput: UTxO;
  readonly blockProof: SDKCore.EventBlockProof;
  readonly membershipProof: SDKCore.RawRootMembershipProof;
  readonly nowMs: number;
  readonly validityOverride?: InvalidWithdrawalValidity;
  readonly withdrawalRefs: SDKUsers.ReservePayoutReferenceScripts;
}): Promise<string> => {
  const built = await Effect.runPromise(
    input.validityOverride !== undefined
      ? SDKUsers.buildRefundInvalidWithdrawalTxProgram(
          input.lucid,
          input.contracts,
          {
            withdrawal: input.withdrawal,
            confirmedRefInput: input.confirmedRefInput,
            blockProof: input.blockProof,
            membershipProof: input.membershipProof,
            nowMs: input.nowMs,
            validityOverride: input.validityOverride,
            referenceScripts: input.withdrawalRefs,
          },
        )
      : SDKUsers.buildSettleWithdrawalTxProgram(input.lucid, input.contracts, {
          withdrawal: input.withdrawal,
          confirmedRefInput: input.confirmedRefInput,
          blockProof: input.blockProof,
          membershipProof: input.membershipProof,
          nowMs: input.nowMs,
          referenceScripts: input.withdrawalRefs,
        }),
  );
  const signed = await built.tx.sign.withWallet().complete();
  const txHash = await signed.submit();
  await input.lucid.awaitTx(txHash);
  return txHash;
};
