import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import type { Assets, UTxO } from "@lucid-evolution/lucid";

import {
  SETTLEMENT_MAX_DEPOSITS_PER_BATCH,
  SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH,
} from "./settlement.types.js";

export type ReadyWithdrawalCandidate = Readonly<{
  withdrawal: SDKUsers.WithdrawalUTxO;
  kind: "direct_payout" | "refund_invalid";
  validityOverride?: Exclude<SDKCore.WithdrawalValidity, "WithdrawalIsValid">;
  blockProof: SDKCore.EventBlockProof;
  membershipProof: SDKCore.RawRootMembershipProof;
  deficit: Assets;
}>;

export type PlannedSettlementAction =
  | Readonly<{ kind: "idle" }>
  | Readonly<{
      kind: "settle_withdrawals";
      items: readonly ReadyWithdrawalCandidate[];
      reserveInputs: readonly UTxO[];
      reserveChangeOutputs: readonly Assets[];
    }>
  | Readonly<{
      kind: "absorb_deposits";
      deposits: readonly SDKUsers.DepositUTxO[];
      reason: "targeted_for_withdrawal" | "batch_absorb";
    }>
  | Readonly<{
      kind: "consolidate_reserve";
      inputs: readonly UTxO[];
      outputs: readonly Assets[];
      reason: "dust_compaction" | "overpacked_split";
    }>;

const compareCodeUnits = (a: string, b: string): number =>
  a < b ? -1 : a > b ? 1 : 0;

/** Canonical non-ADA asset signature so homogeneous deposits batch cleanly
 * (pure-ADA together, identical native-token deposits together) without mixing
 * unrelated tokens into shared reserve UTxOs. */
const depositAssetSignature = (assets: Assets): string =>
  Object.entries(assets)
    .filter(([unit, qty]) => unit !== "lovelace" && qty > 0n)
    .map(([unit]) => unit)
    .sort(compareCodeUnits)
    .join(",");

const countExtraNonMissingTokens = (
  assets: Assets,
  missing: Assets,
): number => {
  let extra = 0;
  for (const [unit, qty] of Object.entries(assets)) {
    if (unit !== "lovelace" && qty > 0n && (missing[unit] ?? 0n) <= 0n) {
      extra += 1;
    }
  }
  return extra;
};

const sumAssets = (list: readonly Assets[]): Assets =>
  list.reduce<Assets>((acc, item) => SDKUsers.addAssets(acc, item), {});

const computeMissingAssets = (deficit: Assets, available: Assets): Assets => {
  const missing: Assets = {};
  for (const [unit, needed] of Object.entries(deficit)) {
    if (needed <= 0n) continue;
    const have = available[unit] ?? 0n;
    if (needed > have) missing[unit] = needed - have;
  }
  return missing;
};

const depositContributionScore = (
  deposit: SDKUsers.DepositUTxO,
  missing: Assets,
): bigint => {
  let score = 0n;
  for (const [unit, needed] of Object.entries(missing)) {
    if (needed <= 0n) continue;
    const held = deposit.originalAssets[unit] ?? 0n;
    if (held <= 0n) continue;
    score +=
      unit === "lovelace"
        ? held < needed
          ? held
          : needed
        : (held < needed ? held : needed) * 1_000_000_000n;
  }
  return score;
};

const packDepositBatch = (
  orderedDeposits: readonly SDKUsers.DepositUTxO[],
  maxCount: number,
  stopWhenCovered?: Assets,
): readonly SDKUsers.DepositUTxO[] => {
  const selected: SDKUsers.DepositUTxO[] = [];
  let combined: Assets = {};
  let remaining = stopWhenCovered;
  for (const deposit of orderedDeposits) {
    if (selected.length >= maxCount) break;
    if (
      remaining !== undefined &&
      !SDKUsers.hasNonZeroAssetQuantity(remaining)
    ) {
      break;
    }
    const nextCombined = SDKUsers.addAssets(combined, deposit.originalAssets);
    if (
      selected.length > 0 &&
      SDKUsers.reserveValueCborBytes(nextCombined) >
        SDKCore.RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES
    ) {
      continue;
    }
    selected.push(deposit);
    combined = nextCombined;
    if (remaining !== undefined) {
      remaining = computeMissingAssets(remaining, deposit.originalAssets);
    }
  }
  return selected;
};

/**
 * Selects one homogeneous batch of deposits for idle `AbsorbDeposits`:
 * groups deposits by non-ADA asset signature (`""` for pure-ADA), picks the
 * largest group (breaking ties by total lovelace, then earliest `assetName`),
 * and packs up to `maxCount` deposits `<= 2,400 B`.
 */
const selectHomogeneousDepositBatch = (
  liveReadyDeposits: readonly SDKUsers.DepositUTxO[],
  maxCount: number,
): readonly SDKUsers.DepositUTxO[] => {
  const groups = new Map<string, SDKUsers.DepositUTxO[]>();
  for (const deposit of liveReadyDeposits) {
    const sig = depositAssetSignature(deposit.originalAssets);
    const list = groups.get(sig);
    if (list !== undefined) list.push(deposit);
    else groups.set(sig, [deposit]);
  }
  const rankedGroups = [...groups.values()].map((members) => {
    const sorted = [...members].sort((a, b) => {
      const lovelaceA = a.originalAssets.lovelace ?? 0n;
      const lovelaceB = b.originalAssets.lovelace ?? 0n;
      if (lovelaceA !== lovelaceB) return lovelaceA > lovelaceB ? -1 : 1;
      return compareCodeUnits(a.assetName, b.assetName);
    });
    const totalLovelace = sorted.reduce(
      (acc, d) => acc + (d.originalAssets.lovelace ?? 0n),
      0n,
    );
    return {
      sorted,
      count: sorted.length,
      totalLovelace,
      firstAssetName: sorted[0]!.assetName,
    };
  });
  rankedGroups.sort((a, b) => {
    if (a.count !== b.count) return b.count - a.count;
    if (a.totalLovelace !== b.totalLovelace) {
      return a.totalLovelace > b.totalLovelace ? -1 : 1;
    }
    return compareCodeUnits(a.firstAssetName, b.firstAssetName);
  });
  return packDepositBatch(rankedGroups[0]!.sorted, maxCount);
};

const selectLargestFundableSubset = (
  orderedWithdrawals: readonly ReadyWithdrawalCandidate[],
  spendableReserve: readonly UTxO[],
  coinsPerUtxoByte: bigint,
  maxBatch: number,
):
  | Readonly<{
      items: readonly ReadyWithdrawalCandidate[];
      reserveInputs: readonly UTxO[];
      reserveChangeOutputs: readonly Assets[];
    }>
  | undefined => {
  const chosen: ReadyWithdrawalCandidate[] = [];
  let chosenDeficit: Assets = {};
  let lastReserveInputs: readonly UTxO[] = [];
  let lastReserveChange: readonly Assets[] = [];

  for (const candidate of orderedWithdrawals) {
    if (chosen.length >= maxBatch) break;
    const trialDeficit = SDKUsers.normalizeAssets(
      SDKUsers.addAssets(chosenDeficit, candidate.deficit),
    );
    if (!SDKUsers.hasNonZeroAssetQuantity(trialDeficit)) {
      chosen.push(candidate);
      chosenDeficit = trialDeficit;
      continue;
    }
    const selection = SDKUsers.selectReserveFundingInputs(
      spendableReserve,
      trialDeficit,
      coinsPerUtxoByte,
    );
    if (!selection.ok) continue;
    chosen.push(candidate);
    chosenDeficit = trialDeficit;
    lastReserveInputs = selection.inputs;
    lastReserveChange = selection.changeOutputs;
  }

  if (chosen.length === 0) return undefined;
  return {
    items: chosen,
    reserveInputs: lastReserveInputs,
    reserveChangeOutputs: lastReserveChange,
  };
};

/**
 * Pure priority scheduler for stateless L1 settlement:
 * 1. Priority 1 (never starved): finalized withdrawals (valid & invalid), with
 *    reactive reserve consolidation (compact or split_overpacked only when a
 *    pending withdrawal needs it) or targeted clean deposit absorption.
 * 2. Priority 2 (only when 0 ready withdrawals exist): batch-absorb homogeneous
 *    confirmed deposits (pure-ADA together, matching native tokens together) up
 *    to `maxDepositsPerBatch` per tx (`<= 2,400 B` combined Value) without
 *    mixing unrelated tokens.
 */
export const planNextSettlementAction = ({
  readyWithdrawals,
  liveReadyDeposits,
  reserveUtxos,
  coinsPerUtxoByte,
  maxWithdrawalsPerBatch = SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH,
  maxDepositsPerBatch = SETTLEMENT_MAX_DEPOSITS_PER_BATCH,
}: Readonly<{
  readyWithdrawals: readonly ReadyWithdrawalCandidate[];
  liveReadyDeposits: readonly SDKUsers.DepositUTxO[];
  reserveUtxos: readonly UTxO[];
  coinsPerUtxoByte: bigint;
  maxWithdrawalsPerBatch?: number;
  maxDepositsPerBatch?: number;
}>): PlannedSettlementAction => {
  if (readyWithdrawals.length > 0) {
    const spendableReserve = reserveUtxos.filter(
      (u) => SDKUsers.reserveInputShapeRejection(u) === undefined,
    );
    const orderedWithdrawals = [...readyWithdrawals].sort((a, b) => {
      if (
        a.withdrawal.facts.inclusion_time !== b.withdrawal.facts.inclusion_time
      ) {
        return a.withdrawal.facts.inclusion_time <
          b.withdrawal.facts.inclusion_time
          ? -1
          : 1;
      }
      return compareCodeUnits(a.withdrawal.assetName, b.withdrawal.assetName);
    });
    const batch = orderedWithdrawals.slice(0, maxWithdrawalsPerBatch);
    const totalDeficit = SDKUsers.normalizeAssets(
      sumAssets(batch.map((item) => item.deficit)),
    );

    if (!SDKUsers.hasNonZeroAssetQuantity(totalDeficit)) {
      return {
        kind: "settle_withdrawals",
        items: batch,
        reserveInputs: [],
        reserveChangeOutputs: [],
      };
    }

    const selection = SDKUsers.selectReserveFundingInputs(
      spendableReserve,
      totalDeficit,
      coinsPerUtxoByte,
    );
    if (selection.ok) {
      return {
        kind: "settle_withdrawals",
        items: batch,
        reserveInputs: selection.inputs,
        reserveChangeOutputs: selection.changeOutputs,
      };
    }

    if (selection.reason === "needs_consolidation") {
      const priorityUnits = Object.keys(totalDeficit).filter(
        (unit) => unit !== "lovelace",
      );
      const consolidation = SDKUsers.planReserveConsolidation(
        spendableReserve,
        coinsPerUtxoByte,
        priorityUnits.length > 0 ? { priorityUnits } : undefined,
      );
      if (consolidation !== undefined) {
        return {
          kind: "consolidate_reserve",
          inputs: consolidation.inputs,
          outputs: consolidation.outputs,
          reason:
            consolidation.kind === "split_overpacked"
              ? "overpacked_split"
              : "dust_compaction",
        };
      }
    }

    if (selection.reason === "insufficient_assets") {
      const missing = selection.missingAssets;
      const missingOnlyAda = Object.keys(missing).every(
        (unit) => unit === "lovelace",
      );
      const contributingDeposits = liveReadyDeposits
        .map((deposit) => ({
          deposit,
          score: depositContributionScore(deposit, missing),
          extraTokens: countExtraNonMissingTokens(
            deposit.originalAssets,
            missing,
          ),
        }))
        .filter((entry) => entry.score > 0n)
        .sort((a, b) => {
          if (missingOnlyAda && a.extraTokens !== b.extraTokens) {
            return a.extraTokens - b.extraTokens;
          }
          if (a.score !== b.score) return a.score > b.score ? -1 : 1;
          if (a.extraTokens !== b.extraTokens) {
            return a.extraTokens - b.extraTokens;
          }
          const lovelaceA = a.deposit.originalAssets.lovelace ?? 0n;
          const lovelaceB = b.deposit.originalAssets.lovelace ?? 0n;
          if (lovelaceA !== lovelaceB) return lovelaceA > lovelaceB ? -1 : 1;
          return compareCodeUnits(a.deposit.assetName, b.deposit.assetName);
        })
        .map((entry) => entry.deposit);

      if (contributingDeposits.length > 0) {
        return {
          kind: "absorb_deposits",
          deposits: packDepositBatch(
            contributingDeposits,
            maxDepositsPerBatch,
            missing,
          ),
          reason: "targeted_for_withdrawal",
        };
      }
    }

    if (orderedWithdrawals.length <= 1) return { kind: "idle" };

    // Fall back to the largest subset of ready withdrawals fundable right now
    // (including invalid refunds) so one unfunded withdrawal never head-of-line blocks.
    const fundableSubset = selectLargestFundableSubset(
      orderedWithdrawals,
      spendableReserve,
      coinsPerUtxoByte,
      maxWithdrawalsPerBatch,
    );
    if (fundableSubset !== undefined) {
      return {
        kind: "settle_withdrawals",
        items: fundableSubset.items,
        reserveInputs: fundableSubset.reserveInputs,
        reserveChangeOutputs: fundableSubset.reserveChangeOutputs,
      };
    }

    return { kind: "idle" };
  }

  // Priority 2: homogeneous batched deposit absorption (only when 0 ready withdrawals exist).
  if (liveReadyDeposits.length > 0) {
    return {
      kind: "absorb_deposits",
      deposits: selectHomogeneousDepositBatch(
        liveReadyDeposits,
        maxDepositsPerBatch,
      ),
      reason: "batch_absorb",
    };
  }

  return { kind: "idle" };
};
