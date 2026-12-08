/**
 * Derives per-order retirement reason and observer witness from a qualifying
 * transaction's zero-withdrawal retirement observer redeemer, resolved once
 * per `(tx, list)` batch so N-order retirements cost O(N) instead of O(N^2).
 */
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Data } from "@lucid-evolution/lucid";

import { sortRedeemers } from "../codec.js";
import type {
  OutRef,
  RedeemerSummary,
  TxSummary,
  WithdrawalSummary,
} from "../types.js";
import type { EventListConfig } from "./config.js";

export type RetirementReason = "absorbed" | "settled" | "refunded";

export type RetirementEvidence = Readonly<{
  reason: RetirementReason | null;
  observerRedeemerIndex: number | null;
  witnessCbor: Buffer | null;
}>;

const hex = (bytes: Buffer): string => bytes.toString("hex");
const outRefKey = (ref: OutRef): string => `${hex(ref.txHash)}#${ref.index}`;

/** Ledger order of reward accounts: network, script before key, then hash. */
const compareRewardAccounts = (a: Buffer, b: Buffer): number => {
  const network = ((a[0] ?? 0) & 0x0f) - ((b[0] ?? 0) & 0x0f);
  if (network !== 0) return network;
  const script = (((b[0] ?? 0) >> 4) & 1) - (((a[0] ?? 0) >> 4) & 1);
  if (script !== 0) return script;
  return Buffer.compare(a.subarray(1), b.subarray(1));
};

/** The redeemer of the zero withdrawal from `scriptHash` on `networkId`, if exactly one. */
const zeroWithdrawalRedeemer = (
  tx: Pick<TxSummary, "withdrawals" | "redeemers">,
  scriptHash: string,
  networkId: number,
): Readonly<{ redeemer: RedeemerSummary; ordinal: number }> | null => {
  const account = Buffer.concat([
    Buffer.of(0xf0 | networkId),
    Buffer.from(scriptHash, "hex"),
  ]);
  const sorted: WithdrawalSummary[] = [...tx.withdrawals].sort((a, b) =>
    compareRewardAccounts(a.rewardAccount, b.rewardAccount),
  );
  const index = sorted.findIndex((w) => w.rewardAccount.equals(account));
  if (index < 0 || sorted[index]!.amount !== 0n) return null;
  const ordered = sortRedeemers(tx.redeemers);
  const ordinal = ordered.findIndex(
    (r) => r.purpose === "reward" && r.index === index,
  );
  return ordinal < 0 ? null : { redeemer: ordered[ordinal]!, ordinal };
};

const compareInputs = (a: OutRef, b: OutRef): number => {
  const hashOrder = Buffer.compare(a.txHash, b.txHash);
  return hashOrder !== 0 ? hashOrder : a.index - b.index;
};

/**
 * Resolves the retirement observer's redeemer once per `(tx, list)` and returns
 * an O(1) lookup of per-order retirement evidence by spent order `OutRef`.
 */
export const resolveTxRetirementEvidence = (
  tx: TxSummary,
  list: EventListConfig,
  networkId: number,
): ((spentOrderOutRef: OutRef) => RetirementEvidence) => {
  const observed = zeroWithdrawalRedeemer(
    tx,
    list.retirementScriptHash,
    networkId,
  );
  if (observed === null) {
    const empty: RetirementEvidence = {
      reason: null,
      observerRedeemerIndex: null,
      witnessCbor: null,
    };
    return () => empty;
  }
  try {
    const redeemerHex = hex(observed.redeemer.data);
    // Field 1 of `EventHistoryRetirementArgs { hub_reference_index, action }`.
    const witnessCbor = Buffer.from(
      plutusConstrFieldCbor(redeemerHex, [1]),
      "hex",
    );
    const { action } = Data.from(
      redeemerHex,
      SDKUsers.EventHistoryRetirementArgs,
    );
    if ("AbsorbDeposits" in action) {
      const absorbed: RetirementEvidence = {
        reason: "absorbed",
        observerRedeemerIndex: observed.ordinal,
        witnessCbor,
      };
      return () => absorbed;
    }
    const sortedInputs = [...tx.inputs].sort(compareInputs);
    const reasonByOutRef = new Map<string, RetirementReason>();
    let itemIdx = 0;
    for (const segment of action.SettleWithdrawals.segments) {
      for (const removedInputIndex of segment.removed_input_indices) {
        const input = sortedInputs[Number(removedInputIndex)];
        const item = action.SettleWithdrawals.items[itemIdx];
        itemIdx += 1;
        if (input !== undefined && item !== undefined) {
          reasonByOutRef.set(
            outRefKey(input),
            item.purpose === "DirectPayout" ? "settled" : "refunded",
          );
        }
      }
    }
    return (spentOrderOutRef) => ({
      reason: reasonByOutRef.get(outRefKey(spentOrderOutRef)) ?? null,
      observerRedeemerIndex: observed.ordinal,
      witnessCbor,
    });
  } catch {
    const unreadable: RetirementEvidence = {
      reason: null,
      observerRedeemerIndex: observed.ordinal,
      witnessCbor: null,
    };
    return () => unreadable;
  }
};
