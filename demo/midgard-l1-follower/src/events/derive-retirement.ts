/**
 * Derives per-order retirement reason and observer witness from a qualifying
 * transaction's zero-withdrawal retirement observer redeemer, resolved once
 * per `(tx, list)` batch so N-order retirements cost O(N) instead of O(N^2).
 */
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import { Constr, Data } from "@lucid-evolution/lucid";

import { sortRedeemers } from "../codec.js";
import type {
  OutRef,
  RedeemerSummary,
  TxSummary,
  WithdrawalSummary,
} from "../types.js";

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

type DecodedRetirementAction =
  | Readonly<{ kind: "absorbed" }>
  | Readonly<{
      kind: "settle_withdrawals";
      removedInputIndices: readonly (readonly bigint[])[];
      itemReasons: readonly RetirementReason[];
    }>;

const decodeRemovalSegmentIndices = (segment: Data): readonly bigint[] => {
  if (!(segment instanceof Constr) || segment.index !== 0)
    throw new Error("RemovalSegment must be Constr 0");
  const removed = segment.fields[2];
  if (!Array.isArray(removed))
    throw new Error("RemovalSegment.removed_input_indices must be a list");
  return removed.map((entry) => {
    if (typeof entry !== "bigint")
      throw new Error("RemovalSegment input index must be an integer");
    return entry;
  });
};

const decodeWithdrawalItemReason = (item: Data): RetirementReason => {
  if (!(item instanceof Constr) || item.index !== 0 || item.fields.length < 5)
    throw new Error(
      "WithdrawalRetirementItem must be Constr 0 with at least 5 fields",
    );
  const purpose = item.fields[4];
  if (!(purpose instanceof Constr))
    throw new Error("WithdrawalRetirementItem.purpose must be a Constr");
  if (purpose.index === 0 && purpose.fields.length === 0) return "settled";
  if (purpose.index === 1 && purpose.fields.length >= 1) return "refunded";
  throw new Error("Unknown WithdrawalPurpose constructor");
};

/**
 * Decodes `EventHistoryRetirementArgs { hub_reference_index, action }`
 * positionally from raw Plutus Data so extra trailing fields admitted by
 * on-chain positional readers never fail schema decoding or drop follower
 * retirement reasons.
 */
const decodeRetirementAction = (
  redeemerHex: string,
): DecodedRetirementAction => {
  const args = Data.from(redeemerHex);
  if (
    !(args instanceof Constr) ||
    args.index !== 0 ||
    args.fields.length < 2 ||
    typeof args.fields[0] !== "bigint"
  )
    throw new Error(
      "EventHistoryRetirementArgs must be Constr 0 [Int, Action, ...]",
    );
  const action = args.fields[1];
  if (!(action instanceof Constr) || action.fields.length < 4)
    throw new Error(
      "EventHistoryBatchAction must be a Constr with at least 4 fields",
    );
  if (action.index === 0) return { kind: "absorbed" };
  if (action.index !== 1)
    throw new Error(
      `Unknown EventHistoryBatchAction tag ${action.index.toString()}`,
    );
  const segments = action.fields[1];
  const items = action.fields[2];
  if (!Array.isArray(segments) || !Array.isArray(items))
    throw new Error("SettleWithdrawals segments and items must be lists");
  return {
    kind: "settle_withdrawals",
    removedInputIndices: segments.map(decodeRemovalSegmentIndices),
    itemReasons: items.map(decodeWithdrawalItemReason),
  };
};

/**
 * Resolves the retirement observer's redeemer once per `(tx, list)` and returns
 * an O(1) lookup of per-order retirement evidence by spent order `OutRef`.
 */
export const resolveTxRetirementEvidence = (
  tx: TxSummary,
  list: Readonly<{ retirementScriptHash: string }>,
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
    const decoded = decodeRetirementAction(redeemerHex);
    if (decoded.kind === "absorbed") {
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
    for (const removedIndices of decoded.removedInputIndices) {
      for (const removedInputIndex of removedIndices) {
        const input = sortedInputs[Number(removedInputIndex)];
        const reason = decoded.itemReasons[itemIdx];
        itemIdx += 1;
        if (input !== undefined && reason !== undefined) {
          reasonByOutRef.set(outRefKey(input), reason);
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
