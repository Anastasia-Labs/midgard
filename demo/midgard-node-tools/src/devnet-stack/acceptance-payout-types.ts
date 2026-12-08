import type { Assets, Network } from "@lucid-evolution/lucid";
import type { ObservedL1TransactionAtPoint } from "mg-sequencer/l1-external/kupmios-history.l1-chain-point";

import type { WithdrawalRecord } from "./journey-values.js";

export type AcceptanceOutRef = Readonly<{
  txHash: string;
  outputIndex: number;
}>;
export type AcceptanceTransaction = Readonly<{
  txHash: string;
  inputs: readonly AcceptanceOutRef[];
  outputs: readonly ReturnType<
    typeof import("@lucid-evolution/lucid").coreToTxOutput
  >[];
  mint: Readonly<Assets>;
  policies: readonly string[];
  /** Reward script hashes in canonical Cardano Reward-redeemer index order (empty string for non-script entries). */
  withdrawals: readonly string[];
  redeemers: ReadonlyMap<string, string>;
}>;
export type AcceptanceCanonicalTransaction = Readonly<{
  observed: ObservedL1TransactionAtPoint;
  canonicalDepth: bigint;
}>;
export type AcceptancePayoutInput = Readonly<{
  record: WithdrawalRecord;
  order: AcceptanceCanonicalTransaction;
  /** The single atomic direct-settlement transaction that burns the withdrawal order NFT and pays the beneficiary. */
  settlement: AcceptanceCanonicalTransaction;
  orderSuccessors?: readonly AcceptanceCanonicalTransaction[];
  externalDatum?: string;
}>;
export type AcceptancePayoutConfig = Readonly<{
  network: Network;
  withdrawalPolicyId: string;
  withdrawalAddress: string;
  withdrawalRetirementScriptHash: string;
  confirmationDepth: bigint;
  maxTransactionBytes: number;
  maxLineageTransactions: number;
}>;
export type AcceptancePayoutProof = Readonly<{
  eventId: string;
  eventKey: string;
  order: AcceptanceOutRef;
  currentOrder: AcceptanceOutRef;
  beneficiary: AcceptanceOutRef;
  address: string;
  assets: Readonly<Assets>;
  datum?: string;
  datumHash?: string;
  lineage: readonly Readonly<{ phase: string; txHash: string }>[];
}>;

export const acceptanceOutRefKey = (ref: AcceptanceOutRef) =>
  `${ref.txHash}#${ref.outputIndex}`;
export function requireAcceptance(
  condition: unknown,
  message: string,
): asserts condition {
  if (!condition) throw new Error(`exact payout: ${message}`);
}
