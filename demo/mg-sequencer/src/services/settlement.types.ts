import { walletFromSeed } from "@lucid-evolution/lucid";

import type { NodeConfigDep } from "./config.js";

/** Maximum unconfirmed settlement transactions chained in the L1 mempool. */
export const MAX_IN_FLIGHT_SETTLEMENT_TXS = 4;

/** Maximum finalized withdrawals retired per atomic `SettleWithdrawals` tx. */
export const SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH = 27;

/** Maximum confirmed deposits absorbed per atomic zero-MPF `AbsorbDeposits` tx. */
export const SETTLEMENT_MAX_DEPOSITS_PER_BATCH = 64;

/** Fallback polling interval (ms) when the L1 follower tip has not moved. */
export const SETTLEMENT_TICK_INTERVAL_MS = 3_000;

/** Lightweight view-change check interval (ms) inside the worker loop. */
export const SETTLEMENT_VIEW_POLL_MS = 500;

export type SettlementHealth = {
  readonly observedAt: number;
  readonly state: "starting" | "running" | "waiting" | "error";
  readonly detail: string;
  readonly inFlightTxs?: number;
  readonly readyWithdrawals?: number;
  readonly readyDeposits?: number;
  readonly tickCompleted?: boolean;
  readonly workerFailures?: {
    readonly count: number;
    readonly since: number;
    readonly last: string;
  };
};

/**
 * Validates and derives the dedicated settlement fee/collateral wallet address.
 * Refuses missing seeds or seeds reused from operator/merge/reference wallets.
 */
export const settlementWalletAddress = (
  config: Pick<
    NodeConfigDep,
    | "NETWORK"
    | "L1_OPERATOR_SEED_PHRASE"
    | "L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX"
    | "L1_REFERENCE_SCRIPT_SEED_PHRASE"
    | "L1_SETTLEMENT_SEED_PHRASE"
  >,
): string => {
  const seed = config.L1_SETTLEMENT_SEED_PHRASE?.trim() ?? "";
  if (seed === "") {
    throw new Error(
      "Automatic settlement requires a funded L1_SETTLEMENT_SEED_PHRASE (a distinct fee/collateral wallet)",
    );
  }
  const address = walletFromSeed(seed, {
    network: config.NETWORK,
    addressType: "Base",
    accountIndex: 0,
  }).address;
  const otherSeeds: readonly [string, string | undefined][] = [
    ["L1_OPERATOR_SEED_PHRASE", config.L1_OPERATOR_SEED_PHRASE],
    [
      "L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX",
      config.L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX,
    ],
    ["L1_REFERENCE_SCRIPT_SEED_PHRASE", config.L1_REFERENCE_SCRIPT_SEED_PHRASE],
  ];
  for (const [name, other] of otherSeeds) {
    if (other === undefined || other.trim() === "") continue;
    const otherAddr = walletFromSeed(other.trim(), {
      network: config.NETWORK,
      addressType: "Base",
      accountIndex: 0,
    }).address;
    if (otherAddr === address) {
      throw new Error(
        `L1_SETTLEMENT_SEED_PHRASE must be distinct from ${name} (${address})`,
      );
    }
  }
  return address;
};
