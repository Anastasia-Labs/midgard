import * as SDK from "@al-ft/midgard-sdk/core";
export type TestRoots = {
  readonly utxosRoot: string;
  readonly withdrawalsRoot: string;
  readonly forcedTransactionsRoot: string;
  readonly transactionsRoot: string;
  readonly depositsRoot: string;
  readonly transitionTraceRoot: string;
  readonly eventToStepRoot: string;
  readonly validationTracesRoot: string;
};

type TestCounts = {
  readonly withdrawalCount: bigint;
  readonly forcedTransactionCount: bigint;
  readonly l2TransactionCount: bigint;
  readonly depositCount: bigint;
  readonly totalEventCount: bigint;
  readonly transitionStepCount: bigint;
  readonly validationTraceCount: bigint;
};

export const countsFromLengths = ({
  withdrawals = 0,
  forcedTransactions = 0,
  transactions = 0,
  deposits = 0,
}: {
  readonly withdrawals?: number;
  readonly forcedTransactions?: number;
  readonly transactions?: number;
  readonly deposits?: number;
}): TestCounts => {
  const total = BigInt(
    withdrawals + forcedTransactions + transactions + deposits,
  );
  return {
    withdrawalCount: BigInt(withdrawals),
    forcedTransactionCount: BigInt(forcedTransactions),
    l2TransactionCount: BigInt(transactions),
    depositCount: BigInt(deposits),
    totalEventCount: total,
    transitionStepCount: total,
    validationTraceCount: 0n,
  };
};

export const headerFor = (
  roots: TestRoots,
  counts: TestCounts,
): SDK.Header => ({
  prevUtxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  utxosRoot: roots.utxosRoot,
  withdrawalsRoot: roots.withdrawalsRoot,
  forcedTransactionsRoot: roots.forcedTransactionsRoot,
  transactionsRoot: roots.transactionsRoot,
  depositsRoot: roots.depositsRoot,
  transitionTraceRoot: roots.transitionTraceRoot,
  eventToStepRoot: roots.eventToStepRoot,
  validationTracesRoot: roots.validationTracesRoot,
  withdrawalCount: counts.withdrawalCount,
  forcedTransactionCount: counts.forcedTransactionCount,
  l2TransactionCount: counts.l2TransactionCount,
  depositCount: counts.depositCount,
  totalEventCount: counts.totalEventCount,
  transitionStepCount: counts.transitionStepCount,
  validationTraceCount: counts.validationTraceCount,
  startTime: 1n,
  endTime: 2n,
  blockSlot: 0n,
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  totalFees: 0n,
  prevHeaderHash: "11".repeat(28),
  operatorVkey: "22".repeat(28),
  protocolVersion: 1n,
});
