import { deriveBridgedL1PolicyId } from "@al-ft/midgard-core/bridged-assets";

import { USER_ROLES, type UserRole } from "./identities.js";

export const ADA = 1_000_000n;

/** Asset quantities by unit (`lovelace`, or policy id + asset name hex). */
export type Value = Record<string, bigint>;

export const addValues = (...values: readonly Value[]): Value => {
  const total: Value = {};
  for (const value of values)
    for (const [unit, amount] of Object.entries(value))
      total[unit] = (total[unit] ?? 0n) + amount;
  return Object.fromEntries(
    Object.entries(total).filter(([, amount]) => amount !== 0n),
  );
};

export const negate = (value: Value): Value =>
  Object.fromEntries(
    Object.entries(value).map(([unit, amount]) => [unit, -amount]),
  );

export const sameValue = (left: Value, right: Value) =>
  Object.keys(addValues(left, negate(right))).length === 0;

export const toValue = (raw: unknown): Value =>
  Object.fromEntries(
    Object.entries((raw ?? {}) as Record<string, unknown>).map(
      ([unit, amount]) => [unit, BigInt(String(amount))],
    ),
  );

export const jsonValue = (value: Value) =>
  Object.fromEntries(
    Object.entries(value).map(([unit, amount]) => [unit, amount.toString()]),
  );

export type Json = Record<string, unknown>;

export type DepositRecord = {
  readonly user: UserRole;
  readonly value: Record<string, string>;
  readonly txHash: string;
  readonly eventId: string;
};
export type TransferRecord = {
  readonly from: UserRole;
  readonly to: UserRole;
  readonly value: Record<string, string>;
  readonly txId: string;
  readonly selectedInputs: readonly string[];
  /** Absent only on records written before transfers had one. */
  readonly submissionId?: string;
  /**
   * The sender outputs the transfer was told never to spend
   * (`--exclude-out-ref`). Absent on records written before it existed,
   * which excluded nothing.
   */
  readonly excludeOutRefs?: readonly string[];
};
export type WithdrawalRecord = {
  readonly user: UserRole;
  readonly l2OutRef: string;
  readonly l1Address: string;
  readonly txHash: string;
  readonly withdrawalEventId: string;
  readonly l2Value: Record<string, string>;
};

export type L2Utxo = { readonly outRef: string; readonly value: Value };

/**
 * What keeps `/pipeline-status` from being drained, one entry per unfinished
 * kind of work: admitted, queued, uncommitted, unmerged or unfinalized local
 * work, and in-flight or ready stateless settlement work.
 */
export const drainResidue = (status: Json): string[] => {
  const residue = status.localResidue as Json | undefined;
  const queue = status.stateQueue as Json | undefined;
  const pendingPool = status.pendingPool as Json | undefined;
  const pending = status.pendingBlockFinalizations as Json | undefined;
  const settlement = status.settlement as Json | undefined;
  const problems: string[] = [];
  const expect = (what: string, actual: unknown, ok: boolean) => {
    if (!ok) problems.push(`${what} is ${JSON.stringify(actual) ?? "missing"}`);
  };
  expect("pendingPool.txs", pendingPool?.txs, String(pendingPool?.txs) === "0");
  expect(
    "localResidue.mempoolTxCount",
    residue?.mempoolTxCount,
    String(residue?.mempoolTxCount) === "0",
  );
  expect(
    "localResidue.processedMempoolTxCount",
    residue?.processedMempoolTxCount,
    String(residue?.processedMempoolTxCount) === "0",
  );
  expect(
    "stateQueue.queueLength",
    queue?.queueLength,
    Number(queue?.queueLength) === 0,
  );
  expect(
    "stateQueue.unconfirmedSubmittedBlockTxHash",
    queue?.unconfirmedSubmittedBlockTxHash,
    queue?.unconfirmedSubmittedBlockTxHash === null,
  );
  expect(
    "pendingBlockFinalizations.oldestActive",
    pending?.oldestActive,
    pending?.oldestActive === null,
  );
  expect(
    "settlement.inFlightTxs",
    settlement?.inFlightTxs,
    String(settlement?.inFlightTxs) === "0",
  );
  expect(
    "settlement.readyWithdrawals",
    settlement?.readyWithdrawals,
    String(settlement?.readyWithdrawals) === "0",
  );
  expect(
    "settlement.readyDeposits",
    settlement?.readyDeposits,
    String(settlement?.readyDeposits) === "0",
  );
  if (settlement?.state === "error")
    problems.push(`settlement.state is "error"`);
  return problems;
};

/** No local work and no settlement job left: see drainResidue. */
export const drained = (status: Json) => drainResidue(status).length === 0;

/** Projects an L1 asset map into Midgard's domain-separated L2 bridged namespace. */
export const bridgeL1ValueToL2 = (value: Value): Value => {
  const bridged: Value = {};
  for (const [unit, amount] of Object.entries(value)) {
    const key =
      unit === "lovelace" || unit.length < 56
        ? unit
        : `${deriveBridgedL1PolicyId(unit.slice(0, 56))}${unit.slice(56)}`;
    bridged[key] = (bridged[key] ?? 0n) + amount;
  }
  return Object.fromEntries(
    Object.entries(bridged).filter(([, amount]) => amount !== 0n),
  );
};

/** Maps bridged L2 test-asset units back to their L1 payout policy IDs. */
export const unbridgeL2ValueToL1 = (
  l2Assets: Value,
  assets: readonly { readonly policyId: string }[],
): Value => {
  const l1ByBridgedPolicy = new Map(
    assets.map((asset) => [
      deriveBridgedL1PolicyId(asset.policyId),
      asset.policyId,
    ]),
  );
  const out: Value = {};
  for (const [unit, amount] of Object.entries(l2Assets)) {
    const l1Policy =
      unit === "lovelace" || unit.length < 56
        ? undefined
        : l1ByBridgedPolicy.get(unit.slice(0, 56));
    const key = l1Policy === undefined ? unit : `${l1Policy}${unit.slice(56)}`;
    out[key] = (out[key] ?? 0n) + amount;
  }
  return Object.fromEntries(
    Object.entries(out).filter(([, amount]) => amount !== 0n),
  );
};

/**
 * Each user's L2 holdings implied by the journaled activity. Deposits record
 * L1 units and are projected into Midgard's bridged L2 policy namespace;
 * transfers and withdrawals already record L2 units. Native assets are exact;
 * lovelace is exact up to the fees the user paid as a sender, bounded per
 * transfer.
 */
export const expectedHoldings = (
  deposits: readonly DepositRecord[],
  transfers: readonly TransferRecord[],
  withdrawals: readonly WithdrawalRecord[],
  feeBoundPerTransfer = 2n * ADA,
) => {
  const holdings = Object.fromEntries(
    USER_ROLES.map((user) => [user, {}]),
  ) as Record<UserRole, Value>;
  const feeBound = Object.fromEntries(
    USER_ROLES.map((user) => [user, 0n]),
  ) as Record<UserRole, bigint>;
  for (const deposit of deposits)
    holdings[deposit.user] = addValues(
      holdings[deposit.user],
      bridgeL1ValueToL2(toValue(deposit.value)),
    );
  for (const transfer of transfers) {
    holdings[transfer.from] = addValues(
      holdings[transfer.from],
      negate(toValue(transfer.value)),
    );
    holdings[transfer.to] = addValues(
      holdings[transfer.to],
      toValue(transfer.value),
    );
    feeBound[transfer.from] += feeBoundPerTransfer;
  }
  for (const withdrawal of withdrawals)
    holdings[withdrawal.user] = addValues(
      holdings[withdrawal.user],
      negate(toValue(withdrawal.l2Value)),
    );
  return { holdings, feeBound };
};
