import policy from "../../devnet/preprod/funding-policy.json" with { type: "json" };
import { USER_ROLES, WALLET_ROLES, type WalletRole } from "./identities.js";

export const FUNDING_POLICY = Object.freeze(policy);
export const ROLE_COLLATERAL_LOVELACE = BigInt(
  FUNDING_POLICY.collateralLovelace,
);

/** Initial protocol capital, deployment outputs and journey holdings, apart
 * from fee runway. No live role-wallet refill is scheduled. */
const INITIAL_CAPITAL_ADA: Record<WalletRole, bigint> = {
  operator: 200_000n,
  merge: 50_000n,
  referenceScript: 100_000n,
  settlement: 50_000n,
  daCosigner: 1_000n,
  daAvailability0: 20_000n,
  daAvailability1: 20_000n,
  watcherProver: 50_000n,
  watcherAvailability: 20_000n,
  userA: 50_000n,
  userB: 50_000n,
  userC: 50_000n,
};

/** Planning rates, not measured rates or transaction admission limits.
 * 4,320/day is one transaction per mean Cardano block (20 seconds); the 5x
 * margin covers variation. Reference publication is paid from initial capital
 * (397 observed transactions/deploy); the cosigner backs the initial bond pool. */
const roleTransactionsPerDay = (role: WalletRole): number => {
  if (role === "referenceScript" || role === "daCosigner") return 0;
  return USER_ROLES.some((user) => user === role)
    ? FUNDING_POLICY.userTransactionsPerDay
    : FUNDING_POLICY.operationalTransactionsPerDay;
};

export const roleFeeRunwayLovelace = (role: WalletRole): bigint =>
  BigInt(roleTransactionsPerDay(role)) *
  BigInt(FUNDING_POLICY.planningFeeLovelace) *
  BigInt(FUNDING_POLICY.targetDays) *
  BigInt(FUNDING_POLICY.margin);

export const roleBudgetLovelace = (role: WalletRole): bigint =>
  (INITIAL_CAPITAL_ADA[role] ?? INITIAL_CAPITAL_ADA.daAvailability0) *
    1_000_000n +
  roleFeeRunwayLovelace(role);

export const totalRoleFundingLovelace = (
  roles: readonly WalletRole[] = WALLET_ROLES,
): bigint =>
  roles.reduce(
    (sum, role) => sum + roleBudgetLovelace(role) + ROLE_COLLATERAL_LOVELACE,
    0n,
  );
