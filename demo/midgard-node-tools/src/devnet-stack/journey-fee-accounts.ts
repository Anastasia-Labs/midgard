import { USER_ROLES } from "./identities.js";
import type { Journey } from "./journey.js";
import { FatalJourneyError } from "./journey-cli.js";
import {
  expectedHoldings,
  type Json,
  jsonValue,
  sameValue,
  toValue,
  type Value,
} from "./journey-values.js";
import { FLOAT_TARGET_LOVELACE } from "./reserve-float.js";

type FeeAccountSummary = {
  readonly keyHash: string;
  readonly accruedLovelace: bigint;
  readonly minAdaLovelace: bigint;
};

type FeeAccountsInspect = {
  readonly rootPresent: boolean;
  readonly accounts: readonly FeeAccountSummary[];
};

type BeforeClaimRecord = {
  readonly expectedFees: string;
  readonly reserveBefore: Record<string, string>;
};

type ClaimedRecord = {
  readonly txHash: string;
  readonly claimedLovelace: string;
};

type ClosedRecord = {
  readonly txHash: string;
};

const asString = (value: unknown): string =>
  typeof value === "string" ? value : "";

const parseBigIntField = (value: unknown, field: string): bigint => {
  if (typeof value === "bigint") return value;
  if (typeof value === "number" && Number.isSafeInteger(value))
    return BigInt(value);
  if (typeof value === "string" && /^-?\d+$/u.test(value)) return BigInt(value);
  throw new FatalJourneyError(
    `${field} is not an integer string: ${JSON.stringify(value)}`,
  );
};

const parseFeeAccountsInspect = (raw: Json): FeeAccountsInspect => {
  const section = raw.feeAccounts as Json | undefined;
  if (
    section === undefined ||
    typeof section.rootPresent !== "boolean" ||
    !Array.isArray(section.accounts)
  ) {
    throw new FatalJourneyError(
      `inspect output is missing feeAccounts section: ${JSON.stringify(raw).slice(0, 300)}`,
    );
  }
  const accounts = (section.accounts as Json[]).map((entry) => {
    if (
      typeof entry.keyHash !== "string" ||
      entry.accruedLovelace === undefined ||
      entry.minAdaLovelace === undefined
    ) {
      throw new FatalJourneyError(
        `inspect output contains malformed fee account entry: ${JSON.stringify(entry)}`,
      );
    }
    return {
      keyHash: entry.keyHash.toLowerCase(),
      accruedLovelace: parseBigIntField(
        entry.accruedLovelace,
        "feeAccounts.accruedLovelace",
      ),
      minAdaLovelace: parseBigIntField(
        entry.minAdaLovelace,
        "feeAccounts.minAdaLovelace",
      ),
    };
  });
  return { rootPresent: section.rootPresent, accounts };
};

const inspectFeeAccounts = (
  journey: Journey,
  label: string,
): Promise<FeeAccountsInspect> =>
  journey.until(
    `fee-accounts inspection (${label})`,
    journey.deadlines.readMs,
    async () =>
      parseFeeAccountsInspect(await journey.cli(undefined, ["inspect"], label)),
  );

const nonAdaTokens = (value: Value): Value => {
  const { lovelace: _lovelace, ...tokens } = value;
  return tokens;
};

const measureTotalUserL2Fees = async (journey: Journey): Promise<bigint> => {
  const { holdings, feeBound } = expectedHoldings(
    journey.deposits(),
    journey.transfers(),
    journey.withdrawals(),
  );
  let totalFees = 0n;
  const problems: string[] = [];
  for (const user of USER_ROLES) {
    const actual = await journey.l2Totals(user);
    const actualAda = actual.lovelace ?? 0n;
    const expectedAda = holdings[user].lovelace ?? 0n;
    if (actualAda > expectedAda || actualAda < expectedAda - feeBound[user])
      problems.push(
        `${user} lovelace ${actualAda} outside [${expectedAda - feeBound[user]}, ${expectedAda}]`,
      );
    totalFees += expectedAda - actualAda;
  }
  if (problems.length > 0) throw new FatalJourneyError(problems.join("; "));
  if (totalFees <= 0n)
    throw new FatalJourneyError(
      "expected positive L2 transfer fees across journey transfers, observed 0 lovelace",
    );
  return totalFees;
};

const recordBeforeClaim = async (
  journey: Journey,
  operatorKeyHash: string,
  reserveAddress: string,
): Promise<BeforeClaimRecord> => {
  const existing = journey.journal.get<BeforeClaimRecord>(
    "fee-accounts:before-claim",
  );
  if (existing !== undefined) return existing;

  const expectedFees = await measureTotalUserL2Fees(journey);
  const inspected = await inspectFeeAccounts(
    journey,
    "inspect-fee-accounts-before-claim",
  );
  if (!inspected.rootPresent)
    throw new FatalJourneyError(
      "fee_accounts root UTxO is missing from inspect output",
    );
  const own = inspected.accounts.find(
    (account) => account.keyHash === operatorKeyHash,
  );
  if (own === undefined)
    throw new FatalJourneyError(
      `operator ${operatorKeyHash} has no fee account after ${expectedFees} lovelace of merged L2 transfer fees`,
    );
  if (own.accruedLovelace !== expectedFees)
    throw new FatalJourneyError(
      `operator fee account accrued ${own.accruedLovelace} lovelace, expected exact user L2 fees ${expectedFees}`,
    );

  const reserveBefore = await journey.until(
    "L1 reserve value before L2 fee claim",
    journey.deadlines.readMs,
    () => journey.l1Value(reserveAddress),
  );
  if ((reserveBefore.lovelace ?? 0n) < expectedFees)
    throw new FatalJourneyError(
      `L1 reserve holds only ${reserveBefore.lovelace ?? 0n} lovelace before claiming ${expectedFees}`,
    );

  const recorded: BeforeClaimRecord = {
    expectedFees: expectedFees.toString(),
    reserveBefore: jsonValue(reserveBefore),
  };
  journey.journal.set("fee-accounts:before-claim", recorded);
  return recorded;
};

const claimOperatorFees = async (
  journey: Journey,
  operatorKeyHash: string,
  expectedFees: bigint,
): Promise<ClaimedRecord> => {
  const existing = journey.journal.get<ClaimedRecord>("fee-accounts:claimed");
  if (existing !== undefined) return existing;

  const claimed = await journey.until(
    "operator L2 fee claim",
    journey.deadlines.submitMs,
    async () => {
      const result = await journey.cli(
        undefined,
        ["claim-l2-fees"],
        "claim-l2-fees",
      );
      const status = asString(result.status);
      if (status === "skipped_in_flight") return undefined;
      if (status === "skipped_no_accrued_fees") {
        // Valid only if a previous interrupted attempt already confirmed.
        const inspected = await inspectFeeAccounts(
          journey,
          "inspect-fee-accounts-resume-check",
        );
        const own = inspected.accounts.find(
          (account) => account.keyHash === operatorKeyHash,
        );
        if (own === undefined || own.accruedLovelace === 0n)
          return {
            txHash: "confirmed-before-resume",
            claimedLovelace: expectedFees.toString(),
          };
        throw new FatalJourneyError(
          `claim-l2-fees reported skipped_no_accrued_fees while account holds ${own.accruedLovelace}`,
        );
      }
      if (status !== "claimed")
        throw new FatalJourneyError(
          `claim-l2-fees returned unexpected status "${status}": ${JSON.stringify(result)}`,
        );
      const claimedOperator = asString(result.operatorKeyHash);
      if (claimedOperator.toLowerCase() !== operatorKeyHash)
        throw new FatalJourneyError(
          `claim-l2-fees claimed for ${claimedOperator} instead of operator ${operatorKeyHash}`,
        );
      const claimedLovelace = parseBigIntField(
        result.claimedLovelace,
        "claim-l2-fees.claimedLovelace",
      );
      if (claimedLovelace !== expectedFees)
        throw new FatalJourneyError(
          `claim-l2-fees claimed ${claimedLovelace} lovelace, expected exact ${expectedFees}`,
        );
      const txHash =
        typeof result.txHash === "string" && result.txHash.length > 0
          ? result.txHash
          : undefined;
      if (txHash === undefined)
        throw new FatalJourneyError("claim-l2-fees returned no txHash");
      return { txHash, claimedLovelace: claimedLovelace.toString() };
    },
  );
  journey.journal.set("fee-accounts:claimed", claimed);
  journey.log(
    `claimed ${claimed.claimedLovelace} lovelace of operator L2 fees (${claimed.txHash})`,
  );
  return claimed;
};

const verifyPostClaimReserveAndAccount = async (
  journey: Journey,
  operatorKeyHash: string,
  reserveAddress: string,
  before: BeforeClaimRecord,
): Promise<void> => {
  const expectedFees = BigInt(before.expectedFees);
  const reserveBefore = toValue(before.reserveBefore);
  const beforeAda = reserveBefore.lovelace ?? 0n;
  const beforeTokens = nonAdaTokens(reserveBefore);

  await journey.until(
    "operator fee account balance to reach 0 after ClaimL2Fees",
    journey.deadlines.payoutVisibleMs,
    async () => {
      const inspected = await inspectFeeAccounts(
        journey,
        "inspect-fee-accounts-after-claim",
      );
      if (!inspected.rootPresent)
        throw new FatalJourneyError(
          "fee_accounts root UTxO missing after ClaimL2Fees",
        );
      const own = inspected.accounts.find(
        (account) => account.keyHash === operatorKeyHash,
      );
      if (own === undefined || own.accruedLovelace === 0n) return true;
      if (own.accruedLovelace === expectedFees) return undefined;
      throw new FatalJourneyError(
        `unexpected accrued balance ${own.accruedLovelace} after ClaimL2Fees (expected 0)`,
      );
    },
  );

  await journey.until(
    "L1 reserve to reflect exact L2 fee claim while preserving native tokens",
    journey.deadlines.payoutVisibleMs,
    async () => {
      const reserveAfter = await journey.l1Value(reserveAddress);
      const afterAda = reserveAfter.lovelace ?? 0n;
      const afterTokens = nonAdaTokens(reserveAfter);
      if (!sameValue(afterTokens, beforeTokens))
        throw new FatalJourneyError(
          `L1 reserve native tokens changed during ClaimL2Fees: before=${JSON.stringify(jsonValue(beforeTokens))}, after=${JSON.stringify(jsonValue(afterTokens))}`,
        );
      if (afterAda === beforeAda) return undefined;
      const expectedAda = beforeAda - expectedFees;
      const excess = afterAda - expectedAda;
      // Allow an exact concurrent pure-ADA reserve-float top-up while rejecting
      // any over-drain or mismatched ADA debit.
      if (excess >= 0n && excess % FLOAT_TARGET_LOVELACE === 0n)
        return reserveAfter;
      throw new FatalJourneyError(
        `L1 reserve lovelace after ClaimL2Fees is ${afterAda}, expected ${expectedAda} (before=${beforeAda}, claimed=${expectedFees})`,
      );
    },
  );
};

const closeEmptyOperatorFeeAccount = async (
  journey: Journey,
  operatorKeyHash: string,
): Promise<void> => {
  if (journey.journal.get<ClosedRecord>("fee-accounts:closed") === undefined) {
    const closed = await journey.until(
      "operator empty fee account close",
      journey.deadlines.submitMs,
      async () => {
        const result = await journey.cli(
          undefined,
          ["close-fee-account"],
          "close-fee-account",
        );
        const status = asString(result.status);
        if (status === "skipped_in_flight") return undefined;
        if (status === "skipped_no_fee_account")
          return { txHash: "closed-before-resume" };
        if (status !== "closed")
          throw new FatalJourneyError(
            `close-fee-account returned unexpected status "${status}": ${JSON.stringify(result)}`,
          );
        const closedOperator = asString(result.operatorKeyHash);
        if (closedOperator.toLowerCase() !== operatorKeyHash)
          throw new FatalJourneyError(
            `close-fee-account closed for ${closedOperator} instead of operator ${operatorKeyHash}`,
          );
        const txHash =
          typeof result.txHash === "string" && result.txHash.length > 0
            ? result.txHash
            : undefined;
        if (txHash === undefined)
          throw new FatalJourneyError("close-fee-account returned no txHash");
        return { txHash };
      },
    );
    journey.journal.set("fee-accounts:closed", closed);
    journey.log(`closed empty operator fee account (${closed.txHash})`);
  }

  await journey.until(
    "operator fee account removal to show in inspect",
    journey.deadlines.payoutVisibleMs,
    async () => {
      const inspected = await inspectFeeAccounts(
        journey,
        "inspect-fee-accounts-after-close",
      );
      if (!inspected.rootPresent)
        throw new FatalJourneyError(
          "fee_accounts root UTxO missing after CloseEmptyAccount",
        );
      return inspected.accounts.some(
        (account) => account.keyHash === operatorKeyHash,
      )
        ? undefined
        : inspected;
    },
  );
};

/**
 * Verifies exact cross-L1/L2 operator L2 fee conservation after all journey
 * blocks have merged, claims 100% of accrued fees from L1 reserve while
 * asserting native-token preservation and exact ADA debit, closes the empty
 * fee account node, and confirms clean removal via `inspect`.
 */
export const runOperatorL2FeeCollection = async (
  journey: Journey,
): Promise<void> => {
  const operatorKeyHash = journey.operatorPaymentKeyHash();
  const reserveAddress = journey.reserveAddress();
  const before = await recordBeforeClaim(
    journey,
    operatorKeyHash,
    reserveAddress,
  );
  const expectedFees = BigInt(before.expectedFees);
  await claimOperatorFees(journey, operatorKeyHash, expectedFees);
  await verifyPostClaimReserveAndAccount(
    journey,
    operatorKeyHash,
    reserveAddress,
    before,
  );
  await closeEmptyOperatorFeeAccount(journey, operatorKeyHash);
  journey.log(
    `operator L2 fee collection verified (${expectedFees} lovelace claimed, native tokens preserved, account closed)`,
  );
};
