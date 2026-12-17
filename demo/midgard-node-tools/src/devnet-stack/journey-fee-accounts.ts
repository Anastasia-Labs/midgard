import { loadFurtherNodes } from "./further-nodes.js";
import { USER_ROLES, walletInfo } from "./identities.js";
import type { Journey } from "./journey.js";
import { FatalJourneyError } from "./journey-cli.js";
import {
  drainResidue,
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
  /** Freeze each balance before the first claim changes what inspect returns. */
  readonly feesByOperator: Record<string, string>;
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

const BASELINE_KEY = "fee-accounts:baseline";

/**
 * Records what the operator fee accounts hold before the journey's users pay
 * any L2 fee: whatever used the run before the journey, such as a fault
 * drill's transfer, left it there. Read once the node has drained, when
 * every block committed before the journey has credited its fees. A journey
 * that already journaled a transfer without a baseline keeps one of zero.
 */
export const recordOperatorL2FeeBaseline = async (
  journey: Journey,
): Promise<void> => {
  if (journey.journal.get<string>(BASELINE_KEY) !== undefined) return;
  if (journey.transfers().length > 0) {
    journey.journal.set(BASELINE_KEY, "0");
    return;
  }
  await journey.until(
    "the node to drain before the operator fee baseline",
    journey.deadlines.drainMs,
    async () => {
      const residue = drainResidue(await journey.pipeline());
      // Thrown as "not yet", so the wait's reports and deadline name it.
      if (residue.length > 0)
        throw new Error(`not drained: ${residue.join("; ")}`);
      return true;
    },
  );
  const inspected = await inspectFeeAccounts(
    journey,
    "inspect-fee-accounts-baseline",
  );
  const baseline = inspected.accounts.reduce(
    (sum, account) => sum + account.accruedLovelace,
    0n,
  );
  journey.journal.set(BASELINE_KEY, baseline.toString());
  journey.log(
    `operator fee accounts hold ${baseline} lovelace before the journey`,
  );
};

const recordBeforeClaim = async (
  journey: Journey,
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
  const feesByOperator = Object.fromEntries(
    inspected.accounts
      .filter((account) => account.accruedLovelace > 0n)
      .map((account) => [account.keyHash, account.accruedLovelace.toString()]),
  );
  const accrued = inspected.accounts.reduce(
    (sum, account) => sum + account.accruedLovelace,
    0n,
  );
  const baseline = BigInt(journey.journal.get<string>(BASELINE_KEY) ?? "0");
  if (accrued - baseline !== expectedFees)
    throw new FatalJourneyError(
      `operator fee accounts accrued ${accrued - baseline} lovelace since the journey began (${accrued} in all, ${baseline} before it), expected exact user L2 fees ${expectedFees}`,
    );

  const reserveBefore = await journey.until(
    "L1 reserve value before L2 fee claim",
    journey.deadlines.readMs,
    () => journey.l1Value(reserveAddress),
  );
  if ((reserveBefore.lovelace ?? 0n) < accrued)
    throw new FatalJourneyError(
      `L1 reserve holds only ${reserveBefore.lovelace ?? 0n} lovelace before claiming ${accrued}`,
    );

  const recorded: BeforeClaimRecord = {
    feesByOperator,
    reserveBefore: jsonValue(reserveBefore),
  };
  journey.journal.set("fee-accounts:before-claim", recorded);
  return recorded;
};

type OperatorClaim = {
  readonly keyHash: string;
  readonly node: number;
  readonly amount: bigint;
};

const claimOperatorFees = async (
  journey: Journey,
  { keyHash: operatorKeyHash, node, amount: expectedFees }: OperatorClaim,
): Promise<ClaimedRecord> => {
  const key = `fee-accounts:claimed:${operatorKeyHash}`;
  const existing = journey.journal.get<ClaimedRecord>(key);
  if (existing !== undefined) return existing;

  const claimed = await journey.until(
    "operator L2 fee claim",
    journey.deadlines.submitMs,
    async () => {
      const result = await journey.cli(
        undefined,
        ["claim-l2-fees"],
        "claim-l2-fees",
        node,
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
  journey.journal.set(key, claimed);
  journey.log(
    `claimed ${claimed.claimedLovelace} lovelace of operator L2 fees (${claimed.txHash})`,
  );
  return claimed;
};

const verifyPostClaimAccount = async (
  journey: Journey,
  { keyHash: operatorKeyHash, amount: expectedFees }: OperatorClaim,
): Promise<void> => {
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
};

const verifyPostClaimReserve = async (
  journey: Journey,
  reserveAddress: string,
  before: BeforeClaimRecord,
  claims: readonly OperatorClaim[],
): Promise<bigint> => {
  const reserveBefore = toValue(before.reserveBefore);
  const beforeAda = reserveBefore.lovelace ?? 0n;
  const beforeTokens = nonAdaTokens(reserveBefore);
  // Kupo can still be at any earlier claim while inspect sees the last.
  const pendingBalances = new Set<bigint>();
  let expectedAda = beforeAda;
  for (const claim of claims) {
    pendingBalances.add(expectedAda);
    expectedAda -= claim.amount;
  }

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
      if (pendingBalances.has(afterAda)) return undefined;
      const excess = afterAda - expectedAda;
      // Allow an exact concurrent pure-ADA reserve-float top-up while rejecting
      // any over-drain or mismatched ADA debit.
      if (excess >= 0n && excess % FLOAT_TARGET_LOVELACE === 0n)
        return reserveAfter;
      throw new FatalJourneyError(
        `L1 reserve lovelace after ClaimL2Fees is ${afterAda}, expected ${expectedAda} (before=${beforeAda}, claimed=${beforeAda - expectedAda})`,
      );
    },
  );
  return beforeAda - expectedAda;
};

const closeEmptyOperatorFeeAccount = async (
  journey: Journey,
  { keyHash: operatorKeyHash, node }: OperatorClaim,
): Promise<void> => {
  const key = `fee-accounts:closed:${operatorKeyHash}`;
  if (journey.journal.get<ClosedRecord>(key) === undefined) {
    const closed = await journey.until(
      "operator empty fee account close",
      journey.deadlines.submitMs,
      async () => {
        const result = await journey.cli(
          undefined,
          ["close-fee-account"],
          "close-fee-account",
          node,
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
    journey.journal.set(key, closed);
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
 * blocks have merged, over what the fee accounts gained since the journey's
 * baseline, claims 100% of accrued fees from L1 reserve while
 * asserting native-token preservation and exact ADA debit, closes each empty
 * fee account, and confirms removal via `inspect`.
 */
export const runOperatorL2FeeCollection = async (
  journey: Journey,
): Promise<void> => {
  const reserveAddress = journey.reserveAddress();
  const before = await recordBeforeClaim(journey, reserveAddress);
  const owners = new Map([[journey.operatorPaymentKeyHash(), 1]]);
  for (const { seeds, node } of loadFurtherNodes(journey.context.layout))
    owners.set(walletInfo(seeds.operator).paymentKeyHash, node);

  // A shift can change between transfers. Resolve every signer before
  // touching the shared reserve, then spend it one claim at a time.
  const claims = Object.entries(before.feesByOperator).map(
    ([keyHash, amount]) => {
      const node = owners.get(keyHash);
      if (node === undefined)
        throw new FatalJourneyError(
          `fee account ${keyHash} does not belong to a devnet operator`,
        );
      return { keyHash, node, amount: BigInt(amount) };
    },
  );
  for (const claim of claims) {
    await claimOperatorFees(journey, claim);
    await verifyPostClaimAccount(journey, claim);
  }
  const expectedFees = await verifyPostClaimReserve(
    journey,
    reserveAddress,
    before,
    claims,
  );
  for (const claim of claims)
    await closeEmptyOperatorFeeAccount(journey, claim);
  journey.log(
    `operator L2 fee collection verified (${expectedFees} lovelace claimed, native tokens preserved, accounts closed=${claims.length})`,
  );
};
