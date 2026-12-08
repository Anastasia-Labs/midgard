import { DepositsDB } from "../database/index.js";
import {
  type LedgerPoint,
  type PendingTxDelta,
  type ReconciliationCheck,
  type SqlDepositRow,
} from "./state-reconciliation.compares.js";
import {
  type Context,
  finishCheck,
  isMerged,
  newAccumulator,
  plural,
  rootsDiff,
  skipCheck,
} from "./state-reconciliation.walk-merged-chain.js";

export const checkSettlements = (
  ctx: Context,
  allowInFlight: boolean,
): ReconciliationCheck => {
  if (ctx.l1 === null || ctx.merged === null) {
    return skipCheck(
      "settlements",
      `L1 unavailable: ${ctx.l1UnavailableReason}`,
    );
  }
  const acc = newAccumulator();
  const merged = ctx.merged;
  const seen = new Map<string, string>();
  let compared = 0;
  for (const settlement of ctx.l1.settlements) {
    const label = `settlement ${settlement.outRef}`;
    if (
      settlement.tokens.length !== 1 ||
      settlement.tokens[0]!.quantity !== "1"
    ) {
      acc.failures.push(
        `${label}: expected exactly one settlement token, found ${settlement.tokens.map((t) => `${t.assetName}x${t.quantity}`).join(",") || "none"}`,
      );
      continue;
    }
    const headerHash = settlement.tokens[0]!.assetName;
    const duplicate = seen.get(headerHash);
    if (duplicate !== undefined) {
      acc.failures.push(
        `${label}: settlement for header ${headerHash} also at ${duplicate}`,
      );
    }
    seen.set(headerHash, settlement.outRef);
    const headerLabel = `${label} (header ${headerHash})`;
    const journal = ctx.journals.get(headerHash);
    if (!merged.headers.has(headerHash)) {
      if (ctx.onChainUnmerged.has(headerHash)) {
        acc.failures.push(
          `${headerLabel}: header is still unmerged on the L1 queue`,
        );
        continue;
      }
      if (merged.complete) {
        acc.failures.push(
          `${headerLabel}: header is not on the merged chain (merged walk: ${merged.stopReason})`,
        );
        continue;
      }
      if (journal === undefined) {
        acc.notes.push(
          `${headerLabel}: header predates locally known history (${merged.stopReason}); roots not comparable`,
        );
        continue;
      }
      acc.notes.push(
        `${headerLabel}: header lies beyond the locally known merged chain (${merged.stopReason}); roots still compared`,
      );
    }
    if (settlement.roots === null) {
      acc.failures.push(
        `${headerLabel}: settlement datum undecodable: ${settlement.decodeError ?? "missing"}`,
      );
      continue;
    }
    if (journal !== undefined) {
      compared += 1;
      acc.failures.push(
        ...rootsDiff(headerLabel, settlement.roots, journal.expected),
      );
    } else {
      acc.notes.push(
        `${headerLabel}: merged header without a local journal; roots not comparable`,
      );
    }
  }
  return finishCheck(
    "settlements",
    acc,
    allowInFlight,
    `${plural(ctx.l1.settlements.length, "L1 settlement")} belong to merged headers; ${plural(compared, "settlement datum", "settlement datums")} equal the local expected event roots`,
  );
};

type LedgerCacheAttempt = {
  readonly label: string;
  readonly missing: readonly string[];
  readonly unexpected: readonly string[];
  readonly mismatched: readonly string[];
  readonly spentAbsent: readonly string[];
};

export const attemptLedgerCache = (
  ctx: Context,
  point: LedgerPoint,
  depositByOutref: ReadonlyMap<string, SqlDepositRow>,
  deltas: readonly NonNullable<PendingTxDelta["delta"]>[],
): LedgerCacheAttempt => {
  const chain = new Set(point.chainHeaderHashes);
  const expected = new Map(point.entries);
  const cache = new Map(ctx.sql.mempoolLedger.map((row) => [row.outref, row]));
  // Deposits projected into the cache but not yet part of this ledger point.
  for (const row of ctx.sql.mempoolLedger) {
    if (row.sourceEventId === null || expected.has(row.outref)) continue;
    const deposit = depositByOutref.get(row.outref);
    if (deposit === undefined || deposit.payload.eventId !== row.sourceEventId)
      continue;
    if (deposit.status !== DepositsDB.Status.Projected) continue;
    if (deposit.payload.ledgerOutput !== row.output) continue;
    const header = deposit.projectedHeaderHash;
    const beyondPoint =
      header === null ||
      (!chain.has(header) &&
        (ctx.activeHeaders.has(header) ||
          (ctx.onChainUnmerged.has(header) && !isMerged(ctx, header))));
    if (beyondPoint) expected.set(row.outref, row.output);
  }
  // Projection writes a deposit into the cache and only a pending spend takes
  // it out, so a projected deposit no block holds yet is expected there even
  // when the cache lost it.
  for (const [outref, deposit] of depositByOutref) {
    if (
      deposit.status === DepositsDB.Status.Projected &&
      deposit.projectedHeaderHash === null &&
      !cache.has(outref)
    ) {
      expected.set(outref, deposit.payload.ledgerOutput);
    }
  }
  for (const delta of deltas) {
    for (const produced of delta.produced)
      expected.set(produced.outref, produced.output);
  }
  const spentAbsent: string[] = [];
  for (const delta of deltas) {
    for (const spent of delta.spent) {
      if (!expected.delete(spent) && !depositByOutref.has(spent)) {
        spentAbsent.push(spent);
      }
    }
  }
  const missing: string[] = [];
  const mismatched: string[] = [];
  for (const [outref, output] of expected) {
    const cached = cache.get(outref);
    if (cached === undefined) missing.push(outref);
    else if (cached.output !== output) mismatched.push(outref);
  }
  const unexpected = [...cache.keys()].filter(
    (outref) => !expected.has(outref),
  );
  return { label: point.label, missing, unexpected, mismatched, spentAbsent };
};

export const attemptIsClean = (attempt: LedgerCacheAttempt): boolean =>
  attempt.missing.length === 0 &&
  attempt.unexpected.length === 0 &&
  attempt.mismatched.length === 0 &&
  attempt.spentAbsent.length === 0;
