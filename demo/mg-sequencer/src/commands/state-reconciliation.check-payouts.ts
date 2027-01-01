import * as SDK from "@al-ft/midgard-sdk/core";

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
  skipCheck,
} from "./state-reconciliation.walk-merged-chain.js";

export const checkConfirmedMmr = (
  ctx: Context,
  allowInFlight: boolean,
): ReconciliationCheck => {
  if (ctx.l1 === null || ctx.merged === null) {
    return skipCheck(
      "confirmed-mmr",
      `L1 unavailable: ${ctx.l1UnavailableReason}`,
    );
  }
  const acc = newAccumulator();
  const merged = ctx.merged;
  const leaves = ctx.l1.confirmedMmrLeaves;
  if (leaves.length !== ctx.l1.confirmed.eventBlocksCount) {
    acc.failures.push(
      `confirmed MMR leaf count ${leaves.length.toString()} differs from L1 ConfirmedState.event_blocks_count ${ctx.l1.confirmed.eventBlocksCount.toString()}`,
    );
  }
  const recomputedMmrRoot = SDK.computeMmrRoot(leaves);
  if (recomputedMmrRoot !== ctx.l1.confirmed.mmrRoot.toLowerCase()) {
    acc.failures.push(
      `recomputed bagged MMR root ${recomputedMmrRoot} differs from L1 ConfirmedState.mmr_root ${ctx.l1.confirmed.mmrRoot}`,
    );
  }
  const seen = new Map<string, number>();
  let compared = 0;
  for (let i = 0; i < leaves.length; i += 1) {
    const leaf = leaves[i]!;
    const headerLabel = `confirmed MMR leaf #${leaf.leafIndex.toString()} (header ${leaf.headerHash})`;
    if (leaf.leafIndex !== i) {
      acc.failures.push(
        `${headerLabel}: expected contiguous leaf_index ${i.toString()}`,
      );
    }
    const duplicate = seen.get(leaf.headerHash);
    if (duplicate !== undefined) {
      acc.failures.push(
        `${headerLabel}: header also present at leaf #${duplicate.toString()}`,
      );
    }
    seen.set(leaf.headerHash, leaf.leafIndex);
    const journal = ctx.journals.get(leaf.headerHash);
    if (!merged.headers.has(leaf.headerHash)) {
      if (ctx.onChainUnmerged.has(leaf.headerHash)) {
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
    if (journal !== undefined) {
      compared += 1;
      if (leaf.withdrawalsRoot !== journal.expected.withdrawals) {
        acc.failures.push(
          `${headerLabel}: withdrawals root differs (mmr=${leaf.withdrawalsRoot}, journal=${journal.expected.withdrawals})`,
        );
      }
      if (leaf.forcedTransactionsRoot !== journal.expected.forcedTransactions) {
        acc.failures.push(
          `${headerLabel}: forcedTransactions root differs (mmr=${leaf.forcedTransactionsRoot}, journal=${journal.expected.forcedTransactions})`,
        );
      }
    } else {
      acc.notes.push(
        `${headerLabel}: merged header without a local journal; roots not comparable`,
      );
    }
  }
  return finishCheck(
    "confirmed-mmr",
    acc,
    allowInFlight,
    `${plural(leaves.length, "confirmed MMR leaf", "confirmed MMR leaves")} reproduce ConfirmedState.mmr_root; ${plural(compared, "leaf")} equal the local expected event roots`,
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
