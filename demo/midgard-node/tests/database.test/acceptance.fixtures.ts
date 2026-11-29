/**
 * Shared setup of the acceptance tests: the accept write as the tx-queue
 * processor calls it, and a bounded pending pool.
 */
import * as MempoolAcceptDB from "../../src/database/mempool-accept.js";
import { makePendingPool } from "../../src/services/pending-pool.js";
import { ProcessedTx } from "../../src/utils.js";

/** Accepts `txs` as the tx-queue processor accepts a validated batch. */
export const accept = (txs: readonly ProcessedTx[]) =>
  MempoolAcceptDB.acceptTxs(
    txs.map((tx) => ({ tx, submitSource: "native" as const })),
  );

/** A tx with no ledger effects, as the accept write takes it. */
export const withoutEffects = (tx: {
  readonly txId: Buffer;
  readonly txCbor: Buffer;
}): ProcessedTx => ({
  txId: tx.txId,
  txCbor: tx.txCbor,
  spent: [],
  produced: [],
});

/** A pool bounded at `maxTxs` and `maxBytes`; `/submit` may fill 80 % of
 * each. */
export const poolOf = (maxTxs: number, maxBytes = 1 << 30) =>
  makePendingPool({ maxTxs, maxBytes, retryBaseMs: 1, retryMaxMs: 1 });
