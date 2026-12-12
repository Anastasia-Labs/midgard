/**
 * Shared setup of the acceptance tests: the accept write as the tx-queue
 * processor calls it.
 */
import * as MempoolAcceptDB from "../../src/database/mempool-accept.js";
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
