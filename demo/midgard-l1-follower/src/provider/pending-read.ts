import { createHash } from "node:crypto";

import type { L1NodeTransport } from "@al-ft/l1-node-transport";

import {
  decodePendingTransactions,
  type PendingTransaction,
} from "../mempool/overlay.js";
import type { FactStore } from "../store/fact-store.js";
import type { View } from "../types.js";
import {
  L1FollowerNotAtNodeTipError,
  L1ProviderTransientError,
} from "./errors.js";
import type { LedgerTip } from "./ledger-provider.js";
import { pendingOutsideFacts } from "./pending.js";

/**
 * The node's mempool at the follower's committed view: the ledger at the
 * node's tip with every local mempool transaction applied.
 *
 * One read lists the mempool, reads the node's tip, then reads the follower's
 * view, and accepts it only when the view matches that tip. A transaction that
 * landed before the listing is in the facts, and one that landed after it is
 * listed and in the facts (where the facts win), so no submitted transaction
 * disappears between the two.
 */

export type PendingAtTip = Readonly<{
  /** The follower's view, at the node's tip. */
  view: View;
  /** The node's mempool transactions the facts do not show applied, in mempool order. */
  pending: readonly PendingTransaction[];
}>;

export type PendingRead = Readonly<{
  /** One consistent read; throws `L1FollowerNotAtNodeTipError` if the view lags the tip. */
  atTip(): Promise<PendingAtTip>;
  /**
   * The pending transactions builders read against: reuses the memoized read
   * while the follower's view matches, else refreshes under tip retries.
   */
  latest(): Promise<readonly PendingTransaction[]>;
}>;

export type CreatePendingReadInput = Readonly<{
  store: FactStore;
  node: Pick<L1NodeTransport, "mempoolTxs">;
  /** The node's ledger tip (local state query). */
  nodeTip: () => Promise<Pick<LedgerTip, "slot" | "hash">>;
  /** Additional attempts on `L1FollowerNotAtNodeTipError` (default 2 = 3 total attempts). */
  retries?: number;
}>;

const DEFAULT_TIP_RETRIES = 2;

const viewKey = (view: View): string =>
  `${view.generation.toString()}:${view.point.slot.toString()}:${view.point.hash.toString("hex")}`;

const listingDigest = (txs: readonly Uint8Array[]): string => {
  const hash = createHash("sha256");
  const length = Buffer.allocUnsafe(4);
  for (const tx of txs) {
    length.writeUInt32BE(tx.length);
    hash.update(length).update(tx);
  }
  return hash.digest("hex");
};

const currentFollowerView = async (store: FactStore): Promise<View> => {
  const view = await store.currentView();
  if (view === null)
    throw new L1ProviderTransientError("follower", "not_initialized");
  return view;
};

/** Retries `attempt` when the follower view has not caught up to the node tip. */
export const withFollowerAtNodeTipRetries = async <T>(
  attempt: () => Promise<T>,
  retries = DEFAULT_TIP_RETRIES,
): Promise<T> => {
  let lastError: unknown;
  for (let i = 0; i <= retries; i++) {
    try {
      return await attempt();
    } catch (error) {
      if (!(error instanceof L1FollowerNotAtNodeTipError) || i === retries)
        throw error;
      lastError = error;
    }
  }
  throw lastError;
};

export const createPendingRead = (
  input: CreatePendingReadInput,
): PendingRead => {
  const retries = input.retries ?? DEFAULT_TIP_RETRIES;
  let memo:
    | Readonly<{ key: string; view: string; read: PendingAtTip }>
    | undefined;
  const atTip = async (): Promise<PendingAtTip> => {
    const listing = await input.node.mempoolTxs();
    const tip = await input.nodeTip();
    const view = await currentFollowerView(input.store);
    if (
      view.point.slot !== tip.slot ||
      view.point.hash.toString("hex") !== tip.hash
    )
      throw new L1FollowerNotAtNodeTipError(
        `the follower's view is at slot ${view.point.slot.toString()}, the node's tip at slot ${tip.slot.toString()}`,
      );
    const vKey = viewKey(view);
    const key = `${vKey}|${listingDigest(listing)}`;
    if (memo?.key === key) return memo.read;
    const read = Object.freeze({
      view,
      pending: await pendingOutsideFacts(
        input.store,
        decodePendingTransactions(listing),
      ),
    });
    memo = { key, view: vKey, read };
    return read;
  };
  return Object.freeze({
    atTip,
    latest: async () => {
      const last = memo;
      if (last !== undefined) {
        const view = await currentFollowerView(input.store);
        if (viewKey(view) === last.view) return last.read.pending;
      }
      return (await withFollowerAtNodeTipRetries(atTip, retries)).pending;
    },
  });
};
