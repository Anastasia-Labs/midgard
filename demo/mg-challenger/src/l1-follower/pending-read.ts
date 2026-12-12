import type { L1NodeTransport } from "@al-ft/l1-node-transport";
import {
  FraudProofL1CheckpointChangedError,
  FraudProofL1UnavailableError,
} from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import type { FactStore } from "@al-ft/midgard-l1-follower";
import {
  createPendingRead,
  L1FollowerNotAtNodeTipError,
  L1ProviderTransientError,
  type LedgerTip,
  type PendingAtTip,
  type PendingRead,
} from "@al-ft/midgard-l1-follower/provider";

import { withCheckpointRetries } from "./fault-proof-l1-source.chain.js";

/** The follower's view is not at the node's tip: the read retries. */
class WatcherFollowerNotAtNodeTipError extends FraudProofL1CheckpointChangedError {
  constructor(detail: string) {
    super(detail);
    this.name = "WatcherFollowerNotAtNodeTipError";
  }
}

export type WatcherPendingRead = PendingRead;

const translatePendingError = (error: unknown): never => {
  if (error instanceof L1FollowerNotAtNodeTipError)
    throw new WatcherFollowerNotAtNodeTipError(error.detail);
  if (
    error instanceof L1ProviderTransientError &&
    error.source === "follower" &&
    error.reason === "not_initialized"
  )
    throw new FraudProofL1UnavailableError("the L1 follower has no view yet", {
      cause: error,
    });
  throw error;
};

/**
 * Runs `attempt` under the checkpoint retries; a view still off the node's
 * tip after them is `FraudProofL1UnavailableError`.
 */
export const withNodeTipRetries = async <T>(
  attempt: () => Promise<T>,
): Promise<T> => {
  try {
    return await withCheckpointRetries(attempt);
  } catch (error) {
    if (error instanceof WatcherFollowerNotAtNodeTipError)
      throw new FraudProofL1UnavailableError(
        `the follower is not at the node's tip: ${error.message}`,
        { cause: error },
      );
    throw error;
  }
};

export const createWatcherPendingRead = (
  input: Readonly<{
    store: FactStore;
    node: Pick<L1NodeTransport, "mempoolTxs">;
    /** The node's ledger tip (local state query). */
    nodeTip: () => Promise<Pick<LedgerTip, "slot" | "hash">>;
  }>,
): WatcherPendingRead => {
  const base = createPendingRead(input);
  const atTip = async (): Promise<PendingAtTip> => {
    try {
      return await base.atTip();
    } catch (error) {
      return translatePendingError(error);
    }
  };
  return Object.freeze({
    atTip,
    latest: async () => {
      try {
        return await base.latest();
      } catch (error) {
        if (error instanceof L1FollowerNotAtNodeTipError)
          throw new FraudProofL1UnavailableError(
            `the follower is not at the node's tip: ${error.detail}`,
            { cause: error },
          );
        return translatePendingError(error);
      }
    },
  });
};
