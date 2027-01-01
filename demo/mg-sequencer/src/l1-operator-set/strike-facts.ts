/**
 * What the operator watchdog reads of the landed state queue so it never
 * strikes progress: when the tail was committed, and whether commits are
 * halted while fraud or correction-lock removal is in progress. The strike
 * validator checks neither; both are this node's policy.
 */
import type * as SDK from "@al-ft/midgard-sdk/core";

import type {
  LandedStateQueue,
  LandedStateQueueBoundary,
} from "../l1-state-queue/index.js";
import {
  landedTail,
  stateQueueElementHasProvenFraud,
} from "../l1-state-queue/landed.js";

export type StateQueueStrikeFacts = Readonly<{
  /** The tail node's `block_time`; null when the tail is the root. */
  tailBlockTimeMs: bigint | null;
  /**
   * True while appends are halted because a live queue node carries a
   * completed fraud proof (`proven_fraud != null`) or `correction_lock` is
   * locked (`datum != "Idle"`). A `Challenged` head does not halt appends.
   */
  appendHalted: boolean;
}>;

/** The strike facts of a healthy landed queue; null for an unhealthy one. */
export const stateQueueStrikeFactsOf = (
  queue: LandedStateQueue | LandedStateQueueBoundary,
  correctionLock?: SDK.CorrectionLockUTxO | null,
): StateQueueStrikeFacts | null => {
  if (!queue.healthy) return null;
  const tail = "tail" in queue ? queue.tail : landedTail(queue);
  if (tail === null) return null;
  const hasProvenFraud =
    "hasProvenFraud" in queue
      ? queue.hasProvenFraud
      : queue.nodes.some(stateQueueElementHasProvenFraud);
  const correctionLocked =
    correctionLock !== undefined &&
    correctionLock !== null &&
    correctionLock.datum !== "Idle";
  return {
    tailBlockTimeMs: tail === queue.root ? null : tail.blockTimeMs,
    appendHalted: hasProvenFraud || correctionLocked,
  };
};
