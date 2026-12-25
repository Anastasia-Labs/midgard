import type { HeaderDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import type {
  WatcherAuthenticatedStateQueueObservation,
  WatcherReleasedHeaderProof,
  WatcherStateQueueHeaderObservation,
} from "@al-ft/midgard-replica/state-queue";

import { verificationRecorder } from "./fault-decision-bridge.classification-record.js";
import { coverageGapRecorder } from "./fault-decision-bridge.coverage-gaps.js";
import {
  authenticatedHeaderObservation,
  type BridgeDependencies,
} from "./fault-decision-bridge.selected-target.js";
import { unprovenMergeRecorder } from "./fault-decision-bridge.unproven-merges.js";

/**
 * A header that left the L1 queue at the watcher's release depth, merged
 * into confirmed state or removed, before this watcher classified it. No
 * fault proof can target it, and its public DA payload may already be
 * pruned, since retention drops a payload once its header leaves the queue.
 * Classification skips it before any DA read; the operations sink records
 * `unverified_merged` or `unverified_removed`, and the operator is warned,
 * once per header and L1 transaction. No decision is journaled and nothing
 * is deleted. A header whose last classification in this process found it
 * healthy merged verified: its `verified` record stands and nothing is
 * recorded for the merge. The same release and decision events drive the
 * `proof_family_coverage_gap` alert (`coverageGapRecorder`) and, for a
 * detected fault that merged, the `unproven_fault_merged` alert
 * (`unprovenMergeRecorder`). Each observation also clears every other
 * per-header alert of each header that left the queue (`perHeaderAlerts`),
 * as it does the coverage-gap alert.
 */
export const unverifiedMergedRecorder = (
  dependencies: Pick<
    BridgeDependencies,
    | "observationDigest"
    | "operationsSink"
    | "nowMs"
    | "monotonicNowMs"
    | "warn"
    | "readRecords"
    | "unprovenFaultMerges"
    | "perHeaderAlerts"
    | "daFetchAlert"
  >,
) => {
  const recorded = new Set<string>();
  // Queued headers whose latest decision since the last rollback was healthy;
  // one leaves the set once its merge is seen.
  const verified = new Set<string>();
  const coverageGaps = coverageGapRecorder(dependencies);
  const unproven = unprovenMergeRecorder(dependencies);
  const record = async (
    observation: WatcherAuthenticatedStateQueueObservation,
    header: WatcherStateQueueHeaderObservation,
    proof: WatcherReleasedHeaderProof,
  ): Promise<void> => {
    const removal = "removalTransactionHash" in proof ? proof : null;
    const transactionHash =
      "removalTransactionHash" in proof
        ? proof.removalTransactionHash
        : proof.mergeTransactionHash;
    const key = `${header.headerHash}:${transactionHash}`;
    if (proof.headerHash !== header.headerHash)
      throw new Error("release proof names another state-queue header");
    if (recorded.has(key)) return;
    if (verified.delete(header.headerHash) && removal === null) {
      recorded.add(key);
      return;
    }
    const subjectDigest = await dependencies.observationDigest(
      authenticatedHeaderObservation(observation, header),
    );
    const verification = verificationRecorder(dependencies, header.headerHash);
    if (removal === null) {
      verification.recordMerged(subjectDigest, transactionHash);
      await unproven.merged(header.headerHash, transactionHash);
    } else
      verification.recordRemoved(
        subjectDigest,
        transactionHash,
        removal.removalKind,
      );
    const lock = observation.finalizedCorrectionLock?.datum ?? "Idle";
    dependencies.warn?.(
      Object.freeze({
        event: removal === null ? "unverified_merged" : "unverified_removed",
        headerHash: header.headerHash,
        transactionHash,
        ...(removal === null ? {} : { removalKind: removal.removalKind }),
        // A merged Locked target leaves no runnable correction target.
        lockedCorrectionTarget:
          lock !== "Idle" &&
          lock.Locked.target_header_hash === header.headerHash,
      }),
    );
    recorded.add(key);
  };
  return Object.freeze({
    /** Records every released header of `observation`, in queue order. */
    recordAll: async (
      observation: WatcherAuthenticatedStateQueueObservation,
      released: ReadonlyMap<string, WatcherReleasedHeaderProof>,
    ): Promise<void> => {
      const queued = new Set(
        observation.finalizedHeaders.map(({ headerHash }) => headerHash),
      );
      if ([...released.keys()].some((headerHash) => !queued.has(headerHash)))
        throw new Error("release proof names a header outside the observation");
      unproven.reraise();
      for (const header of observation.finalizedHeaders) {
        const proof = released.get(header.headerHash);
        if (proof !== undefined) await record(observation, header, proof);
      }
      coverageGaps.reconcile(queued, released);
      for (const alert of dependencies.perHeaderAlerts ?? [])
        alert.reconcile(queued, released);
    },
    /** The header's latest decision: a classification, or the finding a
     * matured header kept through a rollback. */
    decided: (headerHash: string, decision: HeaderDecision): void => {
      if (decision.decision === "healthy") verified.add(headerHash);
      else verified.delete(headerHash);
      coverageGaps.decided(headerHash, decision);
      unproven.decided(headerHash, decision);
    },
    /** A rollback may return a header to the queue, and may move what its
     * healthy decision read: it is decided and recorded afresh. */
    reset: (): void => {
      recorded.clear();
      verified.clear();
      unproven.reset();
    },
  });
};
