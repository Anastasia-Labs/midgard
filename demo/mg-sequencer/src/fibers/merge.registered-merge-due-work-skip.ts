import { submitLowerBoundSlot } from "@al-ft/midgard-core/ogmios-slot";
import { Effect } from "effect";

import { type StateQueueSnapshot } from "../services/landed-state-queue.js";
import { Lucid } from "../services/lucid.js";
import { type MergeReadinessStatus } from "../transactions/state-queue/merge-readiness.js";
import { type CanonicalMergeCandidateReadiness } from "../transactions/state-queue/merge-to-confirmed-state.fetch-canonical-merge-candidate-readiness.js";
import { mergeSemanticSkipResult } from "../transactions/state-queue/merge-to-confirmed-state.js";
import {
  checkSlotAwareDueWork,
  clearSlotAwareDueWork,
  listSlotAwareDueWork,
} from "./slot-aware-due-work.js";

/**
 * Background merge flow for confirmed state-queue blocks.
 *
 * The merge fiber uses the dedicated pre-bound `lucid.mergeApi` handle so
 * merges never contend with block commitment over `lucid.api`, the L1 control
 * plane, or the state-queue mutation lease.
 */

export type MergeActionResult =
  | {
      readonly status: "merged";
      readonly postMergeSnapshot: StateQueueSnapshot;
      readonly headerHash: string;
      readonly txHash: string;
      readonly trigger: "mature";
    }
  | {
      readonly status:
        | Exclude<MergeReadinessStatus, "ready">
        | "skipped_merge_landing_pending";
      readonly reason: string;
      readonly headerHash?: string;
      readonly queueLength?: number;
      readonly readyAfterUnixTime?: number;
      readonly nowUnixTime?: number;
    };

type CurrentMergeDueWorkEvidence = {
  readonly key: string;
  readonly dependencyKey: string;
  readonly invalidationKey: string;
  readonly headerHash: string;
  readonly validFromSlot: number;
  readonly targetSlot: number;
};

export const registeredMergeDueWorkSkip = (
  currentEvidence: CurrentMergeDueWorkEvidence,
): Effect.Effect<MergeActionResult | undefined, never, Lucid> =>
  Effect.gen(function* () {
    const entries = listSlotAwareDueWork().filter(
      (entry) => entry.kind === "merge_submit_validity",
    );
    if (entries.length === 0) {
      return undefined;
    }
    const lucid = yield* Lucid;
    const slotSnapshot = yield* Effect.either(lucid.submitSlotSnapshot());
    for (const entry of entries) {
      if (entry.key !== currentEvidence.key) {
        clearSlotAwareDueWork(entry.kind, entry.key);
        yield* Effect.logInfo(
          `🔸 Clearing stale merge due work before re-plan (key=${entry.key},current_key=${currentEvidence.key},header=${currentEvidence.headerHash},valid_from_slot=${currentEvidence.validFromSlot.toString()},target_slot=${currentEvidence.targetSlot.toString()}).`,
        );
        continue;
      }
      const decision = checkSlotAwareDueWork({
        kind: entry.kind,
        key: entry.key,
        // Merge due work waits for its validity lower bound, which the
        // mempool judges at the ledger tip.
        currentSlot:
          slotSnapshot._tag === "Right"
            ? submitLowerBoundSlot(slotSnapshot.right)
            : undefined,
        dependencyKey: currentEvidence.dependencyKey,
        invalidationKey: currentEvidence.invalidationKey,
      });
      switch (decision.status) {
        case "skip": {
          const reason = `merge_due_work_not_due,key=${entry.key},current_slot=${decision.currentSlot.toString()},due_slot=${entry.dueSlot.toString()},wait_ms=${entry.waitMs.toString()}`;
          yield* Effect.logInfo(`🔸 Skipping merge (${reason}).`);
          return {
            status: "skipped_oldest_block_local_ledger_not_ready",
            reason,
          } satisfies MergeActionResult;
        }
        case "due":
          yield* Effect.logInfo(
            `🔸 Waking merge due work (key=${entry.key},current_slot=${decision.currentSlot.toString()},due_slot=${entry.dueSlot.toString()}).`,
          );
          break;
        case "invalidated":
          yield* Effect.logInfo(
            `🔸 Clearing merge due work before re-plan (key=${entry.key},reason=${decision.reason}).`,
          );
          break;
        case "missing":
          break;
      }
    }
    return undefined;
  });

type SemanticCandidate = Extract<
  CanonicalMergeCandidateReadiness,
  { readonly status: "candidate" }
>;

type SemanticCandidateSkip = Exclude<
  SemanticCandidate["readiness"],
  { readonly status: "ready" }
>;

export const logSemanticSkip = (
  readiness: SemanticCandidateSkip,
): Effect.Effect<void> => {
  const message =
    readiness.status === "skipped_oldest_block_challenged"
      ? "oldest block has an active DA availability challenge"
      : readiness.status === "skipped_oldest_block_proven_fraud"
        ? "oldest block has completed fraud and requires state correction"
        : readiness.status === "skipped_oldest_block_event_orphaned"
          ? "oldest block is a landed own block whose event left the chain, or is built on one; it waits for a landed correction or a rollback that removes it"
          : "oldest block is not mature yet";
  return Effect.logInfo(
    `🔸 Skipping merge because ${message} (${readiness.reason}).`,
  );
};

export const mergeActionSemanticSkipResult = (
  readiness: SemanticCandidateSkip,
): MergeActionResult => mergeSemanticSkipResult(readiness) as MergeActionResult;

export type MergeTrigger = Extract<
  MergeActionResult,
  { readonly status: "merged" }
>["trigger"];

/** A merge transaction this attempt submitted; the attempt ends once the
 * follower's landed queue shows it. */
export type SubmittedMerge = {
  readonly status: "submitted";
  readonly count: number;
  readonly headerHash: string;
  readonly txHash: string;
  readonly startedAtMs: number;
  readonly trigger: MergeTrigger;
};
