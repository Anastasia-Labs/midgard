import { Effect } from "effect";

import type { processMpfs } from "../mpf/index.js";
import type { NotifyCommitWorkerParent } from "./commit-block-header.commit-explicit-block-header-program.js";
import { CommitWorkerInvariantError } from "./commit-block-header.pending-user-event-counts-up-to.js";
import { attributeDaFrameRefusal } from "./commit-block-header/commit-da-oversize-eviction.js";
import {
  daFrameRefusal,
  measureCommitDaPayloadUpperBound,
} from "./commit-block-header/submission.assert-pre-submit-da-payload-size.js";
import type { AdditiveCommitFramePlan } from "./utils/commit-block-planner.additive-frame.js";
import { commitDaFrameNoticeForOutcome } from "./utils/commit-block-planner.commit-da-frame-notice.js";

/** Check the candidate against its additive budget and the block limit.
 * The encoded entries have an exact size even before the header is built. */
export const verifyAdditiveCommitDaFrame = (input: {
  readonly processed: Effect.Effect.Success<ReturnType<typeof processMpfs>>;
  readonly additivePlan: Extract<AdditiveCommitFramePlan, { kind: "selected" }>;
  readonly daFrameInnerLimit: number;
  readonly daFrameLimitBytes?: number;
  readonly notifyParent: NotifyCommitWorkerParent | undefined;
}) =>
  Effect.gen(function* () {
    const { processed, additivePlan, daFrameInnerLimit, notifyParent } = input;
    const measurement = yield* measureCommitDaPayloadUpperBound(
      processed,
      processed.normalDaSavings,
    );
    const actualUpperBound = measurement?.innerBytesUpperBound;
    const hasCompleteBound =
      actualUpperBound !== undefined &&
      BigInt(actualUpperBound) <= additivePlan.upperBoundBytes;
    if (
      measurement === undefined ||
      !hasCompleteBound ||
      (additivePlan.rescue === undefined &&
        actualUpperBound > daFrameInnerLimit)
    ) {
      const notice = commitDaFrameNoticeForOutcome({
        outcome: "incomplete",
        measurement,
        maxInnerBytes: daFrameInnerLimit,
      });
      if (notifyParent !== undefined) yield* notifyParent(notice);
      yield* Effect.logError(
        "Conservative additive DA bound failed its material check",
      ).pipe(
        Effect.annotateLogs({
          alarm: "da_additive_bound_defect",
          planned_bytes: additivePlan.upperBoundBytes.toString(),
          measured_bytes: actualUpperBound ?? "missing",
        }),
      );
      return yield* Effect.fail(
        new CommitWorkerInvariantError({
          message:
            "da_additive_bound_defect: selected source material exceeds its conservative frame budget",
        }),
      );
    }
    if (actualUpperBound > daFrameInnerLimit) {
      const failure = daFrameRefusal(actualUpperBound, daFrameInnerLimit);
      if (notifyParent !== undefined)
        yield* notifyParent(
          commitDaFrameNoticeForOutcome({
            outcome: "incomplete",
            measurement,
            maxInnerBytes: daFrameInnerLimit,
          }),
        );
      yield* Effect.logError(failure.message).pipe(
        Effect.annotateLogs({
          alarm:
            additivePlan.rescue === "whole_instant"
              ? "catch_up_whole_instant_frame_hold"
              : "ordinary_single_frame_hold",
        }),
      );
      return yield* attributeDaFrameRefusal(failure, {
        processedMempoolTxs: processed.processedMempoolTxs,
        includedDepositEntries: processed.includedDepositEntries,
        includedWithdrawalEntries: processed.includedWithdrawalEntries,
        includedForcedTransactionEntries:
          processed.includedForcedTransactionEntries,
        maxFrameBytes: input.daFrameLimitBytes,
      });
    }
    const notice = commitDaFrameNoticeForOutcome({
      outcome: "fits",
      measurement,
      maxInnerBytes: daFrameInnerLimit,
    });
    if (notifyParent !== undefined) yield* notifyParent(notice);
    return { entries: measurement.entries, bytes: actualUpperBound };
  });
