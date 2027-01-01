import { Effect, Metric, Ref } from "effect";

import type { Globals } from "../services/globals.js";
import {
  clearLivenessIncident,
  COMMIT_DA_FRAME_EVENTS_OVERFLOW,
  COMMIT_DA_FRAME_SOURCE,
  raiseLivenessIncident,
} from "../services/liveness-halt.js";
import { type CommitDaFrameNotice } from "../workers/utils/commit-block-planner.commit-da-frame-notice.js";

export const commitDaFrameStageGauge = Metric.gauge(
  "midgard_commit_da_frame_stage_percent",
);
/**
 * Projects a commit worker's DA frame notice onto readiness. A block the frame
 * cannot admit raises a reason under `COMMIT_DA_FRAME_SOURCE`; a notice that
 * the frame admits this tick's block clears it. The worker posts that notice
 * too for a tick with no transaction or user event pending, since no block is
 * refused then. The source holds no fiber, so the commit loop keeps ticking and the tick
 * after the condition goes away clears the reason.
 */
export const applyCommitDaFrameNotice = (
  globals: Pick<Globals, "LIVENESS_REASONS" | "COMMIT_DA_FRAME_PRESSURE">,
  notice: CommitDaFrameNotice,
): Effect.Effect<void> =>
  Effect.gen(function* () {
    const pressure = notice.pressure;
    if (pressure !== undefined) {
      const prior = yield* Ref.get(globals.COMMIT_DA_FRAME_PRESSURE);
      const observedAtMs = Date.now();
      yield* Ref.set(
        globals.COMMIT_DA_FRAME_PRESSURE,
        pressure === null ? null : { ...pressure, observedAtMs },
      );
      for (const [kind, stage] of [
        ["candidate", pressure?.candidateStagePercent],
        ["required_work", pressure?.requiredWorkStagePercent],
      ] as const) {
        yield* Metric.set(
          Metric.tagged(commitDaFrameStageGauge, "kind", kind),
          stage ?? 0,
        );
      }
      if (
        pressure !== null &&
        (pressure.candidateStagePercent > 0 ||
          (pressure.requiredWorkStagePercent ?? 0) > 0) &&
        (prior?.candidateStagePercent !== pressure.candidateStagePercent ||
          prior?.requiredWorkStagePercent !== pressure.requiredWorkStagePercent)
      ) {
        yield* Effect.logWarning(
          `commit_da_frame_pressure candidate_stage_percent=${pressure.candidateStagePercent.toString()} required_work_stage_percent=${pressure.requiredWorkStagePercent?.toString() ?? "unknown"} candidate_inner_bytes_upper_bound=${pressure.candidateInnerBytesUpperBound.toString()} required_work_inner_bytes_upper_bound=${pressure.requiredWorkInnerBytesUpperBound?.toString() ?? "unknown"} effective_inner_limit=${pressure.effectiveInnerLimit.toString()}`,
        );
      }
    }
    // A failed additive bound check cannot clear an existing refusal. An
    // actual failed production cycle owns its worker reason.
    if (notice.status === "incomplete") return;
    yield* notice.status === "fits"
      ? clearLivenessIncident(globals, COMMIT_DA_FRAME_SOURCE)
      : raiseLivenessIncident(
          globals,
          COMMIT_DA_FRAME_SOURCE,
          COMMIT_DA_FRAME_EVENTS_OVERFLOW,
          notice.detail,
        );
  });
