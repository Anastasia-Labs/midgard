import { Effect } from "effect";

import type { PlannedCommitBatchSelection } from "../utils/commit-block-planner.js";

export const logDaPrefixPreselection = (plan: PlannedCommitBatchSelection) =>
  plan.prunedTxCount === 0
    ? Effect.void
    : Effect.logInfo(
        `🔹 Commit batch planner trimmed the selection to the DA frame tx_count=${plan.plan.selectedTxCount.toString()}, estimated_da_payload_bytes=${plan.plan.estimatedDaPayloadBytes.toString()}, pruned_tx_count=${plan.prunedTxCount.toString()}.`,
      );

export const logMpfProcessingFinished = (startedAtMs: number) =>
  Effect.sync(() => Date.now()).pipe(
    Effect.tap((finishedAtMs) =>
      Effect.logInfo(
        `pipeline_trace phase=mpf_processing_finished at_ms=${finishedAtMs.toString()} duration_ms=${Math.max(0, finishedAtMs - startedAtMs).toString()}`,
      ),
    ),
  );
