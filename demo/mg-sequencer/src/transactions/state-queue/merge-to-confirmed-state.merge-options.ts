import { type SubmitSlotSnapshot } from "@al-ft/midgard-core/ogmios-slot";
import { Effect, Metric } from "effect";

export const MERGE_CONFIRMATION_PROVIDER_RETRIES = 12;

export const mergeBlockCounter = Metric.counter("merge_block_count", {
  description: "A counter for tracking merged blocks",
  bigint: true,
  incremental: true,
});

export const mergeFailureCounter = Metric.counter("merge_failure_count", {
  description: "A counter for tracking merge failures",
  bigint: true,
  incremental: true,
});

export const mergeDurationTimer = Metric.timer(
  "merge_duration",
  "Duration of one merge attempt in milliseconds",
);

export type MergeOptions = {
  readonly referenceScriptsAddress?: string;
  readonly submitSlotSnapshot?: () => Effect.Effect<
    SubmitSlotSnapshot,
    unknown
  >;
};
