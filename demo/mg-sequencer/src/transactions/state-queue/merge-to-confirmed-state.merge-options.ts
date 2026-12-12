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

export type MergeErrorCode =
  | "E_MERGE_MISSING_BLOCK_TXS"
  | "E_MERGE_BLOCK_TX_DECODE_FAILED"
  | "E_MERGE_UPLC_EVAL_FAILED";

type MissingBlockTxsDiagnosis = {
  readonly reason: "DA_PAYLOAD_TX_PREIMAGES_INCOMPLETE";
  readonly txHashesFound: number;
  readonly txsResolved: number;
};

export const diagnoseMissingBlockTxs = (
  txHashesFound: number,
  txsResolved: number,
): MissingBlockTxsDiagnosis | undefined => {
  if (txsResolved !== txHashesFound) {
    return {
      reason: "DA_PAYLOAD_TX_PREIMAGES_INCOMPLETE",
      txHashesFound,
      txsResolved,
    };
  }
  return undefined;
};

export type MergeOptions = {
  readonly referenceScriptsAddress?: string;
  readonly submitSlotSnapshot?: () => Effect.Effect<
    SubmitSlotSnapshot,
    unknown
  >;
};
