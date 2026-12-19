import { Effect, Metric, Ref } from "effect";

import { Globals } from "../services/globals.globals.js";

/** Unmerged blocks and outstanding L1 submissions. */
const blocksInQueueGauge = Metric.gauge("blocks_in_queue", {
  description: "Current in-memory count of unmerged blocks in state queue",
  bigint: true,
});

const unconfirmedSubmittedBlockGauge = Metric.gauge(
  "unconfirmed_submitted_block_pending",
  {
    description: "1 when an L1 block submission is pending confirmation",
    bigint: true,
  },
);

const unconfirmedSubmittedBlockAgeGauge = Metric.gauge(
  "unconfirmed_submitted_block_age_ms",
  {
    description:
      "Age of the currently pending unconfirmed block submission in milliseconds",
  },
);

/**
 * Samples the queue-related global refs and publishes them as metrics.
 */
export const emitQueueStateMetrics = Effect.gen(function* () {
  const globals = yield* Globals;
  const blocksInQueue = yield* Ref.get(globals.BLOCKS_IN_QUEUE);
  const unconfirmedHash = yield* Ref.get(
    globals.UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH,
  );
  const unconfirmedSince = yield* Ref.get(
    globals.UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS,
  );

  const hasUnconfirmed = unconfirmedHash !== "";
  const unconfirmedAgeMs =
    hasUnconfirmed && unconfirmedSince > 0 ? Date.now() - unconfirmedSince : 0;

  yield* blocksInQueueGauge(Effect.succeed(BigInt(blocksInQueue)));
  yield* unconfirmedSubmittedBlockGauge(
    Effect.succeed(hasUnconfirmed ? 1n : 0n),
  );
  yield* unconfirmedSubmittedBlockAgeGauge(Effect.succeed(unconfirmedAgeMs));
});
