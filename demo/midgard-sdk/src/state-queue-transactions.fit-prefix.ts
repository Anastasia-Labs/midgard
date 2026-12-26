import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { Effect } from "effect";

import { StateQueueError } from "./state-queue.js";

/** What a shorter prefix ran out of: the ledger's per-transaction limits,
 * which hold for every later build, or the wallet's funds, which do not. */
export type QueuePrefixLimit = "ledger" | "funds";

// Lucid reports both evaluator refusals and capacity failures at completion.
// Only capacity failures can be resolved by dropping the last few blocks.
const capacityLimit = (error: unknown): QueuePrefixLimit | undefined => {
  if (!(error instanceof StateQueueError)) return undefined;
  const detail = error.message.startsWith("E_MERGE_UPLC_EVAL_FAILED:")
    ? formatUnknownError(error.cause)
    : error.message;
  if (
    /Max transaction size of \d+ exceeded|execution went over budget|Merge input index exceeds one byte/.test(
      detail,
    )
  )
    return "ledger";
  return /wallet does not have enough funds/.test(detail) ? "funds" : undefined;
};

/** Try the whole prefix once. If it exceeds the ledger budget, keep the
 * largest locally evaluated build and submit only that transaction. `limit`
 * names what refused the next longer prefix, absent when the whole one fit. */
export const fitQueuePrefix = <A, E>(
  length: number,
  build: (count: number) => Effect.Effect<A, E>,
  firstReduction: "bisect" | "drop_one" = "bisect",
) =>
  Effect.gen(function* () {
    let lower = 0;
    let upper = length;
    let count = length;
    let best: A | undefined;
    // Each refusal lowers `upper`, so the last one is the shortest refused.
    let limit: QueuePrefixLimit | undefined;
    do {
      const result = yield* Effect.either(build(count));
      if (result._tag === "Right") {
        lower = count;
        best = result.right;
      } else {
        const refusedBy = capacityLimit(result.left);
        if (count <= 1 || refusedBy === undefined)
          return yield* Effect.fail(result.left);
        limit = refusedBy;
        upper = count - 1;
      }
      count =
        count === length && firstReduction === "drop_one"
          ? upper
          : Math.ceil((upper + lower) / 2);
    } while (lower < upper);
    return { built: best!, count: lower, limit };
  });
