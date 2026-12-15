import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { Effect } from "effect";

import { StateQueueError } from "./state-queue.js";

// Lucid reports both evaluator refusals and capacity failures at completion.
// Only capacity failures can be resolved by dropping the last few blocks.
const exceedsCapacity = (error: unknown): boolean => {
  if (!(error instanceof StateQueueError)) return false;
  const detail = error.message.startsWith("E_MERGE_UPLC_EVAL_FAILED:")
    ? formatUnknownError(error.cause)
    : error.message;
  return /Max transaction size of \d+ exceeded|execution went over budget|wallet does not have enough funds|Merge input index exceeds one byte/.test(
    detail,
  );
};

/** Try the whole prefix once. If it exceeds the ledger budget, keep the
 * largest locally evaluated build and submit only that transaction. */
export const fitQueuePrefix = <A, E>(
  length: number,
  build: (count: number) => Effect.Effect<A, E>,
) =>
  Effect.gen(function* () {
    let lower = 0;
    let upper = length;
    let count = length;
    let best: A | undefined;
    do {
      const result = yield* Effect.either(build(count));
      if (result._tag === "Right") {
        lower = count;
        best = result.right;
      } else {
        if (count <= 1 || !exceedsCapacity(result.left))
          return yield* Effect.fail(result.left);
        upper = count - 1;
      }
      count = Math.ceil((upper + lower) / 2);
    } while (lower < upper);
    return { built: best!, count: lower };
  });
