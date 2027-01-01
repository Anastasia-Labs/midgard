/**
 * Shared HTTP failure responses for the command server, so route handlers
 * share one failure shape and status code.
 */
import { HttpServerResponse } from "@effect/platform";
import type { HttpBodyError } from "@effect/platform/HttpBody";
import { Effect } from "effect";

/** The 500 JSON response for a failed route. */
export const internalError500: Effect.Effect<
  HttpServerResponse.HttpServerResponse,
  HttpBodyError,
  never
> = Effect.gen(function* () {
  yield* Effect.logInfo({ error_code: "E_HTTP_INTERNAL" });
  return yield* HttpServerResponse.json(
    {
      error: "Request could not be completed",
      error_code: "E_HTTP_INTERNAL",
    },
    { status: 500 },
  );
});

/** The 500 JSON response for a state-queue read failure. */
export const stateQueueUnavailable500: Effect.Effect<
  HttpServerResponse.HttpServerResponse,
  HttpBodyError,
  never
> = Effect.gen(function* () {
  yield* Effect.logInfo({ error_code: "E_STATE_QUEUE_UNAVAILABLE" });
  return yield* HttpServerResponse.json(
    {
      error: "State queue is unavailable",
      error_code: "E_STATE_QUEUE_UNAVAILABLE",
    },
    { status: 500 },
  );
});
