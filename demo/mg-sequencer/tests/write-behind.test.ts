import { it as effectIt } from "@effect/vitest";
import {
  Deferred,
  Duration,
  Effect,
  Fiber,
  Option,
  Ref,
  TestClock,
} from "effect";
import { describe, expect, it } from "vitest";

import {
  persistWriteBehindInlineOverflowWithRetry,
  takeWriteBehindProjectionBatch,
} from "../src/services/write-behind.take-write-behind-projection-batch.js";

const deltaChunk = (count: number) =>
  Array.from({ length: count }, (_, index) => ({
    txId: Buffer.alloc(32, index),
    spent: [],
    produced: [],
  }));

describe("write-behind row batching", () => {
  it("takes up to the row cap in one transaction", () => {
    const result = takeWriteBehindProjectionBatch(
      [deltaChunk(3), deltaChunk(2), deltaChunk(1)],
      4,
    );
    expect(result.batch.flat()).toHaveLength(4);
    expect(result.remaining.flat()).toHaveLength(2);
  });

  effectIt.effect(
    "retains inline overflow backpressure until a failed persistence retries successfully",
    () =>
      Effect.gen(function* () {
        const attempts = yield* Ref.make(0);
        const firstFailureObserved = yield* Deferred.make<void>();
        const retryStarted = yield* Deferred.make<void>();
        const allowRetryToPersist = yield* Deferred.make<void>();
        const persisted = yield* Ref.make(false);
        const persist = Effect.gen(function* () {
          const attempt = yield* Ref.updateAndGet(
            attempts,
            (current) => current + 1,
          );
          if (attempt === 1) {
            yield* Deferred.succeed(firstFailureObserved, undefined);
            return yield* Effect.fail("transient inline persistence failure");
          }
          yield* Deferred.succeed(retryStarted, undefined);
          yield* Deferred.await(allowRetryToPersist);
          yield* Ref.set(persisted, true);
        });

        const retryFiber = yield* Effect.fork(
          persistWriteBehindInlineOverflowWithRetry(persist, 10),
        );
        yield* Deferred.await(firstFailureObserved);
        expect(yield* Ref.get(persisted)).toBe(false);
        expect(Option.isNone(yield* Fiber.poll(retryFiber))).toBe(true);

        yield* TestClock.adjust(Duration.millis(10));
        yield* Deferred.await(retryStarted);
        expect(Option.isNone(yield* Fiber.poll(retryFiber))).toBe(true);
        yield* Deferred.succeed(allowRetryToPersist, undefined);
        yield* Fiber.join(retryFiber);

        expect(yield* Ref.get(attempts)).toBe(2);
        expect(yield* Ref.get(persisted)).toBe(true);
      }),
  );
});
