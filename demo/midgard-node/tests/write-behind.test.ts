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

import type { WriteBehindItem } from "../src/services/write-behind.js";
import {
  persistWriteBehindInlineOverflowWithRetry,
  takeWriteBehindProjectionBatch,
} from "../src/services/write-behind.take-write-behind-projection-batch.js";

const deltaItem = (count: number): WriteBehindItem => ({
  kind: "tx_deltas",
  deltas: Array.from({ length: count }, (_, index) => ({
    txId: Buffer.alloc(32, index),
    spent: [],
    produced: [],
  })),
});

const addressItem = (count: number): WriteBehindItem => ({
  kind: "address_history",
  entries: Array.from({ length: count }, (_, index) => ({
    tx_id: Buffer.alloc(32, index),
    address: `addr_test_${index.toString()}`,
  })),
});

const rowCount = (items: readonly WriteBehindItem[]): number =>
  items.reduce(
    (sum, item) =>
      sum +
      (item.kind === "tx_deltas" ? item.deltas.length : item.entries.length),
    0,
  );

describe("write-behind row batching", () => {
  it("takes the cap from each projection in one transaction", () => {
    const result = takeWriteBehindProjectionBatch(
      [deltaItem(3), addressItem(4), deltaItem(2), addressItem(1)],
      4,
    );
    const deltaRows = result.batch
      .filter((item) => item.kind === "tx_deltas")
      .reduce((sum, item) => sum + item.deltas.length, 0);
    const addressRows = result.batch
      .filter((item) => item.kind === "address_history")
      .reduce((sum, item) => sum + item.entries.length, 0);
    expect(deltaRows).toBe(4);
    expect(addressRows).toBe(4);
    expect(rowCount(result.remaining)).toBe(2);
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
