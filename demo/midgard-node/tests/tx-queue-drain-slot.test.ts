import { Effect, Exit, Ref } from "effect";
import { describe, expect, it } from "vitest";

import {
  requestTxQueueProcessorWakeup,
  txQueueProcessorDrainOnce,
} from "../src/fibers/tx-queue-processor.tx-queue-processor-drain-once.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import { BatchSql } from "../src/services/database.js";
import { Globals } from "../src/services/globals.globals.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";

// Each case fails or stalls right after the slot claim, so the drain loop and
// the services only it uses never run.
const runDrain = <A, E>(
  effect: (globals: Globals) => Effect.Effect<A, E, Globals | NodeConfig>,
) =>
  Effect.runPromise(
    Effect.gen(function* () {
      const globals = yield* Globals;
      const result = yield* effect(globals);
      return {
        result,
        active: yield* Ref.get(globals.TX_QUEUE_PROCESSOR_ACTIVE),
      };
    }).pipe(
      Effect.provide(Globals.Default),
      Effect.provideService(
        NodeConfig,
        makeTestNodeConfig({
          VALIDATION_DRAIN_LOOPS: 2,
        }),
      ),
    ),
  );

const drainOnce = (afterSlotClaimed: () => Effect.Effect<void>) =>
  txQueueProcessorDrainOnce({ afterSlotClaimed }) as Effect.Effect<
    void,
    unknown,
    Globals | NodeConfig
  >;

describe("claiming a slot before the release is attached", () => {
  // The pre-fix shape: the release is attached only after the window.
  const claimThenEnsure = (
    slots: Ref.Ref<number>,
    window: Effect.Effect<void>,
  ) =>
    Effect.gen(function* () {
      yield* Ref.update(slots, (n) => n + 1);
      yield* window;
      yield* Effect.void.pipe(Effect.ensuring(Ref.update(slots, (n) => n - 1)));
    });

  it("leaks the slot when a defect strikes in the window", async () => {
    const leaked = await Effect.runPromise(
      Effect.gen(function* () {
        const slots = yield* Ref.make(0);
        yield* claimThenEnsure(slots, Effect.die("defect")).pipe(Effect.exit);
        return yield* Ref.get(slots);
      }),
    );
    expect(leaked).toBe(1);
  });
});

describe("tx-queue drain slot", () => {
  it("returns the slot when a defect strikes right after the claim", async () => {
    const { result, active } = await runDrain(() =>
      drainOnce(() => Effect.die("injected defect")).pipe(Effect.exit),
    );
    expect(Exit.isFailure(result)).toBe(true);
    expect(active).toBe(0);
  });

  it("returns every slot when a sibling's failure interrupts a drain inside the window", async () => {
    const { result, active } = await runDrain(() =>
      Effect.all(
        [
          drainOnce(() =>
            Effect.sleep(5).pipe(Effect.zipRight(Effect.die("x"))),
          ),
          drainOnce(() => Effect.never),
        ],
        { concurrency: "unbounded" },
      ).pipe(Effect.exit),
    );
    expect(Exit.isFailure(result)).toBe(true);
    expect(active).toBe(0);
  });

  it("claims nothing when every slot is taken, and leaves the count alone", async () => {
    const { result, active } = await runDrain((globals) =>
      Ref.set(globals.TX_QUEUE_PROCESSOR_ACTIVE, 2).pipe(
        Effect.zipRight(drainOnce(() => Effect.die("never reached"))),
        Effect.exit,
      ),
    );
    expect(Exit.isSuccess(result)).toBe(true);
    expect(active).toBe(2);
  });

  it("coalesces event wakeups in place when all drain slots are busy without forking", async () => {
    const { result, active } = await runDrain((globals) =>
      Effect.gen(function* () {
        yield* Ref.set(globals.TX_QUEUE_PROCESSOR_ACTIVE, 2);
        const before = yield* Ref.get(globals.TX_QUEUE_WAKE_GENERATION);
        // No SqlClient/Lucid/etc. are provided: if wakeup forked a drain loop
        // instead of coalescing, Effect would fail missing required services.
        yield* (
          requestTxQueueProcessorWakeup as unknown as Effect.Effect<
            void,
            never,
            Globals | NodeConfig | BatchSql
          >
        ).pipe(Effect.provideService(BatchSql, {} as never));
        const after = yield* Ref.get(globals.TX_QUEUE_WAKE_GENERATION);
        return { before, after };
      }),
    );
    expect(result.after).toBe(result.before + 1n);
    expect(active).toBe(2);
  });
});
