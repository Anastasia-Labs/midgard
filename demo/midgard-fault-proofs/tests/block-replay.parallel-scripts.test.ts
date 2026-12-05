import {
  type MidgardCekVerdictRequest,
  ScriptEvaluationIndeterminateError,
} from "@al-ft/midgard-validation/phase-b";
import { Cause, Deferred, Effect, Exit, Fiber } from "effect";
import { afterEach, describe, expect, it, vi } from "vitest";

const { evalHandler } = vi.hoisted(() => ({
  evalHandler: {
    fn: undefined as
      | ((run: MidgardCekVerdictRequest) => Effect.Effect<
          | {
              readonly kind: "accepted";
              readonly budget: {
                readonly cpu: bigint;
                readonly memory: bigint;
              };
            }
          | { readonly kind: "script_invalid"; readonly detail: string }
          | {
              readonly kind: "indeterminate";
              readonly detail: string;
              readonly cause?: unknown;
            }
        >)
      | undefined,
  },
}));

vi.mock("@al-ft/midgard-validation/phase-b", async (importOriginal) => {
  const actual =
    await importOriginal<typeof import("@al-ft/midgard-validation/phase-b")>();
  return {
    ...actual,
    evaluateMidgardCekVerdictAsync: (run: MidgardCekVerdictRequest) =>
      evalHandler.fn !== undefined
        ? evalHandler.fn(run)
        : actual.evaluateMidgardCekVerdictAsync(run),
  };
});

import { blockFault } from "../src/block-replay.faults.js";
import { makeParallelScriptReplay } from "../src/block-replay.parallel-scripts.js";

const previousConcurrency = process.env.MIDGARD_REPLAY_CONCURRENCY;

afterEach(() => {
  evalHandler.fn = undefined;
  if (previousConcurrency === undefined) {
    delete process.env.MIDGARD_REPLAY_CONCURRENCY;
  } else {
    process.env.MIDGARD_REPLAY_CONCURRENCY = previousConcurrency;
  }
});

const dummyRun = (index: bigint): MidgardCekVerdictRequest => ({
  scriptBytes: Buffer.alloc(0),
  scriptLanguage: "PlutusV3",
  contextCbor: Buffer.alloc(0),
  executionBudget: { cpu: 100n, memory: 100n },
  executionIndex: index,
  maxSteps: 1,
});

describe("parallel block script replay barrier", () => {
  it("runs forked scripts concurrently, surfaces same-step indeterminate before block faults, and interrupts remaining fibers on early failure", async () => {
    process.env.MIDGARD_REPLAY_CONCURRENCY = "2";
    const tx0 = "11".repeat(32);
    const tx1 = "22".repeat(32);
    let inFlight = 0;
    let peak = 0;
    let secondInterrupted = false;
    const bothStarted = Deferred.unsafeMake<void>(undefined as never);

    evalHandler.fn = (run) =>
      Effect.gen(function* () {
        inFlight += 1;
        peak = Math.max(peak, inFlight);
        if (inFlight === 2) {
          yield* Deferred.succeed(bothStarted, undefined);
        }
        if (run.executionIndex === 0n) {
          yield* Deferred.await(bothStarted);
          inFlight -= 1;
          return {
            kind: "indeterminate" as const,
            detail: "native evaluator fault",
          };
        }
        return yield* Effect.never.pipe(
          Effect.onInterrupt(() =>
            Effect.sync(() => {
              secondInterrupted = true;
              inFlight -= 1;
            }),
          ),
        );
      });

    const exit = await Effect.runPromiseExit(
      Effect.gen(function* () {
        const replay = yield* makeParallelScriptReplay(true);
        yield* replay.forkL2Script(tx0, dummyRun(0n));
        yield* replay.forkL2Script(tx1, dummyRun(1n));
        return yield* Effect.die(
          blockFault("same-step or later structural fault"),
        ).pipe(
          Effect.catchAllCause((cause) =>
            Cause.isInterruptedOnly(cause)
              ? Effect.failCause(cause)
              : Effect.gen(function* () {
                  yield* replay.verifyPending();
                  return yield* Effect.failCause(cause);
                }),
          ),
          Effect.zipRight(replay.verifyPending()),
          Effect.ensuring(replay.interruptAll()),
        );
      }),
    );

    expect(peak).toBe(2);
    expect(secondInterrupted).toBe(true);
    expect(Exit.isFailure(exit)).toBe(true);
    if (Exit.isFailure(exit)) {
      const failures = [...Cause.failures(exit.cause)];
      expect(failures).toHaveLength(1);
      expect(failures[0]).toBeInstanceOf(ScriptEvaluationIndeterminateError);
      expect((failures[0] as ScriptEvaluationIndeterminateError).txId).toEqual(
        Buffer.from(tx0, "hex"),
      );
    }
  });

  it("cancels pending scripts immediately on external interruption instead of joining them", async () => {
    process.env.MIDGARD_REPLAY_CONCURRENCY = "2";
    const started = Deferred.unsafeMake<void>(undefined as never);
    let cancelled = false;
    evalHandler.fn = () =>
      Deferred.succeed(started, undefined).pipe(
        Effect.zipRight(Effect.never),
        Effect.onInterrupt(() =>
          Effect.sync(() => {
            cancelled = true;
          }),
        ),
      );

    const exit = await Effect.runPromise(
      Effect.gen(function* () {
        const replay = yield* makeParallelScriptReplay(true);
        const fiber = yield* Effect.fork(
          Effect.gen(function* () {
            yield* replay.forkL2Script("aa".repeat(32), dummyRun(0n));
            yield* Effect.never;
          }).pipe(
            Effect.catchAllCause((cause) =>
              Cause.isInterruptedOnly(cause)
                ? Effect.failCause(cause)
                : Effect.gen(function* () {
                    yield* replay.verifyPending();
                    return yield* Effect.failCause(cause);
                  }),
            ),
            Effect.ensuring(replay.interruptAll()),
          ),
        );
        yield* Deferred.await(started);
        return yield* Fiber.interrupt(fiber);
      }),
    );

    expect(Exit.isInterrupted(exit)).toBe(true);
    expect(cancelled).toBe(true);
  });

  it("rejects as a block fault when a script exceeds its declared execution budget", async () => {
    const tx0 = "33".repeat(32);
    evalHandler.fn = () =>
      Effect.succeed({
        kind: "accepted",
        budget: { cpu: 101n, memory: 50n },
      });

    const exit = await Effect.runPromiseExit(
      Effect.gen(function* () {
        const replay = yield* makeParallelScriptReplay(true);
        yield* replay.forkL2Script(tx0, dummyRun(0n));
        yield* replay
          .verifyPending()
          .pipe(Effect.ensuring(replay.interruptAll()));
      }),
    );

    expect(Exit.isFailure(exit)).toBe(true);
    if (Exit.isFailure(exit)) {
      expect(Cause.pretty(exit.cause)).toContain(
        "foreign normal transaction was rejected by replay",
      );
    }
  });
});
