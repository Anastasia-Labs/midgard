import { describe, expect, it } from "@effect/vitest";
import { Effect, Fiber, Option, Ref, Schedule, TestClock } from "effect";

import { nodeFibers } from "../src/commands/listen.node-fibers.js";
import {
  OPERATOR_REMOVED,
  type OperatorMembership,
  publishOperatorMembership,
  untilOperatorRemoved,
} from "../src/l1-operator-set/membership.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import {
  Globals,
  withL1ControlPlane,
} from "../src/services/globals.globals.js";
import {
  activeLivenessReasons,
  FIBER_HALT_SOURCES,
  HALT_POLL_MS,
  HaltSource,
  pausedWhileHalted,
} from "../src/services/liveness-halt.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";

const membership = (
  state: OperatorMembership["state"],
): OperatorMembership => ({ state, detail: `operator k is ${state}` });

const haltOf = (globals: Globals) =>
  Effect.map(Ref.get(globals.LIVENESS_REASONS), (reasons) =>
    reasons.get(HaltSource.operatorMembership),
  );

describe("operator membership holds duties", () => {
  it.effect(
    "raises operator_removed on removal and clears it on every other state",
    () =>
      Effect.gen(function* () {
        const globals = yield* Globals;
        // The startup default holds nothing: duties run until the first
        // operator-set read.
        expect(yield* Ref.get(globals.OPERATOR_MEMBERSHIP)).toBe("unknown");
        expect(yield* haltOf(globals)).toBeUndefined();

        yield* publishOperatorMembership(membership("removed"));
        expect(yield* Ref.get(globals.OPERATOR_MEMBERSHIP)).toBe("removed");
        expect(yield* haltOf(globals)).toBe(OPERATOR_REMOVED);
        // /readyz fails on every active liveness reason.
        const reasons = yield* activeLivenessReasons(globals);
        expect(reasons.map(({ reason }) => reason)).toContain(OPERATOR_REMOVED);

        for (const state of [
          "active",
          "awaiting_activation",
          "unknown",
        ] as const) {
          yield* publishOperatorMembership(membership("removed"));
          yield* publishOperatorMembership(membership(state));
          expect(yield* Ref.get(globals.OPERATOR_MEMBERSHIP)).toBe(state);
          expect(yield* haltOf(globals)).toBeUndefined();
        }
      }).pipe(Effect.provide(Globals.Default)),
  );

  it.effect("holds every duty while removed", () =>
    Effect.gen(function* () {
      const globals = yield* Globals;
      let ticks = 0;
      // Each held fiber's schedule, as `nodeFibers` runs it.
      const fibers = yield* Effect.forEach(
        Object.values(FIBER_HALT_SOURCES),
        (sources) =>
          Effect.fork(
            Effect.repeat(
              Effect.sync(() => {
                ticks += 1;
              }),
              pausedWhileHalted(Schedule.spaced("10 millis"), globals, sources),
            ),
          ),
      );
      yield* TestClock.adjust("10 millis");
      expect(ticks).toBeGreaterThan(0);

      yield* publishOperatorMembership(membership("removed"));
      const held = ticks;
      yield* TestClock.adjust("10 seconds");
      expect(ticks).toBe(held);
      for (const fiber of fibers) yield* Fiber.interrupt(fiber);
    }).pipe(Effect.provide(Globals.Default)),
  );

  it.effect(
    "runs no commit or merge tick in the node's roster while removed, and runs both once it is active",
    () =>
      Effect.gen(function* () {
        const globals = yield* Globals;
        // The commit fiber's first act is to warm its worker thread; keep
        // that thread out of this process.
        const quiet = {
          ...globals,
          COMMIT_WORKER: { ...globals.COMMIT_WORKER, warm: () => undefined },
        } as Globals;
        const roster = nodeFibers({
          nodeConfig: makeTestNodeConfig(),
          withMonitoring: false,
        });
        yield* Ref.set(globals.HEARTBEAT_BLOCK_COMMITMENT, 0);
        yield* Ref.set(globals.HEARTBEAT_MERGE, 0);
        const heartbeats = Effect.all([
          Ref.get(globals.HEARTBEAT_BLOCK_COMMITMENT),
          Ref.get(globals.HEARTBEAT_MERGE),
        ]);
        yield* publishOperatorMembership(membership("removed"));
        // The real fibers; each tick stamps its heartbeat, then fails on the
        // services this test leaves out, which the fiber logs and survives.
        const duties = yield* Effect.forEach(
          [roster.blockCommitment, roster.merge] as readonly Effect.Effect<
            void,
            never,
            unknown
          >[],
          (duty) =>
            Effect.fork(
              duty.pipe(
                Effect.provideService(Globals, quiet),
                Effect.provideService(NodeConfig, makeTestNodeConfig()),
              ) as Effect.Effect<unknown>,
            ),
        );
        yield* TestClock.adjust("1 minute");
        expect(yield* heartbeats).toEqual([0, 0]);

        yield* publishOperatorMembership(membership("active"));
        yield* TestClock.adjust(HALT_POLL_MS * 2);
        const [commit, merge] = yield* heartbeats;
        expect(commit).toBeGreaterThan(0);
        expect(merge).toBeGreaterThan(0);
        for (const duty of duties) yield* Fiber.interrupt(duty);
      }).pipe(Effect.provide(Globals.Default)),
  );

  it.effect("leaves non-duty L1 work to run while removed", () =>
    // The halt source holds the duties (see `FIBER_HALT_SOURCES`);
    // ingestion and the readiness refreshers keep the permit.
    Effect.gen(function* () {
      const globals = yield* Globals;
      yield* publishOperatorMembership(membership("removed"));
      let ran = false;
      yield* withL1ControlPlane(
        globals,
        { scope: "l1_provider_readiness_refresh" },
        Effect.sync(() => {
          ran = true;
        }),
      );
      expect(ran).toBe(true);
    }).pipe(Effect.provide(Globals.Default)),
  );
});

describe("operator membership ends the node", () => {
  it.effect(
    "ends the node's run one second after a published removal, with /readyz failing on it first",
    () =>
      Effect.gen(function* () {
        const globals = yield* Globals;
        const node = yield* Effect.fork(untilOperatorRemoved(Effect.never));
        yield* publishOperatorMembership(membership("removed"));
        const reasons = yield* activeLivenessReasons(globals);
        expect(reasons.map(({ reason }) => reason)).toContain(OPERATOR_REMOVED);
        yield* TestClock.adjust("999 millis");
        expect(Option.isNone(yield* Fiber.poll(node))).toBe(true);
        yield* TestClock.adjust("1 millis");
        // A clean end: the listen command exits with code 0.
        expect(yield* Fiber.join(node)).toBeUndefined();
      }).pipe(Effect.provide(Globals.Default)),
  );

  it.effect("never ends it while active, awaiting activation or unknown", () =>
    Effect.gen(function* () {
      const node = yield* Effect.fork(untilOperatorRemoved(Effect.never));
      for (const state of ["active", "awaiting_activation", "unknown"] as const)
        yield* publishOperatorMembership(membership(state));
      yield* TestClock.adjust("1 minute");
      expect(Option.isNone(yield* Fiber.poll(node))).toBe(true);
      yield* Fiber.interrupt(node);
    }).pipe(Effect.provide(Globals.Default)),
  );
});
