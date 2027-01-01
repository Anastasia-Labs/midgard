/**
 * A watchdog tick that is slow between planning a strike and building it,
 * against the real compiled validators.
 *
 * The tick plans as of the L1 `slotNow`, then runs the strike gate, the
 * funding preflight and the reference-script reads before it builds. When
 * those take longer than the strike's validity window, a window chosen at
 * planning time has expired by the time the strike is built and submitted.
 * The strike's window is chosen when it is built, so a slow tick still
 * strikes.
 */
import "./helpers/follower-emulator-installed.js";

import * as SDK from "@al-ft/midgard-sdk/operators";
import { Effect, Ref } from "effect";
import { describe, expect, it } from "vitest";

import { makeOperatorWatchdogTick } from "../src/fibers/operator-watchdog.js";
import { Globals } from "../src/services/globals.globals.js";
import { planTakeoverProgram } from "../src/transactions/operators/takeover.js";
import { publishEmulatorOperatorSet } from "./helpers/emulator-operator-set.js";
import { runWithoutFollower } from "./helpers/intent-journal.js";
import {
  advanceEmulatorPastUnixTime,
  appointFirstSchedulerOperator,
  initOperatorInactivityFixture,
  shiftHolder,
  submitNeglectedDeposit,
} from "./helpers/operator-inactivity.js";
import { watchdogNodeLayer } from "./helpers/watchdog-node-layer.js";
import { resetApplicationTables } from "./utils.js";

/** Longer than the strike's validity window and its lower-bound backoff. */
const SLOW_STEP_MS = 4 * 60_000;

describe("operator watchdog slow tick", () => {
  it("strikes when the chain moves past the planned window before the strike is built", async () => {
    const fixture = await initOperatorInactivityFixture(2);
    const appointed = await appointFirstSchedulerOperator(fixture);
    const successor = fixture.operators.find(
      ({ keyHash }) => keyHash !== appointed.operatorKeyHash,
    )!;
    // The shift owes a deposit: the evidence every strike cites.
    await submitNeglectedDeposit(fixture);
    const early = await runWithoutFollower(
      planTakeoverProgram(fixture.lucid, fixture.contracts),
    );
    if (early.plan.kind !== "not-yet")
      throw new Error(`Expected a not-yet plan, got ${early.plan.kind}`);
    advanceEmulatorPastUnixTime(fixture.emulator, early.plan.thresholdMs);

    // The strike gate is the first step after planning: here it takes
    // `SLOW_STEP_MS` of chain time before it lets the strike through.
    const gatedAtMs: number[] = [];
    const slowTick = makeOperatorWatchdogTick(
      (nowMs) =>
        Effect.sync(() => {
          gatedAtMs.push(nowMs);
          fixture.emulator.awaitSlot(SLOW_STEP_MS / 1000);
          return { ok: true } as const;
        }),
      () => Effect.succeed(undefined),
    );
    const record = await runWithoutFollower(
      Effect.gen(function* () {
        yield* Effect.zipRight(
          resetApplicationTables,
          publishEmulatorOperatorSet(
            fixture.lucid,
            fixture.contracts,
            successor.keyHash,
          ),
        ).pipe(Effect.orDie);
        yield* slowTick;
        return (yield* Ref.get((yield* Globals).OPERATOR_WATCHDOG)).record;
      }).pipe(Effect.provide(watchdogNodeLayer(fixture, successor))),
    );

    // The tick reached the strike once, and the strike landed although the
    // chain had moved past any window chosen when the tick planned.
    expect(gatedAtMs).toHaveLength(1);
    expect(fixture.emulator.now() - gatedAtMs[0]!).toBeGreaterThanOrEqual(
      SLOW_STEP_MS,
    );
    expect(record.lastTakeoverKind).toBe("strike");
    expect(await shiftHolder(fixture)).toBe(successor.keyHash);
    const snapshot = await Effect.runPromise(
      SDK.fetchOperatorDirectoryTargetedProgram(
        fixture.lucid,
        fixture.contracts,
      ),
    );
    expect(
      SDK.findNodeByKey(snapshot.active, appointed.operatorKeyHash)?.active
        ?.inactivity_strikes,
    ).toBe(1n);
  }, 900_000);
});
