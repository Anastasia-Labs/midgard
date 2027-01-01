/**
 * The operator watchdog's forced retirement, planned from the operator set
 * the follower-change driver publishes, against the real compiled validators.
 *
 * Companion suite `operator-watchdog-force-retire-anchor-emulator.test.ts`
 * covers forced retirement after an already-retired lower key and the
 * retired-operators validator's refusal of the root as anchor.
 */
import "./helpers/follower-emulator-installed.js";

import * as SDK from "@al-ft/midgard-sdk/operators";
import { Effect, Ref } from "effect";
import { describe, expect, it, vi } from "vitest";

import { operatorWatchdogTick } from "../src/fibers/operator-watchdog.js";
import { clearSlotAwareDueWork } from "../src/fibers/slot-aware-due-work.js";
import { OPERATOR_REMOVED } from "../src/l1-operator-set/membership.js";
import { Globals } from "../src/services/globals.globals.js";
import { HaltSource } from "../src/services/liveness-halt.js";
import { planTakeoverProgram } from "../src/transactions/operators/takeover.js";
import { withoutFollowerJournal } from "./helpers/intent-journal.js";
import {
  advanceEmulatorPastUnixTime,
  fetchInactivityDirectorySnapshot,
  initMaxStruckTwoOperatorFixture,
  submitInactivityStrike,
} from "./helpers/operator-inactivity.js";
import {
  forceRetireNodeHarness,
  PATIENCE_MS,
} from "./helpers/operator-watchdog-force-retire-harness.js";

// The fixture deployment's economics; the watchdog reads them from the
// finalized deployment manifest, which an emulator fixture has none of.
vi.mock("../src/transactions/operators/exit.js", async (importOriginal) => {
  const { Effect: E } = await import("effect");
  const original =
    await importOriginal<
      typeof import("../src/transactions/operators/exit.js")
    >();
  return {
    ...original,
    configuredOperatorEconomicsProgram: E.succeed({
      requiredBondLovelace: 900_000_000n,
      slashingPenaltyLovelace: 500_000_000n,
      inactivitySlashingPenaltyLovelace: 100_000_000n,
      fraudProverRewardLovelace: 400_000_000n,
    }),
  };
});

describe("operator watchdog forced retirement from the operator set", () => {
  it("force-retires a capped operator on an idle network with the anchor read by asset name, refuses without one or on a stale set, and the retired operator reads operator_removed", async () => {
    const { fixture, struck, holder } = await initMaxStruckTwoOperatorFixture();
    const target = struck.keyHash;
    const submitter = holder;
    // Two operators rotate the shift: the target reached the cap with the
    // shift on the submitter, whose strike hands it back to the target.
    await submitInactivityStrike(fixture);
    const exhausted = await Effect.runPromise(
      withoutFollowerJournal(
        planTakeoverProgram(fixture.lucid, fixture.contracts),
      ),
    );
    if (exhausted.plan.kind !== "strikes-exhausted")
      throw new Error(`Expected strikes-exhausted, got ${exhausted.plan.kind}`);
    expect(exhausted.plan.currentOperator).toBe(target);
    advanceEmulatorPastUnixTime(
      fixture.emulator,
      exhausted.plan.shiftStartMs + BigInt(PATIENCE_MS) + 1n,
    );

    const { runAs, publishSetAs, retiredKeys, dueReasons } =
      forceRetireNodeHarness(fixture);

    clearSlotAwareDueWork("operator_watchdog", "takeover");
    const outcome = await runAs(
      submitter,
      Effect.gen(function* () {
        const globals = yield* Globals;
        yield* publishSetAs(submitter.keyHash);
        const published = (yield* Ref.get(globals.OPERATOR_SET))!;
        // The set holds no retired node; the anchor is read on demand.
        const anchor = yield* Effect.promise(() =>
          published.retiredInsertionAnchor(target),
        );

        // Refusal: an anchor read that finds nothing submits nothing.
        yield* Ref.set(globals.OPERATOR_SET, {
          ...published,
          retiredInsertionAnchor: () => Promise.resolve(null),
        });
        yield* operatorWatchdogTick;
        const withoutAnchor = (yield* Ref.get(globals.OPERATOR_WATCHDOG))
          .record;
        const retiredWithoutAnchor = yield* Effect.promise(retiredKeys);
        // The failure set a retry on the backoff; the next tick is that retry.
        const withoutAnchorDue = dueReasons();
        clearSlotAwareDueWork("operator_watchdog", "takeover");

        // Honest, on a network with nothing undelivered: forced retirement
        // asks only for the strike cap, so the watchdog retires the operator
        // with no event to cite, the anchor read by asset name.
        yield* Ref.set(globals.OPERATOR_SET, {
          ...published,
          neglectedUserEvent: () => Promise.resolve(null),
        });
        yield* operatorWatchdogTick;
        const honest = (yield* Ref.get(globals.OPERATOR_WATCHDOG)).record;
        const retiredAfter = yield* Effect.promise(retiredKeys);

        // Refusal: the same set again (the follower has not seen the
        // retirement land) rebuilds nothing on the scheduler it spent.
        clearSlotAwareDueWork("operator_watchdog", "takeover");
        yield* operatorWatchdogTick;
        const stale = (yield* Ref.get(globals.OPERATOR_WATCHDOG)).record;
        return {
          anchor,
          withoutAnchor,
          retiredWithoutAnchor,
          withoutAnchorDue,
          honest,
          retiredAfter,
          stale,
          staleDue: dueReasons(),
        };
      }),
    );

    // The only retired node is the root: the anchor is it.
    expect(outcome.anchor?.datum.key).toBe("Empty");
    expect(outcome.withoutAnchor.lastSkipReason).toBe("submission_failed");
    expect(outcome.withoutAnchor.lastTakeoverTxHash).toBeNull();
    expect(outcome.retiredWithoutAnchor).toEqual([]);
    expect(outcome.withoutAnchorDue).toEqual(["takeover_retry_backoff"]);

    expect(outcome.honest.lastTakeoverKind).toBe("force_retire");
    expect(outcome.honest.lastTakeoverTxHash).not.toBeNull();
    expect(outcome.retiredAfter).toEqual([target]);

    expect(outcome.stale.lastTakeoverTxHash).toBe(
      outcome.honest.lastTakeoverTxHash,
    );
    expect(outcome.staleDue).toEqual(["operator_set_behind_own_takeover"]);

    // The retired operator's node reads removed, the submitter's
    // reads active.
    const removed = await runAs(
      struck,
      Effect.gen(function* () {
        const globals = yield* Globals;
        yield* publishSetAs(target);
        return {
          membership: yield* Ref.get(globals.OPERATOR_MEMBERSHIP),
          reason: (yield* Ref.get(globals.LIVENESS_REASONS)).get(
            HaltSource.operatorMembership,
          ),
        };
      }),
    );
    expect(removed).toEqual({
      membership: "removed",
      reason: OPERATOR_REMOVED,
    });
    const active = await runAs(
      submitter,
      Effect.gen(function* () {
        const globals = yield* Globals;
        yield* publishSetAs(submitter.keyHash);
        return {
          membership: yield* Ref.get(globals.OPERATOR_MEMBERSHIP),
          reason: (yield* Ref.get(globals.LIVENESS_REASONS)).get(
            HaltSource.operatorMembership,
          ),
        };
      }),
    );
    expect(active).toEqual({ membership: "active", reason: undefined });
    expect(
      SDK.findNodeByKey(
        (await fetchInactivityDirectorySnapshot(fixture)).active,
        target,
      ),
    ).toBeUndefined();
  }, 900_000);
});
