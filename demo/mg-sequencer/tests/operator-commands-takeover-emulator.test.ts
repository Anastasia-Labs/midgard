/**
 * Node-side operator takeover planning, inactivity strike submission, forced
 * retirement, and journaled intent replay against the real compiled validators
 * in the emulator. Companion to `operator-commands-emulator.test.ts`.
 */
import "./helpers/follower-emulator-installed.js";

import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { OperatorExitRefusal } from "../src/transactions/operators/exit.resolve-operator-script-refs-program.js";
import {
  recoverOperatorBondProgram,
  retireOperatorProgram,
} from "../src/transactions/operators/exit.retire-operator-program.js";
import {
  planTakeoverProgram,
  submitInactivityStrikeProgram,
} from "../src/transactions/operators/takeover.js";
import {
  drainJournaledWithoutFollower,
  runWithoutFollower,
  withoutFollowerJournal,
} from "./helpers/intent-journal.js";
import {
  expectReplayedFamilies,
  walletReplayConfig,
} from "./helpers/intent-journal-replay.expect.js";
import { replayJournaledOnFollower } from "./helpers/intent-journal-replay.js";
import {
  expectProgramRefusal,
  OPERATOR_COMMANDS_ECONOMICS,
  operatorStatusReport,
  plannedDirectorySnapshot,
  retiredBondOf,
} from "./helpers/operator-commands-emulator-harness.js";
import {
  advanceEmulatorPastUnixTime,
  appointFirstSchedulerOperator,
  initOperatorInactivityFixture,
  strikeOperatorToMaxStrikes,
  submitNeglectedDeposit,
} from "./helpers/operator-inactivity.js";

describe("takeover planning, strike, and forced retirement", () => {
  it("plans not-yet before the threshold, strikes after it, and force-retires at the strike limit", async () => {
    const fixture = await initOperatorInactivityFixture(2);
    drainJournaledWithoutFollower();
    const appointed = await appointFirstSchedulerOperator(fixture);
    const successor = fixture.operators.find(
      ({ keyHash }) => keyHash !== appointed.operatorKeyHash,
    )!;
    const successorLucid = await fixture.lucidFor(successor.keyHash);
    // The shift owes a deposit; without one it could never be struck.
    await submitNeglectedDeposit(fixture);

    const early = await runWithoutFollower(
      planTakeoverProgram(successorLucid, fixture.contracts),
    );
    expect(early.plan.kind).toBe("not-yet");
    if (early.plan.kind !== "not-yet") {
      throw new Error("unreachable");
    }
    expect(early.plan.currentOperator).toBe(appointed.operatorKeyHash);

    advanceEmulatorPastUnixTime(fixture.emulator, early.plan.thresholdMs);
    const due = await runWithoutFollower(
      planTakeoverProgram(successorLucid, fixture.contracts),
    );
    expect(due.plan.kind).toBe("ready");
    if (due.plan.kind !== "ready") {
      throw new Error("unreachable");
    }
    expect(due.plan.newOperatorKey).toBe(successor.keyHash);
    const strike = await runWithoutFollower(
      submitInactivityStrikeProgram(
        successorLucid,
        fixture.contracts,
        fixture.referenceScriptsAddress,
        { ...due, plan: due.plan },
        { awaitLowerBound: true },
      ),
    );
    expect(strike.skippedOperator).toBe(appointed.operatorKeyHash);
    expect(strike.newOperator).toBe(successor.keyHash);
    expect(strike.struckInactivityStrikes).toBe(1n);
    const struck = await operatorStatusReport(
      fixture,
      appointed.operatorKeyHash,
    );
    expect(struck.inactivityStrikes).toBe(1);
    expect(struck.scheduler.holdsShift).toBe(false);
    expect(
      (await operatorStatusReport(fixture, successor.keyHash)).scheduler
        .holdsShift,
    ).toBe(true);

    // Forced retirement is refused locally below the strike limit.
    const tooEarly = await expectProgramRefusal(
      withoutFollowerJournal(
        retireOperatorProgram(
          successorLucid,
          fixture.contracts,
          fixture.referenceScriptsAddress,
          {
            mode: "forced-inactivity",
            ...(await plannedDirectorySnapshot(fixture)),
            operatorKeyHash: appointed.operatorKeyHash,
            economics: OPERATOR_COMMANDS_ECONOMICS,
          },
        ),
      ),
    );
    expect(tooEarly).toBeInstanceOf(OperatorExitRefusal);
    expect((tooEarly as Error).message).toMatch(/forced retirement needs 5/);

    const exhausted = await strikeOperatorToMaxStrikes(
      fixture,
      appointed.operatorKeyHash,
    );
    expect(exhausted.inactivityStrikes).toBe(SDK.MAX_INACTIVITY_STRIKES);
    const atLimit = await operatorStatusReport(
      fixture,
      appointed.operatorKeyHash,
    );
    expect(atLimit.inactivityStrikes).toBe(5);

    // Past the cap the voluntary verb is refused before anything is built.
    const appointedLucid = await fixture.lucidFor(appointed.operatorKeyHash);
    const capped = await runWithoutFollower(
      retireOperatorProgram(
        appointedLucid,
        fixture.contracts,
        fixture.referenceScriptsAddress,
        {
          mode: "voluntary",
          ...(await plannedDirectorySnapshot(fixture)),
          operatorKeyHash: appointed.operatorKeyHash,
          economics: OPERATOR_COMMANDS_ECONOMICS,
        },
      ),
    ).catch((error: unknown) => error);
    expect((capped as Error).message).toMatch(/can only be force-retired/);

    // Anyone may submit; the successor's wallet does, paying nothing net.
    const forced = await runWithoutFollower(
      retireOperatorProgram(
        successorLucid,
        fixture.contracts,
        fixture.referenceScriptsAddress,
        {
          mode: "forced-inactivity",
          ...(await plannedDirectorySnapshot(fixture)),
          operatorKeyHash: appointed.operatorKeyHash,
          economics: OPERATOR_COMMANDS_ECONOMICS,
        },
      ),
    );
    expect(forced.mode).toBe("forced-inactivity");
    expect(forced.retiredBondLovelace).toBe(800_000_000n);
    expect(await retiredBondOf(fixture, appointed.operatorKeyHash)).toBe(
      800_000_000n,
    );
    const retired = await operatorStatusReport(
      fixture,
      appointed.operatorKeyHash,
    );
    expect(retired.state).toBe("retired");
    expect(retired.bondLovelace).toBe("800000000");
    expect(retired.bondRecoverable).toBe(false);
    advanceEmulatorPastUnixTime(
      fixture.emulator,
      forced.bondUnlockTime + 60_000n,
    );
    expect(
      (await operatorStatusReport(fixture, appointed.operatorKeyHash))
        .bondRecoverable,
    ).toBe(true);

    // The partially slashed bond comes back to the operator in full.
    const recovery = await runWithoutFollower(
      recoverOperatorBondProgram(
        await fixture.lucidFor(appointed.operatorKeyHash),
        fixture.contracts,
        fixture.referenceScriptsAddress,
        { operatorKeyHash: appointed.operatorKeyHash },
      ),
    );
    expect(recovery.bondLovelace).toBe(800_000_000n);
    expect(
      (await operatorStatusReport(fixture, appointed.operatorKeyHash)).state,
    ).toBe("none");

    // Each operator's node, following this chain, records its own intents
    // and judges them wanted at the tip before they landed.
    const journaled = drainJournaledWithoutFollower();
    for (const [operator, families] of [
      [successor.keyHash, ["takeover", "retire"]],
      [appointed.operatorKeyHash, ["recover_bond"]],
    ] as const)
      expectReplayedFamilies(
        await replayJournaledOnFollower({
          emulator: fixture.emulator,
          contracts: fixture.contracts,
          config: walletReplayConfig({
            operatorSeed: fixture.operators.find((o) => o.keyHash === operator)!
              .seedPhrase,
            referenceScriptsSeed: fixture.referenceScriptsSeedPhrase,
            referenceScriptsAddress: fixture.referenceScriptsAddress,
          }),
          slotToPosixMs: (slot) => fixture.lucid.slotToUnixTime(slot),
          operatorKeyHash: operator,
          journaled,
        }),
        families,
      );
  }, 600_000);
});
