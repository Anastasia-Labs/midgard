/**
 * The node-side operator programs (status report, voluntary retirement, bond
 * recovery, duplicate selection) against the real compiled validators in the
 * emulator. Takeover planning, strike submission, and forced retirement live
 * in companion suite `operator-commands-takeover-emulator.test.ts`.
 */
import "./helpers/follower-emulator-installed.js";
import "./operator-commands-emulator.select-duplicate-registration.js";

import { generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { OperatorExitRefusal } from "../src/transactions/operators/exit.resolve-operator-script-refs-program.js";
import {
  recoverOperatorBondProgram,
  retireOperatorProgram,
} from "../src/transactions/operators/exit.retire-operator-program.js";
import { OperatorFundingShortfall } from "../src/transactions/operators/funding-preflight.js";
import { bindNodeFollower } from "./helpers/follower-emulator.host.js";
import {
  runWithoutFollower,
  withoutFollowerJournal,
} from "./helpers/intent-journal.js";
import {
  expectProgramRefusal,
  OPERATOR_COMMANDS_ECONOMICS,
  operatorStatusReport,
  retiredBondOf,
} from "./helpers/operator-commands-emulator-harness.js";
import {
  advanceEmulatorPastUnixTime,
  appointFirstSchedulerOperator,
  fetchInactivityDirectorySnapshot,
  initOperatorInactivityFixture,
  submitNeglectedDeposit,
} from "./helpers/operator-inactivity.js";

const UNKNOWN_KEY = "ab".repeat(28);

describe("operator status report", () => {
  it("describes the scheduled operator, an idle operator, and an unknown key", async () => {
    const fixture = await initOperatorInactivityFixture(2);
    const appointed = await appointFirstSchedulerOperator(fixture);
    const idle = fixture.operators.find(
      ({ keyHash }) => keyHash !== appointed.operatorKeyHash,
    )!;

    const scheduled = await operatorStatusReport(
      fixture,
      appointed.operatorKeyHash,
    );
    expect(scheduled.state).toBe("active");
    expect(scheduled.duplicate).toBe(false);
    expect(scheduled.bondLovelace).toBe("900000000");
    expect(scheduled.inactivityStrikes).toBe(0);
    expect(scheduled.maxInactivityStrikes).toBe(5);
    expect(scheduled.scheduler.holdsShift).toBe(true);
    expect(scheduled.scheduler.currentOperator).toBe(appointed.operatorKeyHash);
    expect(scheduled.scheduler.shiftStartTime).toBe(
      appointed.startTime.toString(),
    );
    // With no user event undelivered the shift cannot be struck at all.
    expect(scheduled.inactivity).not.toBeNull();
    expect(scheduled.inactivity!.neglectedEvent).toBeNull();
    expect(scheduled.inactivity!.thresholdTime).toBeNull();
    expect(scheduled.inactivity!.nextTakeoverTime).toBeNull();
    expect(scheduled.inactivity!.strikesExhausted).toBe(false);

    // A deposit the tail has not delivered gives the shift a threshold.
    const deposit = await submitNeglectedDeposit(fixture);
    const owed = await operatorStatusReport(fixture, appointed.operatorKeyHash);
    expect(owed.inactivity!.neglectedEvent).toEqual({
      kind: "Deposit",
      inclusionTime: deposit.inclusionTimeMs.toString(),
    });
    expect(owed.inactivity!.blocked).toBeNull();
    expect(BigInt(owed.inactivity!.nextTakeoverTime!)).toBe(
      BigInt(owed.inactivity!.thresholdTime!) + 1n,
    );
    expect(scheduled.watchdog).toMatchObject({
      enabled: true,
      patienceMs: 120_000,
      lastTakeoverTxHash: null,
    });

    const idleReport = await operatorStatusReport(fixture, idle.keyHash);
    expect(idleReport.state).toBe("active");
    expect(idleReport.scheduler.holdsShift).toBe(false);
    expect(idleReport.scheduler.currentOperator).toBe(
      appointed.operatorKeyHash,
    );

    const unknown = await operatorStatusReport(fixture, UNKNOWN_KEY);
    expect(unknown.state).toBe("none");
    expect(unknown.memberships).toEqual([]);
    expect(unknown.bondLovelace).toBeNull();
    expect(unknown.bondRecoverable).toBe(false);
  }, 600_000);
});

describe("voluntary retirement and bond recovery", () => {
  it("retires the idle operator without touching the scheduler, rewinds when the scheduled operator leaves last, and recovers both bonds", async () => {
    const fixture = await initOperatorInactivityFixture(2);
    const appointed = await appointFirstSchedulerOperator(fixture);
    const idle = fixture.operators.find(
      ({ keyHash }) => keyHash !== appointed.operatorKeyHash,
    )!;

    const idleLucid = await fixture.lucidFor(idle.keyHash);
    const idleRetirement = await runWithoutFollower(
      retireOperatorProgram(
        idleLucid,
        fixture.contracts,
        fixture.referenceScriptsAddress,
        {
          operatorKeyHash: idle.keyHash,
          mode: "voluntary",
          economics: OPERATOR_COMMANDS_ECONOMICS,
        },
      ),
    );
    expect(idleRetirement.schedulerRoute).toBe("OperatorIsInactive");
    expect(idleRetirement.retiredBondLovelace).toBe(900_000_000n);
    expect(await retiredBondOf(fixture, idle.keyHash)).toBe(900_000_000n);
    expect((await operatorStatusReport(fixture, idle.keyHash)).state).toBe(
      "retired",
    );

    // Retiring again is refused locally with a printable reason.
    const again = await expectProgramRefusal(
      withoutFollowerJournal(
        retireOperatorProgram(
          idleLucid,
          fixture.contracts,
          fixture.referenceScriptsAddress,
          {
            operatorKeyHash: idle.keyHash,
            mode: "voluntary",
            economics: OPERATOR_COMMANDS_ECONOMICS,
          },
        ),
      ),
    );
    expect(again).toBeInstanceOf(OperatorExitRefusal);
    expect((again as Error).message).toMatch(/retired, not active/);

    const scheduledLucid = await fixture.lucidFor(appointed.operatorKeyHash);
    const lastRetirement = await runWithoutFollower(
      retireOperatorProgram(
        scheduledLucid,
        fixture.contracts,
        fixture.referenceScriptsAddress,
        {
          operatorKeyHash: appointed.operatorKeyHash,
          mode: "voluntary",
          economics: OPERATOR_COMMANDS_ECONOMICS,
        },
      ),
    );
    expect(lastRetirement.schedulerRoute).toBe("Rewind");
    const afterLast = await fetchInactivityDirectorySnapshot(fixture);
    expect(afterLast.scheduler.datum).toBe("NoActiveOperators");
    expect(
      (await operatorStatusReport(fixture, appointed.operatorKeyHash))
        .inactivity,
    ).toBeNull();

    // Both retired nodes carry retirement bond unlock holds until M + L_max.
    for (const operator of [idle.keyHash, appointed.operatorKeyHash]) {
      expect(
        (await operatorStatusReport(fixture, operator)).bondRecoverable,
      ).toBe(false);
    }
    const maxUnlock =
      idleRetirement.bondUnlockTime > lastRetirement.bondUnlockTime
        ? idleRetirement.bondUnlockTime
        : lastRetirement.bondUnlockTime;
    advanceEmulatorPastUnixTime(fixture.emulator, maxUnlock + 60_000n);

    for (const operator of [idle.keyHash, appointed.operatorKeyHash]) {
      const before = await operatorStatusReport(fixture, operator);
      expect(before.bondRecoverable).toBe(true);
      const recovery = await runWithoutFollower(
        recoverOperatorBondProgram(
          await fixture.lucidFor(operator),
          fixture.contracts,
          fixture.referenceScriptsAddress,
          { operatorKeyHash: operator },
        ),
      );
      expect(recovery.bondLovelace).toBe(900_000_000n);
      expect(await retiredBondOf(fixture, operator)).toBeNull();
      expect((await operatorStatusReport(fixture, operator)).state).toBe(
        "none",
      );
    }

    const nothingLeft = await expectProgramRefusal(
      withoutFollowerJournal(
        recoverOperatorBondProgram(
          idleLucid,
          fixture.contracts,
          fixture.referenceScriptsAddress,
          { operatorKeyHash: idle.keyHash },
        ),
      ),
    );
    expect(nothingLeft).toBeInstanceOf(OperatorExitRefusal);
    expect((nothingLeft as Error).message).toMatch(/no retired node/);
  }, 600_000);

  it("refuses to build when the submitting wallet cannot fund the fee", async () => {
    const fixture = await initOperatorInactivityFixture(1);
    const operator = fixture.operators[0]!;
    const emptySeed = generateSeedPhrase();
    // The empty wallet is the node's own, so the node's index tracks it.
    bindNodeFollower(fixture.emulator, {
      contracts: fixture.contracts,
      network: "Custom",
      node: {
        NETWORK: "Custom",
        L1_OPERATOR_SEED_PHRASE: emptySeed,
        L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX: "",
        L1_REFERENCE_SCRIPT_SEED_PHRASE: fixture.referenceScriptsSeedPhrase,
        L1_REFERENCE_SCRIPT_ADDRESS: fixture.referenceScriptsAddress,
        L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS: "",
      },
    });
    const emptyWallet = await Lucid(fixture.emulator, "Custom");
    emptyWallet.selectWallet.fromSeed(emptySeed);
    const refusal = await expectProgramRefusal(
      withoutFollowerJournal(
        retireOperatorProgram(
          emptyWallet,
          fixture.contracts,
          fixture.referenceScriptsAddress,
          {
            operatorKeyHash: operator.keyHash,
            mode: "voluntary",
            economics: OPERATOR_COMMANDS_ECONOMICS,
          },
        ),
      ),
    );
    expect(refusal).toBeInstanceOf(OperatorFundingShortfall);
    expect((refusal as Error).message).toMatch(/ADA/);
  }, 600_000);
});
