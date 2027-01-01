/**
 * Operator watchdog forced retirement after a lower key is already retired:
 * the anchor is read by asset name as that lower key's node, and the real
 * retired-operators mint policy refuses the root as the anchor. Companion to
 * `operator-watchdog-force-retire-emulator.test.ts`.
 */
import "./helpers/follower-emulator-installed.js";

import * as SDK from "@al-ft/midgard-sdk/operators";
import { Effect, Ref } from "effect";
import { describe, expect, it, vi } from "vitest";

import { operatorWatchdogTick } from "../src/fibers/operator-watchdog.js";
import { clearSlotAwareDueWork } from "../src/fibers/slot-aware-due-work.js";
import { Globals } from "../src/services/globals.globals.js";
import {
  exitValidityWindow,
  resolveOperatorScriptRefsProgram,
} from "../src/transactions/operators/exit.resolve-operator-script-refs-program.js";
import { retireOperatorProgram } from "../src/transactions/operators/exit.retire-operator-program.js";
import { planTakeoverProgram } from "../src/transactions/operators/takeover.js";
import { withoutFollowerJournal } from "./helpers/intent-journal.js";
import {
  advanceEmulatorPastUnixTime,
  appointFirstSchedulerOperator,
  fetchInactivityDirectorySnapshot,
  initOperatorInactivityFixture,
  strikeOperatorToMaxStrikes,
  submitInactivityStrike,
} from "./helpers/operator-inactivity.js";
import { BUILDER_PREFLIGHT_MARKERS } from "./helpers/operator-inactivity.prepare-inactivity-strike.js";
import {
  FORCE_RETIRE_ECONOMICS,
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

describe("operator watchdog forced retirement anchor selection", () => {
  it("force-retires after a lower retired key with that key as the anchor, and the retired-operators validator refuses the root as the anchor", async () => {
    const fixture = await initOperatorInactivityFixture(3);
    // Keys in list order: lower < middle < target. The appointed operator is
    // the active tail, the greatest key.
    const [lower, middle, tail] = fixture.operators;
    const appointed = await appointFirstSchedulerOperator(fixture);
    const target = appointed.operatorKeyHash;
    expect(target).toBe(tail!.keyHash);
    const { runAs, publishSetAs, retiredKeys } =
      forceRetireNodeHarness(fixture);

    // The lowest operator retires: the retired list is root -> lower, so the
    // target's predecessor there is lower, not the root.
    const lowerLucid = await fixture.lucidFor(lower!.keyHash);
    await Effect.runPromise(
      withoutFollowerJournal(
        retireOperatorProgram(
          lowerLucid,
          fixture.contracts,
          fixture.referenceScriptsAddress,
          {
            operatorKeyHash: lower!.keyHash,
            mode: "voluntary",
            economics: FORCE_RETIRE_ECONOMICS,
          },
        ),
      ),
    );
    expect(await retiredKeys()).toEqual([lower!.keyHash]);

    // Middle and target rotate the shift, as in the two-operator case.
    await strikeOperatorToMaxStrikes(fixture, target);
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

    // Negative, past the node's own guard: the honest witnesses with the
    // root as the retired insertion anchor.
    const middleLucid = await fixture.lucidFor(middle!.keyHash);
    const directory = await fetchInactivityDirectorySnapshot(fixture);
    const root = directory.retired.find((node) => node.datum.key === "Empty")!;
    expect(root.datum.next).toEqual({ Key: { key: lower!.keyHash } });
    const refused = await Effect.runPromise(
      Effect.gen(function* () {
        const scriptRefs = yield* resolveOperatorScriptRefsProgram(
          middleLucid,
          fixture.contracts,
          fixture.referenceScriptsAddress,
          ["scheduler", "active-operators", "retired-operators"],
        );
        const { validFrom, validTo } = yield* exitValidityWindow(middleLucid);
        const witnesses = SDK.deriveRetireOperatorWitnesses({
          snapshot: directory,
          contracts: fixture.contracts,
          operatorKeyHash: target,
          validTo,
          schedulerSpendingScriptRef: scriptRefs.spending.scheduler,
        });
        expect(witnesses.retiredInsertionAnchor.datum.key).toEqual({
          Key: { key: lower!.keyHash },
        });
        return yield* Effect.flip(
          SDK.buildUnsignedRetireOperatorTxProgram({
            lucid: middleLucid,
            contracts: fixture.contracts,
            operatorKeyHash: target,
            activeOperatorScriptRefs: scriptRefs.family("active-operators"),
            retiredOperatorScriptRefs: scriptRefs.family("retired-operators"),
            hubOracleRefInput: directory.hubOracle.utxo,
            activeNode: witnesses.activeNode,
            activeAnchor: witnesses.activeAnchor,
            retiredInsertionAnchor: root,
            activeNodeUnit: witnesses.activeNodeUnit,
            retiredNodeUnit: witnesses.retiredNodeUnit,
            bondUnlockTime: witnesses.bondUnlockTime,
            retiredNodeLovelace: SDK.retiredOperatorBondTranche(
              "forced-inactivity",
              FORCE_RETIRE_ECONOMICS,
            ),
            mode: "forced-inactivity",
            inactivitySlashingPenaltyLovelace:
              FORCE_RETIRE_ECONOMICS.inactivitySlashingPenaltyLovelace,
            schedulerSync: witnesses.schedulerSync,
            validFrom,
            validTo,
          }),
        );
      }),
    );
    const message = String(refused.stack ?? refused.message);
    for (const marker of BUILDER_PREFLIGHT_MARKERS)
      expect(message).not.toContain(marker);
    const retiredMintIndex = [
      fixture.contracts.activeOperators.policyId,
      fixture.contracts.retiredOperators.policyId,
    ]
      .sort()
      .indexOf(fixture.contracts.retiredOperators.policyId);
    expect(message).toMatch(
      new RegExp(
        `failed script execution\\s+Mint\\[${retiredMintIndex.toString()}\\]`,
        "u",
      ),
    );
    expect(await retiredKeys()).toEqual([lower!.keyHash]);

    // Positive: the watchdog reads lower as the anchor by asset name, and
    // the real validators accept the retirement after it.
    clearSlotAwareDueWork("operator_watchdog", "takeover");
    const outcome = await runAs(
      middle!,
      Effect.gen(function* () {
        const globals = yield* Globals;
        yield* publishSetAs(middle!.keyHash);
        const published = (yield* Ref.get(globals.OPERATOR_SET))!;
        const anchor = yield* Effect.promise(() =>
          published.retiredInsertionAnchor(target),
        );
        yield* operatorWatchdogTick;
        return {
          anchor,
          record: (yield* Ref.get(globals.OPERATOR_WATCHDOG)).record,
        };
      }),
    );
    expect(outcome.anchor?.datum.key).toEqual({ Key: { key: lower!.keyHash } });
    expect(outcome.record.lastTakeoverKind).toBe("force_retire");
    expect(outcome.record.lastTakeoverTxHash).not.toBeNull();
    expect(await retiredKeys()).toEqual([lower!.keyHash, target]);
  }, 900_000);
});
