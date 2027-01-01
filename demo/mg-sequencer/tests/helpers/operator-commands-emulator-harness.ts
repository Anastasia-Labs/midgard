/**
 * Shared helpers for the node-side operator command emulator suites
 * (`operator-commands-emulator.test.ts` and
 * `operator-commands-takeover-emulator.test.ts`).
 */
import * as SDKOperators from "@al-ft/midgard-sdk/operators";
import { Effect, Either } from "effect";

import { initialOperatorWatchdogRecord } from "../../src/fibers/operator-watchdog-policy.js";
import { openPlan } from "../../src/services/intent-journal.js";
import { type OperatorEconomics } from "../../src/transactions/operators/exit.resolve-operator-script-refs-program.js";
import { deriveOperatorStatusReport } from "../../src/transactions/operators/status.js";
import { runWithoutFollower } from "./intent-journal.js";
import {
  fetchInactivityDirectorySnapshot,
  fetchNeglectedUserEvent,
  type OperatorInactivityFixture,
} from "./operator-inactivity.js";

export const OPERATOR_COMMANDS_ECONOMICS: OperatorEconomics = {
  requiredBondLovelace: 900_000_000n,
  slashingPenaltyLovelace: 500_000_000n,
  inactivitySlashingPenaltyLovelace: 100_000_000n,
  fraudProverRewardLovelace: 400_000_000n,
};

const WATCHDOG = {
  enabled: true,
  patienceMs: 120_000,
  record: initialOperatorWatchdogRecord,
} as const;

export const operatorStatusReport = async (
  fixture: OperatorInactivityFixture,
  operatorKeyHash: string,
) => {
  const snapshot = await fetchInactivityDirectorySnapshot(fixture);
  return deriveOperatorStatusReport(snapshot, {
    operatorKeyHash,
    watchdog: WATCHDOG,
    nowMs: BigInt(fixture.emulator.now()),
    neglectedEvent: await fetchNeglectedUserEvent(fixture, snapshot),
  });
};

/** A planned snapshot as the exit programs open one: the plan, then the read. */
export const plannedDirectorySnapshot = async (
  fixture: OperatorInactivityFixture,
) => {
  const intentPlan = await runWithoutFollower(openPlan);
  return {
    intentPlan,
    snapshot: await fetchInactivityDirectorySnapshot(fixture),
  };
};

export const retiredBondOf = async (
  fixture: OperatorInactivityFixture,
  operatorKeyHash: string,
): Promise<bigint | null> => {
  const snapshot = await fetchInactivityDirectorySnapshot(fixture);
  const node = SDKOperators.findNodeByKey(snapshot.retired, operatorKeyHash);
  return node === undefined ? null : (node.utxo.assets["lovelace"] ?? 0n);
};

export const expectProgramRefusal = async <A, E>(
  effect: Effect.Effect<A, E>,
): Promise<E> => {
  const outcome = await Effect.runPromise(Effect.either(effect));
  if (Either.isRight(outcome)) {
    throw new Error("Expected the program to refuse");
  }
  return outcome.left;
};
