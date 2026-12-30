/**
 * Shared test harness for the operator-exit builder-wallet-view emulator
 * suites (`builder-wallet-view.operator-exit-emulator.test.ts`,
 * `builder-wallet-view.operator-force-retire-emulator.test.ts`,
 * `builder-wallet-view.operator-slash-emulator.test.ts`).
 */
import { Effect } from "effect";
import { afterAll, afterEach, expect } from "vitest";

import type { IntentJournal } from "../../src/services/intent-journal.js";
import type { OperatorEconomics } from "../../src/transactions/operators/exit.resolve-operator-script-refs-program.js";
import { collateralsOf, inputsOf } from "./builder-wallet-view.js";
import {
  attachIntentFollower,
  type IntentEmulator,
} from "./intent-journal-emulator.js";
import { testDatabases } from "./l1-events-store.js";
import {
  appointFirstSchedulerOperator,
  initOperatorInactivityFixture,
  type OperatorInactivityFixture,
} from "./operator-inactivity.js";

export const OPERATOR_EXIT_VIEW_ECONOMICS: OperatorEconomics = {
  requiredBondLovelace: 900_000_000n,
  slashingPenaltyLovelace: 500_000_000n,
  inactivitySlashingPenaltyLovelace: 100_000_000n,
  fraudProverRewardLovelace: 400_000_000n,
};

export const registerOperatorExitViewCleanup = () => {
  const databases = testDatabases();
  const opened: IntentEmulator[] = [];
  afterEach(async () => {
    await Promise.all(opened.splice(0).map((env) => env.close()));
  });
  afterAll(async () => {
    await databases.dropAll();
  });
  const attach = async (
    options: Parameters<typeof attachIntentFollower>[1],
  ): Promise<IntentEmulator> => {
    const env = await attachIntentFollower(databases, options);
    opened.push(env);
    expect(await env.stage.run()).toEqual([]);
    return env;
  };
  return { attach };
};

export const runWithJournal = <A, E>(
  env: IntentEmulator,
  effect: Effect.Effect<A, E, IntentJournal>,
) => Effect.runPromise(Effect.either(Effect.provide(effect, env.journalLayer)));

export const lastAccepted = (env: IntentEmulator): string =>
  [...env.accepted.values()].at(-1)!.toString("hex");

const statusOf = (env: IntentEmulator, hash: string) =>
  env.stage.lastReport()!.entry(Buffer.from(hash, "hex"))?.status;

export const expectUntouched = (env: IntentEmulator, held: string) => {
  const cbor = lastAccepted(env);
  expect(inputsOf(cbor)).not.toContain(held);
  expect(collateralsOf(cbor)).not.toContain(held);
};

export const expectLanded = async (env: IntentEmulator, txHash: string) => {
  await env.follow();
  expect(await env.stage.run()).toEqual([]);
  expect(statusOf(env, txHash)).toMatchObject({ kind: "landed" });
};

export const protocolOf = (fixture: OperatorInactivityFixture) => ({
  contracts: fixture.contracts,
  referenceScriptAddresses: [fixture.referenceScriptsAddress],
});

export const appointedFixture = async () => {
  const fixture = await initOperatorInactivityFixture(2);
  const appointed = await appointFirstSchedulerOperator(fixture);
  const idle = fixture.operators.find(
    ({ keyHash }) => keyHash !== appointed.operatorKeyHash,
  )!;
  const scheduled = fixture.operators.find(
    ({ keyHash }) => keyHash === appointed.operatorKeyHash,
  )!;
  return { fixture, idle, scheduled };
};
