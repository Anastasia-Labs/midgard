/**
 * Run-shared snapshot of a two-operator inactivity fixture where the initially
 * appointed operator has been struck to `MAX_INACTIVITY_STRIKES` (leaving the
 * successor holding the shift at `MAX_INACTIVITY_STRIKES - 1` strikes and a
 * neglected deposit on chain). Avoids repeating 9–10 full UPLC strike builds
 * across forced-retirement emulator tests.
 */
import { loadOrCreateRunSharedFixture } from "@al-ft/midgard-test-support/run-shared-fixtures";

import { snapshotEmulator } from "./emulator-chain-capture.js";
import { followerEmulatorInstalled } from "./follower-emulator.js";
import {
  type DeploymentSnapshot,
  type InactivityOperatorAccount,
  initOperatorInactivityFixture,
  type OperatorInactivityFixture,
  restoreOperatorInactivityFixture,
} from "./operator-inactivity.build-deployment-snapshot.js";
import { appointFirstSchedulerOperator } from "./operator-inactivity.prepare-inactivity-strike.js";
import { strikeOperatorToMaxStrikes } from "./operator-inactivity.strike-operator-to-max-strikes.js";

type MaxStruckSnapshot = DeploymentSnapshot & {
  readonly struckKeyHash: string;
  readonly holderKeyHash: string;
};

const buildMaxStruckSnapshot = async (): Promise<MaxStruckSnapshot> => {
  const fixture = await initOperatorInactivityFixture(2);
  const appointed = await appointFirstSchedulerOperator(fixture);
  const struckKeyHash = appointed.operatorKeyHash;
  const holder = fixture.operators.find(
    ({ keyHash }) => keyHash !== struckKeyHash,
  );
  if (holder === undefined) {
    throw new Error("Expected a second active operator in 2-operator fixture");
  }
  await strikeOperatorToMaxStrikes(fixture, struckKeyHash);
  return {
    emulatorState: snapshotEmulator(fixture.emulator),
    contracts: fixture.contracts,
    referenceScriptsSeedPhrase: fixture.referenceScriptsSeedPhrase,
    operators: fixture.operators,
    struckKeyHash,
    holderKeyHash: holder.keyHash,
  };
};

const getMaxStruckSnapshot = (): Promise<MaxStruckSnapshot> =>
  loadOrCreateRunSharedFixture(
    `operator-inactivity-max-struck-2-${followerEmulatorInstalled() ? "follower" : "plain"}`,
    async () => ({
      shared: await buildMaxStruckSnapshot(),
      created: undefined,
    }),
  ).then(({ shared }) => shared);

export const initMaxStruckTwoOperatorFixture = async (): Promise<{
  readonly fixture: OperatorInactivityFixture;
  readonly struck: InactivityOperatorAccount;
  readonly holder: InactivityOperatorAccount;
}> => {
  const snapshot = await getMaxStruckSnapshot();
  return {
    fixture: await restoreOperatorInactivityFixture(snapshot),
    struck: snapshot.operators.find(
      ({ keyHash }) => keyHash === snapshot.struckKeyHash,
    )!,
    holder: snapshot.operators.find(
      ({ keyHash }) => keyHash === snapshot.holderKeyHash,
    )!,
  };
};
