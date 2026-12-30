/**
 * Run-shared snapshot of a two-operator inactivity fixture where the initially
 * appointed operator has been struck to `MAX_INACTIVITY_STRIKES` (leaving the
 * successor holding the shift at `MAX_INACTIVITY_STRIKES - 1` strikes and a
 * neglected deposit on chain). Avoids repeating 9–10 full UPLC strike builds
 * across forced-retirement emulator tests.
 */
import { loadOrCreateRunSharedFixture } from "@al-ft/midgard-test-support/run-shared-fixtures";
import { Emulator } from "@lucid-evolution/lucid";

import {
  type CaptureSnapshot,
  restoreCapture,
  snapshotCapture,
} from "./emulator-chain-capture.js";
import { emulatorGenesisLucid } from "./emulator-genesis-lucid.js";
import { bindNodeFollower } from "./follower-emulator.host.js";
import { followerEmulatorInstalled } from "./follower-emulator.js";
import {
  type InactivityOperatorAccount,
  initOperatorInactivityFixture,
  type OperatorInactivityFixture,
} from "./operator-inactivity.build-deployment-snapshot.js";
import { appointFirstSchedulerOperator } from "./operator-inactivity.prepare-inactivity-strike.js";
import { strikeOperatorToMaxStrikes } from "./operator-inactivity.strike-operator-to-max-strikes.js";

type EmulatorState = Pick<
  Emulator,
  | "ledger"
  | "mempool"
  | "chain"
  | "blockHeight"
  | "slot"
  | "time"
  | "protocolParameters"
  | "datumTable"
  | "treasury"
  | "transactionHistory"
> &
  CaptureSnapshot;

type MaxStruckSnapshot = {
  readonly emulatorState: EmulatorState;
  readonly contracts: OperatorInactivityFixture["contracts"];
  readonly referenceScriptsSeedPhrase: string;
  readonly operators: readonly InactivityOperatorAccount[];
  readonly struckKeyHash: string;
  readonly holderKeyHash: string;
};

const snapshotEmulator = (emulator: Emulator): EmulatorState => ({
  ledger: structuredClone(emulator.ledger),
  mempool: structuredClone(emulator.mempool),
  chain: structuredClone(emulator.chain),
  blockHeight: emulator.blockHeight,
  slot: emulator.slot,
  time: emulator.time,
  protocolParameters: structuredClone(emulator.protocolParameters),
  datumTable: structuredClone(emulator.datumTable),
  treasury: emulator.treasury,
  transactionHistory: structuredClone(emulator.transactionHistory),
  ...snapshotCapture(emulator),
});

const cloneEmulator = (snapshot: EmulatorState): Emulator => {
  const emulator = new Emulator(
    [],
    structuredClone(snapshot.protocolParameters),
    snapshot.treasury,
  );
  emulator.ledger = structuredClone(snapshot.ledger);
  emulator.mempool = structuredClone(snapshot.mempool);
  emulator.chain = structuredClone(snapshot.chain);
  emulator.blockHeight = snapshot.blockHeight;
  emulator.slot = snapshot.slot;
  emulator.time = snapshot.time;
  emulator.datumTable = structuredClone(snapshot.datumTable);
  emulator.transactionHistory = structuredClone(snapshot.transactionHistory);
  restoreCapture(emulator, snapshot);
  return emulator;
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
  const emulator = cloneEmulator(snapshot.emulatorState);
  bindNodeFollower(emulator, {
    contracts: snapshot.contracts,
    network: "Custom",
  });
  const lucid = await emulatorGenesisLucid(emulator);
  const referenceScriptsLucid = await emulatorGenesisLucid(emulator);
  const primary = snapshot.operators[0]!;
  lucid.selectWallet.fromSeed(primary.seedPhrase);
  referenceScriptsLucid.selectWallet.fromSeed(
    snapshot.referenceScriptsSeedPhrase,
  );
  const fixture: OperatorInactivityFixture = {
    emulator,
    lucid,
    referenceScriptsLucid,
    referenceScriptsAddress: await referenceScriptsLucid.wallet().address(),
    referenceScriptsSeedPhrase: snapshot.referenceScriptsSeedPhrase,
    contracts: snapshot.contracts,
    operators: snapshot.operators,
    lucidFor: async (keyHash: string) => {
      const account = snapshot.operators.find(
        (operator) => operator.keyHash === keyHash,
      );
      if (account === undefined) {
        throw new Error(`No fixture operator with key hash ${keyHash}`);
      }
      const operatorLucid = await emulatorGenesisLucid(emulator);
      operatorLucid.selectWallet.fromSeed(account.seedPhrase);
      return operatorLucid;
    },
  };
  return {
    fixture,
    struck: snapshot.operators.find(
      ({ keyHash }) => keyHash === snapshot.struckKeyHash,
    )!,
    holder: snapshot.operators.find(
      ({ keyHash }) => keyHash === snapshot.holderKeyHash,
    )!,
  };
};
