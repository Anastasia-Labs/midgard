import { readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";

import {
  SELECTED_DEPLOYMENT_PROFILE,
  SELECTED_DEPLOYMENT_PROFILE_DIGEST,
} from "@al-ft/midgard-core/deployment-profile";
import { recordCrossBlockRawEmulator } from "@al-ft/midgard-fault-proofs/test-support/cross-block-raw-emulator";
import {
  loadOrCreateRunSharedFixture,
  makeRunScratchDirectory,
  RUN_SHARED_FIXTURE_DIRECTORY_ENV,
} from "@al-ft/midgard-test-support/run-shared-fixtures";
import {
  Emulator,
  Lucid,
  type Network,
  SLOT_CONFIG_NETWORK,
  unixTimeToEnclosingSlot,
} from "@lucid-evolution/lucid";
import {
  emulatorState,
  recreateLucid,
} from "mg-sequencer/tests/helpers/emulator-snapshot";
import { pv11EmulatorProtocolParameters } from "mg-sequencer/tests/helpers/mainnet-protocol-parameters";
import { publishWorkflowDeployment } from "mg-sequencer/tests/helpers/published-workflow-deployment.publish-workflow-deployment";
import {
  createPublishedWorkflowDeploymentAccounts,
  type PublishedWorkflowChain,
  type PublishedWorkflowDeploymentAccounts,
} from "mg-sequencer/tests/helpers/published-workflow-deployment.submit-published-initialization";

type RawRecorder = ReturnType<typeof recordCrossBlockRawEmulator>;

export type RecordedEmulatorSeed = Readonly<{
  readonly rows: RawRecorder["rows"];
  readonly signedCbors: ReadonlyMap<string, string>;
  readonly acceptedTransactions: ReadonlyMap<
    string,
    RawRecorder["acceptedTransactions"] extends Map<string, infer V> ? V : never
  >;
}>;

export type PublishedEmulatorDeployment = Awaited<
  ReturnType<typeof publishWorkflowDeployment>
>;

export type RestoredPublishedWorkflowDeployment = Readonly<{
  readonly accounts: PublishedWorkflowDeploymentAccounts;
  readonly deployment: PublishedEmulatorDeployment;
  readonly creation: Readonly<{ readonly time: number; readonly slot: number }>;
  readonly recorderSeed: RecordedEmulatorSeed;
}>;

const INITIAL_EMULATOR_TIME_MS = 1_788_739_200_000;

export const PV11_PUBLISHED_EMULATOR_PARAMS = () =>
  pv11EmulatorProtocolParameters({
    maxTxSize: 16_384,
    maxTxExMem: 16_500_000n,
    maxTxExSteps: 10_000_000_000n,
  });

export const deploymentProfileFixtureKey = (prefix: string): string =>
  `${prefix}-${SELECTED_DEPLOYMENT_PROFILE.name}-${SELECTED_DEPLOYMENT_PROFILE_DIGEST.slice(0, 12)}`;

export const snapshotRecorderSeed = (
  recorder: RawRecorder,
): RecordedEmulatorSeed => ({
  rows: structuredClone(recorder.rows),
  signedCbors: new Map(recorder.signedCbors),
  acceptedTransactions: new Map(recorder.acceptedTransactions),
});

export const hydrateRecordedEmulator = (
  recorder: RawRecorder,
  seed: RecordedEmulatorSeed,
): void => {
  recorder.rows.push(...structuredClone(seed.rows));
  for (const [hash, cbor] of seed.signedCbors) {
    recorder.signedCbors.set(hash, cbor);
  }
  for (const [hash, entry] of seed.acceptedTransactions) {
    recorder.acceptedTransactions.set(hash, structuredClone(entry));
  }
};

const deepFreeze = <T>(value: T, seen = new WeakSet<object>()): T => {
  if (
    (typeof value !== "object" && typeof value !== "function") ||
    value === null ||
    ArrayBuffer.isView(value) ||
    seen.has(value)
  ) {
    return value;
  }
  seen.add(value);
  for (const key of Reflect.ownKeys(value)) {
    const property = Object.getOwnPropertyDescriptor(value, key);
    if (property !== undefined && "value" in property) {
      deepFreeze(property.value, seen);
    }
  }
  return Object.freeze(value);
};

const initialCreationFor = (
  network: "Custom" | "Preprod",
): Readonly<{ readonly time: number; readonly slot: number }> => ({
  time: INITIAL_EMULATOR_TIME_MS,
  slot:
    network === "Preprod"
      ? unixTimeToEnclosingSlot(
          INITIAL_EMULATOR_TIME_MS,
          SLOT_CONFIG_NETWORK.Preprod,
        )
      : 0,
});

const produceSharedPublishedWorkflowDeployment = async () => {
  const recorder = recordCrossBlockRawEmulator();
  try {
    const accounts = createPublishedWorkflowDeploymentAccounts();
    const deployment = await publishWorkflowDeployment({ accounts });
    const {
      emulator,
      operatorLucid: _operatorLucid,
      publisherLucid: _publisherLucid,
      chain: _chain,
      contracts,
      ...rest
    } = deployment;
    const publicationJournal = await readFile(
      deployment.publicationJournalPath,
    );
    const network = deployment.manifest.network as "Custom" | "Preprod";
    return {
      accounts: structuredClone(accounts),
      network,
      creation: initialCreationFor(network),
      emulator: emulatorState(emulator),
      contracts: deepFreeze(contracts),
      deploymentData: structuredClone(rest),
      publicationJournal,
      recorderSeed: snapshotRecorderSeed(recorder),
    };
  } finally {
    recorder.restore();
  }
};

type SharedPublishedWorkflowDeployment = Awaited<
  ReturnType<typeof produceSharedPublishedWorkflowDeployment>
>;

const cachedInProcess = new Map<
  string,
  Promise<SharedPublishedWorkflowDeployment>
>();

const loadSharedPublishedWorkflowDeployment =
  async (): Promise<SharedPublishedWorkflowDeployment> => {
    const key = deploymentProfileFixtureKey("published-workflow-deployment");
    // When the run-shared directory is active, read from the page-cached .v8
    // artifact on demand instead of pinning ~100 MiB of deployment buffers in
    // every worker's heap for the rest of the file.
    if (process.env[RUN_SHARED_FIXTURE_DIRECTORY_ENV]) {
      const { shared } = await loadOrCreateRunSharedFixture(key, async () => ({
        shared: await produceSharedPublishedWorkflowDeployment(),
        created: undefined,
      }));
      deepFreeze(shared.contracts);
      return shared;
    }
    let pending = cachedInProcess.get(key);
    if (pending === undefined) {
      pending = loadOrCreateRunSharedFixture(key, async () => ({
        shared: await produceSharedPublishedWorkflowDeployment(),
        created: undefined,
      })).then(({ shared }) => {
        deepFreeze(shared.contracts);
        return shared;
      });
      cachedInProcess.set(key, pending);
      pending.catch(() => cachedInProcess.delete(key));
    }
    return await pending;
  };

export const buildEmulatorChain = (
  emulator: Emulator,
): PublishedWorkflowChain => ({
  now: () => emulator.now(),
  delaySlots: (slots) => emulator.awaitSlot(slots),
  awaitLedgerTime: (targetUnixTimeMs) => {
    const slots = Math.ceil((targetUnixTimeMs - emulator.now()) / 1000);
    if (slots > 0) emulator.awaitSlot(slots);
  },
});

export const restoreEmulatorFromState = async (input: {
  readonly emulatorData: Record<string, unknown>;
  readonly creation: Readonly<{ readonly time: number; readonly slot: number }>;
  readonly network: Network;
  readonly accounts: PublishedWorkflowDeploymentAccounts;
}) => {
  const emulator = new Emulator([], PV11_PUBLISHED_EMULATOR_PARAMS());
  Object.assign(emulator, structuredClone(input.emulatorData));
  const createLucid = (e: Emulator) => Lucid(e, input.network);
  const operatorLucid = await recreateLucid(
    emulator,
    input.creation,
    input.accounts.operator.seedPhrase,
    createLucid,
  );
  const publisherLucid = await recreateLucid(
    emulator,
    input.creation,
    input.accounts.publisher.seedPhrase,
    createLucid,
  );
  return {
    emulator,
    operatorLucid,
    publisherLucid,
    chain: buildEmulatorChain(emulator),
  };
};

/**
 * Restores a fresh, isolated emulator and Lucid instances from a single
 * per-run `publishWorkflowDeployment` prefix (`loadOrCreateRunSharedFixture`).
 * Every caller receives its own mutable emulator ledger, publication journal,
 * and recorded-transaction seed without repeating the ~11s deployment setup.
 */
export const loadOrRestorePublishedWorkflowDeployment =
  async (): Promise<RestoredPublishedWorkflowDeployment> => {
    const shared = await loadSharedPublishedWorkflowDeployment();
    const accounts = structuredClone(shared.accounts);
    const { emulator, operatorLucid, publisherLucid, chain } =
      await restoreEmulatorFromState({
        emulatorData: shared.emulator,
        creation: shared.creation,
        network: shared.network,
        accounts,
      });
    const publicationJournalPath = join(
      await makeRunScratchDirectory("midgard-publication-"),
      "transactions.ndjson",
    );
    await writeFile(publicationJournalPath, shared.publicationJournal, {
      mode: 0o600,
    });
    const deploymentData = structuredClone(shared.deploymentData);
    const deployment: PublishedEmulatorDeployment = {
      ...deploymentData,
      publicationJournalPath,
      contracts: shared.contracts,
      chain,
      operatorLucid,
      publisherLucid,
      emulator,
    };
    return {
      accounts,
      deployment,
      creation: shared.creation,
      recorderSeed: {
        rows: structuredClone(shared.recorderSeed.rows),
        signedCbors: new Map(shared.recorderSeed.signedCbors),
        acceptedTransactions: new Map(shared.recorderSeed.acceptedTransactions),
      },
    };
  };
