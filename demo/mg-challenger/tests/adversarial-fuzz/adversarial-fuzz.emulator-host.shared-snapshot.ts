import { readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";

import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { resolveProverSigner } from "@al-ft/midgard-fault-proofs/runtime";
import { recordCrossBlockRawEmulator } from "@al-ft/midgard-fault-proofs/test-support/cross-block-raw-emulator";
import {
  loadOrCreateRunSharedFixture,
  makeRunScratchDirectory,
} from "@al-ft/midgard-test-support/run-shared-fixtures";
import {
  type Emulator,
  generateEmulatorAccount,
  type Network,
} from "@lucid-evolution/lucid";
import { emulatorState } from "mg-sequencer/tests/helpers/emulator-snapshot";
import { vi } from "vitest";

import { createPublishedWatcherBlockActor } from "../support/published-block-actor.create-published-watcher-block-actor.js";
import {
  deploymentProfileFixtureKey,
  hydrateRecordedEmulator,
  loadOrRestorePublishedWorkflowDeployment,
  type PublishedEmulatorDeployment,
  restoreEmulatorFromState,
  snapshotRecorderSeed,
} from "../support/shared-workflow-deployment.js";
import { installVanRossemTelemetryGuard } from "./adversarial-fuzz.config.js";
import {
  advancePastHistoryProtection,
  captureEmulatorSnapshot,
  fundHostWalletsAndTxOrderRef,
  settleSchedulerAndReadGenesis,
} from "./adversarial-fuzz.emulator-host.setup.js";

const withClock = async <T>(
  emulator: Emulator,
  fn: () => Promise<T>,
): Promise<T> => {
  const spy = vi.spyOn(Date, "now").mockImplementation(() => emulator.now());
  try {
    return await fn();
  } finally {
    spy.mockRestore();
  }
};

const produceSharedAdversarialFuzzBase = async () => {
  const restored = await loadOrRestorePublishedWorkflowDeployment();
  const { accounts, deployment, creation, recorderSeed } = restored;
  const emulator = deployment.emulator;
  const recorder = recordCrossBlockRawEmulator({ emulator });
  hydrateRecordedEmulator(recorder, recorderSeed);
  // Enforce Van Rossem limits (including the 15,872 B publication target on
  // the tx_order reference script output) during onboarding and funding.
  const guard = installVanRossemTelemetryGuard();
  try {
    const setup = await withClock(emulator, async () => {
      await advancePastHistoryProtection(deployment);
      const blockActor = await createPublishedWatcherBlockActor({
        deployment,
        lucid: deployment.operatorLucid,
        daSignerConfig: {
          L1_OPERATOR_SEED_PHRASE: accounts.operator.seedPhrase,
          DA_COSIGNER_SEED_PHRASE: accounts.cosigner.seedPhrase,
          NETWORK: SELECTED_DEPLOYMENT_PROFILE.network,
        },
      });
      await blockActor.onboardOperator();
      const proverAccount = generateEmulatorAccount({ lovelace: 0n });
      const resolvedProver = resolveProverSigner({
        network: deployment.manifest.network,
        walletSeedPhrase: proverAccount.seedPhrase,
      });
      const forcedPublisherSigner = resolveProverSigner({
        network: deployment.manifest.network,
        walletSeedPhrase: accounts.operator.seedPhrase,
      });
      const txOrderMintRefUtxo = await fundHostWalletsAndTxOrderRef(
        deployment,
        resolvedProver.address,
        blockActor.address,
        forcedPublisherSigner.address,
      );
      const genesis = await settleSchedulerAndReadGenesis(deployment);
      return {
        proverAccount,
        txOrderMintRefUtxo,
        genesis,
        baseSnapshot: captureEmulatorSnapshot(emulator),
      };
    });
    const {
      emulator: _emulator,
      operatorLucid: _operatorLucid,
      publisherLucid: _publisherLucid,
      chain: _chain,
      contracts,
      publicationJournalPath: _journalPath,
      ...deploymentData
    } = deployment;
    const publicationJournal = await readFile(
      deployment.publicationJournalPath,
    );
    return {
      accounts: structuredClone(accounts),
      proverAccount: structuredClone(setup.proverAccount),
      network: deployment.manifest.network as Network,
      creation,
      emulatorData: emulatorState(emulator),
      baseSnapshot: setup.baseSnapshot,
      contracts,
      deploymentData: structuredClone(deploymentData),
      publicationJournal,
      txOrderMintRefUtxo: structuredClone(setup.txOrderMintRefUtxo),
      genesis: structuredClone(setup.genesis),
      recorderSeed: snapshotRecorderSeed(recorder),
    };
  } finally {
    guard.restore();
    recorder.restore();
  }
};

/**
 * Restores a fresh isolated emulator, Lucid instances, funded prover/operator
 * wallets, onboarded operator, and recorded-transaction seed from one per-run
 * shared snapshot (`loadOrCreateRunSharedFixture`). Intentionally does not
 * retain the snapshot in process memory so the ~137 MiB buffers are eligible
 * for GC once the worker's single host is constructed.
 */
export const loadOrRestoreAdversarialFuzzBase = async () => {
  const key = deploymentProfileFixtureKey("adversarial-fuzz-host-base");
  const { shared } = await loadOrCreateRunSharedFixture(key, async () => ({
    shared: await produceSharedAdversarialFuzzBase(),
    created: undefined,
  }));
  const accounts = structuredClone(shared.accounts);
  const { emulator, operatorLucid, publisherLucid, chain } =
    await restoreEmulatorFromState({
      emulatorData: shared.emulatorData,
      creation: shared.creation,
      network: shared.network,
      accounts,
    });
  const publicationJournalPath = join(
    await makeRunScratchDirectory("midgard-adversarial-fuzz-pub-"),
    "transactions.ndjson",
  );
  await writeFile(publicationJournalPath, shared.publicationJournal, {
    mode: 0o600,
  });
  const deployment: PublishedEmulatorDeployment = {
    ...structuredClone(shared.deploymentData),
    publicationJournalPath,
    contracts: shared.contracts,
    chain,
    operatorLucid,
    publisherLucid,
    emulator,
  };
  return {
    accounts,
    proverAccount: structuredClone(shared.proverAccount),
    deployment,
    txOrderMintRefUtxo: structuredClone(shared.txOrderMintRefUtxo),
    genesis: structuredClone(shared.genesis),
    baseSnapshot: structuredClone(shared.baseSnapshot),
    recorderSeed: {
      rows: structuredClone(shared.recorderSeed.rows),
      signedCbors: new Map(shared.recorderSeed.signedCbors),
      acceptedTransactions: new Map(shared.recorderSeed.acceptedTransactions),
    },
  };
};
