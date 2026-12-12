import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Effect } from "effect";
import { vi } from "vitest";

import { preLeaseCommitSchedulerTargetMs } from "../src/fibers/block-commitment.should-skip-for-detailed-scheduler-due-work.js";
import { type SlotAwareDueWork } from "../src/fibers/slot-aware-due-work.js";
import type { NodeConfigDep } from "../src/services/config.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import {
  FollowerWriteFixture,
  type FollowerWritePermit,
} from "../src/services/follower-write-gate.js";
import { Globals } from "../src/services/globals.globals.js";
import { type IntentJournalService } from "../src/services/intent-journal.js";
import { type MempoolLedgerCacheService } from "../src/services/mempool-ledger-cache.js";
import { MidgardContracts } from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import type { PendingPoolService } from "../src/services/pending-pool.js";
import { runCommitBlockHeaderWorkerProgram } from "../src/workers/commit-block-header.run-commit-block-header-worker-program.js";
import {
  type WorkerInput as CommitWorkerInput,
  type WorkerOutput as CommitWorkerOutput,
} from "../src/workers/utils/commit-block-header.js";
import { fetchRealStateQueueWitnessContext } from "../src/workers/utils/scheduler-refresh.fetch-real-state-queue-witness-context.js";
import { type EmulatorFixture } from "./deposit-flow-emulator-shared.make-fixture.js";
import { runUserSubmissionOnEmulator } from "./deposit-flow-emulator-shared.submit-with-wallet.js";
import { deriveEmulatorSubmitSlotSnapshot } from "./helpers/emulator-submit-slot-snapshot.js";
import { runWithoutFollower } from "./helpers/intent-journal.js";

export const submitWithdrawalWithDiagnostics = async (
  fixture: EmulatorFixture,
  config: {
    readonly body: SDK.WithdrawalBody;
    readonly signature: SDK.WithdrawalSignature;
    readonly refundAddress: SDK.AddressData;
    readonly refundDatum?: SDK.CardanoDatum;
  },
): Promise<{
  readonly txHash: string;
  readonly withdrawalEventId: string;
}> => {
  const outcome = await runUserSubmissionOnEmulator(fixture, (view, options) =>
    SDKUsers.submitWithdrawalProgram(
      view,
      fixture.contracts,
      { ...config, referenceScripts: fixture.referenceScripts.withdrawal },
      options,
    ),
  );
  return {
    txHash: outcome.admissionTxHash,
    withdrawalEventId: outcome.eventId,
  };
};

export const makeLucidRuntimeService = async ({
  emulator,
  operatorLucid,
  referenceScriptsLucid,
  operatorAccount,
  referenceScriptsAccount,
}: Pick<
  EmulatorFixture,
  | "emulator"
  | "operatorLucid"
  | "referenceScriptsLucid"
  | "operatorAccount"
  | "referenceScriptsAccount"
>) => {
  const operatorMainAddress = await operatorLucid.wallet().address();
  const referenceScriptsAddress = await referenceScriptsLucid
    .wallet()
    .address();
  return {
    api: operatorLucid,
    mergeApi: operatorLucid,
    referenceScriptsApi: referenceScriptsLucid,
    operatorMainAddress,
    operatorMergeAddress: operatorMainAddress,
    referenceScriptsAddress,
    referenceScriptsWalletAddress: referenceScriptsAddress,
    switchToOperatorsMainWallet: Effect.sync(() =>
      operatorLucid.selectWallet.fromSeed(operatorAccount.seedPhrase),
    ),
    switchToOperatorsMergingWallet: Effect.sync(() =>
      operatorLucid.selectWallet.fromSeed(operatorAccount.seedPhrase),
    ),
    switchToReferenceScriptWallet: Effect.sync(() =>
      referenceScriptsLucid.selectWallet.fromSeed(
        referenceScriptsAccount.seedPhrase,
      ),
    ),
    submitSlotSnapshot: () =>
      Effect.sync(() =>
        deriveEmulatorSubmitSlotSnapshot({
          currentSlot: emulator.slot,
          observedAtMs: emulator.now(),
        }),
      ),
    viewSlot: () => Effect.sync(() => emulator.slot),
  };
};

/**
 * The production lifecycle's node services (`openProductionLifecycle`):
 * producers run at the follower-change driver's applied view
 * (`runAtFollowerView`), and `synchronize` runs the driver at the
 * emulator's tip.
 */
export type ProductionHistoryFixtureRuntime = {
  readonly cache: MempoolLedgerCacheService;
  readonly pendingPool: PendingPoolService;
  readonly nodeConfig: NodeConfigDep;
  /** The node's journal (`IntentJournalLive`): the commit worker records
   * its signed commit there before broadcast. */
  readonly journal: IntentJournalService;
  readonly synchronize: () => Promise<void>;
  /** Takes in own block `headerHash`, its commit on L1, as the node does
   * (`ProductionLifecycle.applyLanded`). */
  readonly applyLanded: (headerHash: string) => Promise<void>;
  readonly onCommitAttempt?: (
    receipt: Readonly<{
      permit: FollowerWritePermit;
      startedAtMs: number;
      finishedAtMs: number;
      output: CommitWorkerOutput;
    }>,
  ) => void;
};

export type OwnedCommitFixture = ProductionHistoryFixtureRuntime & {
  readonly globals: Globals;
};

export const advanceEmulatorToDueWork = async (
  fixture: Pick<EmulatorFixture, "emulator" | "operatorLucid">,
  dueWork: SlotAwareDueWork,
) => {
  const currentSlot = Number(
    fixture.operatorLucid.unixTimeToSlot(fixture.emulator.now()),
  );
  const slotsToAdvance = Math.max(1, dueWork.dueSlot - currentSlot + 1);
  fixture.emulator.awaitSlot(slotsToAdvance);
  vi.setSystemTime(new Date(fixture.emulator.now()));
};

export const alignCommitSchedulerBeforeTestWorker = async ({
  fixture,
  lucidService,
  targetEndTimeMs,
  maxAttempts = 6,
}: {
  readonly fixture: EmulatorFixture;
  readonly lucidService: Awaited<ReturnType<typeof makeLucidRuntimeService>>;
  readonly targetEndTimeMs?: number;
  readonly maxAttempts?: number;
}) => {
  let lastDueWork: SlotAwareDueWork | undefined;
  for (let attempt = 1; attempt <= maxAttempts; attempt += 1) {
    // Production selects the operator wallet before every pre-lease
    // alignment (planPreLeaseCommitSchedulerDueWork).
    await Effect.runPromise(lucidService.switchToOperatorsMainWallet);
    const alignment = await runWithoutFollower(
      fetchRealStateQueueWitnessContext(
        lucidService.api,
        fixture.contracts,
        targetEndTimeMs ??
          preLeaseCommitSchedulerTargetMs(fixture.emulator.now()),
        lucidService.referenceScriptsAddress,
        lucidService.submitSlotSnapshot,
        true,
      ),
    );
    if (!("dueWork" in alignment)) {
      return;
    }
    lastDueWork = alignment.dueWork;
    await advanceEmulatorToDueWork(fixture, alignment.dueWork);
  }
  throw new Error(
    `Unexpected scheduler alignment due work: ${JSON.stringify(lastDueWork)}`,
  );
};

export const commitWorkerProgram = (
  contracts: SDK.MidgardValidators,
  lucidService: Awaited<ReturnType<typeof makeLucidRuntimeService>>,
  workerInput: CommitWorkerInput,
  notifyParent?: Parameters<typeof runCommitBlockHeaderWorkerProgram>[1],
  nodeConfig?: NodeConfigDep,
  commitLucidFactory: Parameters<
    typeof runCommitBlockHeaderWorkerProgram
  >[2] = () => Effect.succeed(lucidService as any),
) => {
  const program = runCommitBlockHeaderWorkerProgram(
    workerInput,
    notifyParent,
    commitLucidFactory,
  ).pipe(
    Effect.provideService(MidgardContracts, contracts as any),
    workerInput.history === undefined
      ? Effect.provideService(FollowerWriteFixture, true)
      : (effect) => effect,
  );
  return nodeConfig === undefined
    ? program.pipe(Effect.provide(NodeConfig.layer))
    : program.pipe(Effect.provideService(NodeConfig, nodeConfig));
};

export const makeGlobalsService = () =>
  Effect.runPromise(
    Effect.gen(function* () {
      return yield* Globals;
    }).pipe(Effect.provide(Globals.Default)),
  );

/**
 * Extracts the end time from a state-queue datum fixture.
 */
export const getStateQueueDatumEndTime = (datum: SDK.LinkedListNodeView) =>
  Effect.runPromise(
    Effect.gen(function* () {
      if (datum.key === "Empty") {
        const { data: confirmedState } =
          yield* SDKStateQueue.getConfirmedStateFromStateQueueDatum(datum);
        return Number(confirmedState.endTime);
      }
      const latestHeader = yield* SDK.getHeaderFromStateQueueDatum(datum);
      return Number(latestHeader.endTime);
    }),
  );
