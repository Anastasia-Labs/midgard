import { maxDaBlockEntryBytes } from "@al-ft/midgard-core/da-payload-sizing";
import { EXPECTED_NETWORK_ID } from "@al-ft/midgard-core/deployment-profile";
import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import { readProtocolFees } from "@al-ft/midgard-sdk/core";
import type * as SDK from "@al-ft/midgard-sdk/state-queue";
import { Effect, Option } from "effect";

import { resolveMaxDaEnvelopeBytes } from "../da/da-backend.js";
import { daBlockStream, daSealClient } from "../da/da-thread.seal-client.js";
import { MempoolDB, MpfEngineStateDB } from "../database/index.js";
import { unixTimeToSlotForConfig } from "../lucid-time.js";
import { readCommitTxDeltas } from "../mpf/commit-tx-deltas.js";
import { configureMpfScratch, processMpfs } from "../mpf/index.js";
import type { ProcessMpfsConfig } from "../mpf/process-config.js";
import type { NativeMpfBuildContext } from "../mpf/transition-trace.apply-trace-ledger-ops-to-mpf.js";
import { NodeConfig } from "../services/config.make-config.js";
import { Database } from "../services/database.js";
import { assertFollowerWrite } from "../services/follower-write-gate.js";
import {
  commitEventHorizon,
  HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
} from "../services/history-commit-window.js";
import type { IntentJournal } from "../services/intent-journal.js";
import { Lucid } from "../services/lucid.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { NativeMpfWorkerPortClient } from "../services/mpf-native-owner/client.js";
import { workerLedger } from "../services/mpf-native-owner/worker-ledger.js";
import {
  type NotifyCommitWorkerParent,
  workerPreIngestionDueWorkOutputFromPlan,
} from "./commit-block-header.commit-explicit-block-header-program.js";
import { planCommitContinuations } from "./commit-block-header.continuations.js";
import { notifyCommitPlanningSelection } from "./commit-block-header.notify-planning-selection.js";
import {
  type CommitLucidFactory,
  CommitWorkerInvariantError,
} from "./commit-block-header.pending-user-event-counts-up-to.js";
import { planAdditiveCommitDa } from "./commit-block-header.plan-additive-da.js";
import {
  COMMIT_EVENT_LIMITS,
  planHistoryCommitEventWindow,
} from "./commit-block-header.plan-event-window.js";
import { resolveCommitBase } from "./commit-block-header.resolve-commit-base.js";
import { verifyAdditiveCommitDaFrame } from "./commit-block-header.verify-additive-da.js";
import type { CommitEviction } from "./commit-block-header/commit-da-oversize-eviction.js";
import { getLatestBlockDatumEndTime } from "./commit-block-header/state-queue.js";
import { submitDepositOnlyCommit } from "./commit-block-header/submission.submit-deposit-only-commit.js";
import { submitTxBackedCommit } from "./commit-block-header/submission.submit-tx-backed-commit.js";
import { COMMIT_PLANNING_STARTED_NOTICE } from "./commit-planning-notice.js";
import {
  type CommitCandidateRoots,
  deserializeStateQueueUTxO,
  mempoolLedgerRevertedNotice,
  WorkerInput,
  WorkerOutput,
} from "./utils/commit-block-header.js";
import {
  COMMIT_DA_FRAME_FITS_NOTICE,
  nothingToCommitWithNoWork,
} from "./utils/commit-block-planner.commit-da-frame-notice.js";
import {
  type CommitSchedulerStateQueueEvidence,
  type CurrentOperatorSchedulerWindow,
  DEFAULT_COMMIT_BATCH_BUDGET_LIMITS,
} from "./utils/commit-block-planner.commit-scheduler-evidence-key.js";
import { establishEndTimeFromTxRequests } from "./utils/commit-block-planner.plan-earliest-commit-scheduler-due-work.js";
import {
  planSchedulerAwareCommitSelection,
  schedulerAwareCommitWindowBudgets,
} from "./utils/commit-block-planner.plan-scheduler-aware-commit-selection.js";
import {
  commitPageLimit,
  planCommitBatchBudgets,
} from "./utils/commit-block-planner.select-commit-tx-candidates.js";
import {
  COMMIT_MINIMUM_FUTURE_BUFFER_MS,
  resolveCommitEndTimeFit,
  resolveLatestFeasibleCommitEndTime,
} from "./utils/commit-end-time.js";
import { resolveCurrentOperatorSchedulerWindow } from "./utils/scheduler-refresh.fetch-fresh-active-operator-input-for-commit.js";
import { resolveEarliestCommitSchedulerDueWorkPlan } from "./utils/scheduler-refresh.resolve-earliest-commit-scheduler-due-work-plan.js";

export const buildOnVerifiedCommitBaseProgram = (
  workerInput: WorkerInput,
  notifyParent: NotifyCommitWorkerParent | undefined,
  nativeMpfClient: NativeMpfWorkerPortClient | undefined,
  nativeMpfState:
    | {
        context?: NativeMpfBuildContext;
        preserve: boolean;
      }
    | undefined,
  acquireCommitLucid: CommitLucidFactory,
  /** Normal transactions this build rejects before validation. */
  commitEvictions?: ReadonlyMap<string, CommitEviction>,
): Effect.Effect<
  WorkerOutput,
  unknown,
  | MidgardContracts
  | ContractDeploymentIdentity
  | Database
  | NodeConfig
  | IntentJournal
> =>
  Effect.gen(function* () {
    // Observe a DA thread exit during the build, before posting the seal.
    const offers = daBlockStream(workerInput.daSealPort);
    const seal =
      workerInput.daSealPort === undefined
        ? undefined
        : daSealClient(workerInput.daSealPort);
    let acquiredCommitLucid: Lucid | undefined;
    const acquireCommitLucidOnce = Effect.suspend(() =>
      acquiredCommitLucid === undefined
        ? acquireCommitLucid().pipe(
            Effect.tap((lucid) =>
              Effect.sync(() => {
                acquiredCommitLucid = lucid;
              }),
            ),
          )
        : Effect.succeed(acquiredCommitLucid),
    );
    yield* assertFollowerWrite(workerInput.history);
    if (notifyParent !== undefined)
      yield* notifyParent(COMMIT_PLANNING_STARTED_NOTICE);
    const workerStartedAtMs = Date.now();
    const nodeConfig = yield* NodeConfig;
    const deploymentIdentity = yield* ContractDeploymentIdentity;
    const { hubOraclePolicyId } = deploymentIdentity;
    if (hubOraclePolicyId === undefined) {
      return yield* Effect.fail(
        new CommitWorkerInvariantError({
          message:
            "V1 commit production requires a verified final deployment manifest",
        }),
      );
    }
    if (nativeMpfClient === undefined || workerInput.nativeMpf === undefined) {
      return yield* Effect.fail(
        new CommitWorkerInvariantError({
          message:
            "Architecture G commit worker is missing its main-owner port/root",
        }),
      );
    }
    yield* configureMpfScratch(nodeConfig, nativeMpfClient);
    yield* MpfEngineStateDB.assertLedgerAuditHealthy;
    yield* Effect.logInfo(
      `pipeline_trace phase=commit_worker_started at_ms=${workerStartedAtMs.toString()}`,
    );
    const mempoolPageLimit = commitPageLimit(nodeConfig);
    const page = yield* MempoolDB.retrievePage({
      limit: mempoolPageLimit,
      upTo: new Date(workerStartedAtMs),
    });
    const mempoolTxs = page.entries;
    const currentBlockStartTime = new Date(
      workerInput.data.currentBlockStartTimeMs,
    );
    const availableConfirmedBlock = workerInput.data.availableConfirmedBlock;
    const canBuildOnConfirmedBlock = availableConfirmedBlock !== "";
    let latestBlockForSchedulerPlanning: SDK.StateQueueUTxO | undefined;
    let latestEndTimeMsForSchedulerPlanning: number | undefined;
    let preIngestionSchedulerWindowResolved = false;
    let preIngestionSchedulerWindow: CurrentOperatorSchedulerWindow | undefined;
    if (canBuildOnConfirmedBlock) {
      latestBlockForSchedulerPlanning = yield* deserializeStateQueueUTxO(
        availableConfirmedBlock,
      );
      latestEndTimeMsForSchedulerPlanning = Number(
        (yield* getLatestBlockDatumEndTime(
          latestBlockForSchedulerPlanning.datum,
        )).getTime(),
      );
      const stateQueueEvidence: CommitSchedulerStateQueueEvidence = {
        tailCommitBaseOutRef: outRefLabel(latestBlockForSchedulerPlanning.utxo),
        tailBlockEndTimeMs: latestEndTimeMsForSchedulerPlanning,
        stateQueueHasUnmergedTail:
          workerInput.data.stateQueueHasUnmergedTail ?? false,
      };
      const contracts = yield* MidgardContracts;
      const lucid = yield* acquireCommitLucidOnce;
      yield* lucid.switchToOperatorsMainWallet;
      const preIngestionPlan = yield* Effect.either(
        resolveEarliestCommitSchedulerDueWorkPlan({
          lucid: lucid.api,
          contracts,
          submitSlotSnapshot: lucid.submitSlotSnapshot,
          stateQueueEvidence,
          callerLabel: "commit-scheduler-worker-pre-ingestion",
          discoveryStage: "worker_pre_ingestion",
        }),
      );
      if (preIngestionPlan._tag === "Right") {
        preIngestionSchedulerWindowResolved = true;
        preIngestionSchedulerWindow =
          preIngestionPlan.right.currentOperatorWindow;
        const output = workerPreIngestionDueWorkOutputFromPlan(
          preIngestionPlan.right,
        );
        if (output !== undefined) {
          yield* Effect.logInfo(
            `🔹 Registered slot-aware due work before commit ingestion barriers discovery_stage=worker_pre_ingestion (kind=${output.dueWork.kind},key=${output.dueWork.key},current_slot=${output.dueWork.observedSlot.toString()},due_slot=${output.dueWork.dueSlot.toString()},due_at_ms=${output.dueWork.dueAtMs.toString()},wait_ms=${output.dueWork.waitMs.toString()},slot_source=${output.dueWork.slotSource},dependency_key=${output.dueWork.dependencyKey}).`,
          );
          return output;
        }
      } else {
        yield* Effect.logWarning(
          `🔹 Worker pre-ingestion scheduler due-work preflight failed; continuing to full planner: ${String(preIngestionPlan.left)}`,
        );
      }
    }
    // The event horizon: min(the commit anchor's cap, the
    // earliest forced order not yet rebuilt), the anchor being the follower
    // block d (the profile's commit-event depth) below the permit's view.
    // No view yet, or no anchor block: no end time is safe; the commit holds.
    const eventHorizon = yield* commitEventHorizon({
      view: workerInput.history?.view,
      depth: nodeConfig.COMMIT_EVENT_DEPTH,
      slotToUnixTime: Effect.map(
        acquireCommitLucidOnce,
        (lucid) => lucid.api.slotToUnixTime,
      ),
    });
    if (eventHorizon === null) {
      yield* Effect.logInfo(
        "🔹 The L1 follower has no ingested view at its current chain, or no block the commit-event depth below it; holding the commit.",
      );
      return { type: "NothingToCommitOutput" } satisfies WorkerOutput;
    }
    const { horizonMs: eventHorizonMs, anchor: commitAnchor } = eventHorizon;
    const depositIngestionBarrierTime = new Date(eventHorizonMs);
    const withdrawalIngestionBarrierTime = depositIngestionBarrierTime;
    const userEventOnlyEndTime = depositIngestionBarrierTime;

    let currentSchedulerWindow: CurrentOperatorSchedulerWindow | undefined;
    let currentWindowCommitEndTimeFit:
      | ReturnType<typeof resolveCommitEndTimeFit>
      | undefined;
    const schedulerPlanningNowMs = Date.now();
    if (canBuildOnConfirmedBlock) {
      const contracts = yield* MidgardContracts;
      const lucid = yield* acquireCommitLucidOnce;
      if (preIngestionSchedulerWindowResolved) {
        currentSchedulerWindow = preIngestionSchedulerWindow;
      } else {
        yield* lucid.switchToOperatorsMainWallet;
        currentSchedulerWindow = yield* resolveCurrentOperatorSchedulerWindow(
          lucid.api,
          contracts,
        );
      }
      if (currentSchedulerWindow !== undefined) {
        const latestEndTimeMs = Number(latestEndTimeMsForSchedulerPlanning);
        const txBackedCandidateEndTime =
          establishEndTimeFromTxRequests(mempoolTxs);
        const candidateEndTimeMs = Option.isSome(txBackedCandidateEndTime)
          ? txBackedCandidateEndTime.value.getTime()
          : userEventOnlyEndTime.getTime();
        // A source-owned commit's history horizon caps its end; it is not a
        // floor. The current window fits whenever some end inside it clears
        // the monotonic and current-time floors. Selected L2 transactions are
        // timestamped no later than the worker start, below the current-time
        // floor.
        currentWindowCommitEndTimeFit =
          workerInput.history === undefined
            ? resolveCommitEndTimeFit({
                lucid: lucid.api,
                latestEndTime: latestEndTimeMs,
                candidateEndTime: candidateEndTimeMs,
                nowMs: schedulerPlanningNowMs,
                minimumFutureBufferMs: COMMIT_MINIMUM_FUTURE_BUFFER_MS,
                maximumEndTimeMs: currentSchedulerWindow.endTimeMs,
              })
            : resolveLatestFeasibleCommitEndTime({
                lucid: lucid.api,
                latestEndTime: latestEndTimeMs,
                nowMs: schedulerPlanningNowMs,
                minimumFutureBufferMs: HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
                maximumEndTimeMs: currentSchedulerWindow.endTimeMs,
              });
      }
    }
    const schedulerAwareCommitSelection = planSchedulerAwareCommitSelection({
      candidateTxs: mempoolTxs,
      userEventOnlyEndTime,
      currentSchedulerWindow,
      currentBlockStartTimeMs: currentBlockStartTime.getTime(),
      nowMs: schedulerPlanningNowMs,
      ...schedulerAwareCommitWindowBudgets(workerInput.history !== undefined),
      currentWindowCommitEndTimeFit,
    });
    if (
      schedulerAwareCommitSelection.status === "using_current_scheduler_window"
    ) {
      yield* Effect.logInfo(
        `🔹 Scheduler-aware commit planner using current scheduler window (${schedulerAwareCommitSelection.reason},user_event_end_time=${schedulerAwareCommitSelection.userEventOnlyEndTime.toISOString()}).`,
      );
    } else if (
      schedulerAwareCommitSelection.status ===
        "current_scheduler_budget_too_low" ||
      schedulerAwareCommitSelection.status ===
        "current_scheduler_end_time_floor_exceeds_window"
    ) {
      yield* Effect.logInfo(
        `🔹 Scheduler-aware commit planner will not cap to current scheduler window (${schedulerAwareCommitSelection.reason}).`,
      );
    }
    const daFrameLimitBytes = resolveMaxDaEnvelopeBytes(
      deploymentIdentity,
      nodeConfig,
    );
    const daFrameInnerLimit = maxDaBlockEntryBytes(daFrameLimitBytes);
    const stream = canBuildOnConfirmedBlock ? offers : undefined;
    const streamed = stream !== undefined;
    const limits = {
      ...DEFAULT_COMMIT_BATCH_BUDGET_LIMITS,
      maxL2TxCount: nodeConfig.COMMIT_MAX_L2_TX_COUNT,
      maxLedgerOpCount: nodeConfig.COMMIT_MAX_LEDGER_OP_COUNT,
      maxTransitionStepCount: nodeConfig.COMMIT_MAX_TRANSITION_STEP_COUNT,
      blockExUnitsBudget: nodeConfig.BLOCK_EX_UNITS_BUDGET,
      maxDaPayloadBytes: daFrameInnerLimit,
    };
    const budgetedCommitSelection = planCommitBatchBudgets({
      streamed,
      candidateTxs: schedulerAwareCommitSelection.candidateTxs,
      limits,
    });
    const batchSelectedAtMs = Date.now();
    if (
      budgetedCommitSelection.plan.selectedTxCount > 0 ||
      budgetedCommitSelection.prunedTxCount > 0
    ) {
      yield* Effect.logInfo(
        `🔹 Commit batch planner selected tx_count=${budgetedCommitSelection.plan.selectedTxCount.toString()}, tx_bytes=${budgetedCommitSelection.plan.selectedTxBytes.toString()}, estimated_da_payload_bytes=${budgetedCommitSelection.plan.estimatedDaPayloadBytes.toString()}, stop_reason=${budgetedCommitSelection.plan.stopReason}, pruned_tx_count=${budgetedCommitSelection.prunedTxCount.toString()}.`,
      );
    }
    let candidateTxs = budgetedCommitSelection.candidateTxs;
    yield* Effect.logInfo(
      `pipeline_trace phase=batch_selected at_ms=${batchSelectedAtMs.toString()} elapsed_ms=${Math.max(0, batchSelectedAtMs - workerStartedAtMs).toString()} selected_tx_count=${budgetedCommitSelection.plan.selectedTxCount.toString()} selected_tx_bytes=${budgetedCommitSelection.plan.selectedTxBytes.toString()} stop_reason=${budgetedCommitSelection.plan.stopReason}`,
    );
    const effectiveUserEventOnlyEndTime =
      schedulerAwareCommitSelection.userEventOnlyEndTime;
    const lucidForEventPlan = yield* acquireCommitLucidOnce;
    const eventPlan = yield* planHistoryCommitEventWindow({
      latestEndTime:
        latestEndTimeMsForSchedulerPlanning ?? currentBlockStartTime.getTime(),
      nowMs: schedulerPlanningNowMs,
      horizonMs: Math.min(
        eventHorizonMs,
        effectiveUserEventOnlyEndTime.getTime(),
      ),
      schedulerWindowStartTimeMs: currentSchedulerWindow?.startTimeMs,
      schedulerWindowEndTimeMs: schedulerAwareCommitSelection.blockEndTimeCapMs,
      limits: COMMIT_EVENT_LIMITS,
    }).pipe(Effect.provideService(Lucid, lucidForEventPlan));
    if (eventPlan.kind === "clock_hold") {
      yield* Effect.logInfo(
        `Commit clock cannot clear the selected scheduler window: ${eventPlan.clockFit.reason}`,
      );
      return { type: "NothingToCommitOutput" } satisfies WorkerOutput;
    }
    if (eventPlan.window.mode === "instant_exceeds_cap")
      return yield* Effect.fail(
        new CommitWorkerInvariantError({
          message: `catch_up_instant_exceeds_cap inclusion_time_ms=${eventPlan.window.inclusionTimeMs}`,
        }),
      );
    if (eventPlan.window.mode === "empty")
      return yield* nothingToCommitWithNoWork(notifyParent);
    const blockTimeMs = eventPlan.blockTimeMs;
    const blockEndTimeCapMs = eventPlan.clockFit.maximumEndTimeMs;
    let fixedHistoryEndTime = new Date(eventPlan.window.endTimeMs);
    if (eventPlan.window.mode === "catch_up") candidateTxs = [];
    const { deposits, forcedTransactions, withdrawals } =
      eventPlan.window.counts;
    if (
      candidateTxs.length === 0 &&
      deposits + forcedTransactions + withdrawals === 0
    ) {
      yield* Effect.logInfo(
        "🔹 No pending tx/user-event work for block commitment; skipping commit base hydration.",
      );
      return yield* nothingToCommitWithNoWork(notifyParent);
    }

    const baseHydrationStartedAtMs = Date.now();
    const commitBase = yield* resolveCommitBase({
      availableConfirmedBlock,
      nativeMpfRoot: workerInput.nativeMpf.durableRoot,
      openLedger: (root, outputs) =>
        workerLedger(nativeMpfClient, root, outputs),
    });
    const nativeMpfOwnerBinarySha256 = workerInput.nativeMpf.ownerBinarySha256;
    const forkNativeMpfContext = Effect.gen(function* () {
      const context: NativeMpfBuildContext = {
        client: nativeMpfClient,
        handle: yield* Effect.tryPromise({
          try: () => nativeMpfClient.fork(commitBase.root),
          catch: (cause) =>
            new CommitWorkerInvariantError({
              message: `Architecture G fork failed: ${String(cause)}`,
            }),
        }),
        ownerBinarySha256: nativeMpfOwnerBinarySha256,
      };
      if (nativeMpfState !== undefined) {
        nativeMpfState.context = context;
      }
      return context;
    });
    const nativeMpfContext = yield* forkNativeMpfContext;
    yield* Effect.logInfo(
      `🔹 Commit base hydration phase completed duration_ms=${Math.max(
        0,
        Date.now() - baseHydrationStartedAtMs,
      ).toString()},source=${commitBase.source}`,
    );
    // The slot mapping is plain node-selected data, which keeps candidate
    // construction provider-free.
    const proofValidationSlotConfig =
      workerInput.data.forcedValidationSlotConfig;
    const additivePlan = yield* planAdditiveCommitDa({
      streamed,
      window: eventPlan.window,
      candidates: candidateTxs,
      maxInnerBytes: daFrameInnerLimit,
    });
    if (additivePlan.kind === "frame_hold") {
      if (notifyParent !== undefined)
        yield* notifyParent({
          type: "CommitDaFrameNotice",
          status: "events_overflow",
          detail: additivePlan.reason,
        });
      yield* Effect.logError(additivePlan.reason).pipe(
        Effect.annotateLogs({ alarm: "catch_up_da_frame_hold" }),
      );
      return yield* Effect.fail(
        new CommitWorkerInvariantError({ message: additivePlan.reason }),
      );
    }
    yield* notifyCommitPlanningSelection({
      notify: notifyParent,
      workerInput,
      parent: latestBlockForSchedulerPlanning,
      identity: deploymentIdentity,
      baseRoot: commitBase.root,
      startTimeMs:
        latestEndTimeMsForSchedulerPlanning ?? currentBlockStartTime.getTime(),
      blockTimeMs,
      canonicalHorizonMs: eventHorizonMs,
      eligibleCutoffMs: Math.min(
        eventHorizonMs,
        effectiveUserEventOnlyEndTime.getTime(),
        blockTimeMs,
      ),
      groups: eventPlan.groups,
      plan: additivePlan,
    });
    fixedHistoryEndTime = new Date(additivePlan.window.endTimeMs);
    if (additivePlan.candidateCount < candidateTxs.length) {
      candidateTxs = candidateTxs.slice(0, additivePlan.candidateCount);
    }
    // Exactly one native build. No failed frame can restart a descending replay
    // against this fixed commit clock; an underestimate is a visible bound defect.
    const mpfProcessingStartedAtMs = Date.now();
    const txDeltas = yield* readCommitTxDeltas(candidateTxs);
    const { protocolParams } = yield* MidgardContracts;
    const { minFeeA, minFeeB } = yield* Effect.tryPromise(() =>
      readProtocolFees(lucidForEventPlan.api, protocolParams.policyId),
    );
    const config = {
      maxLedgerOps: nodeConfig.COMMIT_MAX_LEDGER_OP_COUNT,
      maxTransitionSteps: nodeConfig.COMMIT_MAX_TRANSITION_STEP_COUNT,
      baseLedger: commitBase.ledger,
      forcedValidation: {
        expectedNetworkId: EXPECTED_NETWORK_ID,
        minFeeA,
        minFeeB,
        bucketConcurrency: nodeConfig.VALIDATION_G4_BUCKET_CONCURRENCY,
        slotForUnixTime: (unixTimeMs) =>
          BigInt(
            unixTimeToSlotForConfig(unixTimeMs, proofValidationSlotConfig),
          ),
        l1SlotConfig: proofValidationSlotConfig,
      },
      onMempoolLedgerReverted:
        notifyParent === undefined
          ? undefined
          : (outRefs, rejected) =>
              notifyParent(mempoolLedgerRevertedNotice(outRefs, rejected)),
      onCommitBuildAlarm: (alarm, stage) =>
        notifyParent?.({ type: "CommitBuildAlarmNotice", alarm, stage }) ??
        Effect.void,
      commitEvictions,
      nativeMpf: nativeMpfContext,
    } satisfies Omit<ProcessMpfsConfig, "txDeltas">;
    const pages =
      !canBuildOnConfirmedBlock || fixedHistoryEndTime.getTime() !== blockTimeMs
        ? undefined
        : planCommitContinuations({
            scope: yield* Effect.scope,
            stream,
            candidates: schedulerAwareCommitSelection.candidateTxs,
            cursor:
              schedulerAwareCommitSelection.prunedTxCount === 0
                ? page.nextCursor
                : null,
            pageLimit: mempoolPageLimit,
            upTo: new Date(workerStartedAtMs),
            time: fixedHistoryEndTime,
            maxBlocks: workerInput.data.maxCommitBlocks,
            limits,
            daFrameLimitBytes,
            seal,
            notifyParent,
            config,
          });
    const processed = yield* processMpfs(candidateTxs, {
      ...config,
      stream,
      normalDaBudget: additivePlan.normalBudget,
      onMempoolPrefix: pages?.onMempoolPrefix,
      fixedBlockEndTime: fixedHistoryEndTime,
      fixedBlockTime: new Date(blockTimeMs),
      currentBlockStartTime: canBuildOnConfirmedBlock
        ? currentBlockStartTime
        : undefined,
      depositVisibilityBarrierTime: canBuildOnConfirmedBlock
        ? depositIngestionBarrierTime
        : undefined,
      withdrawalVisibilityBarrierTime: canBuildOnConfirmedBlock
        ? withdrawalIngestionBarrierTime
        : undefined,
      txOrderVisibilityBarrierTime: canBuildOnConfirmedBlock
        ? depositIngestionBarrierTime
        : undefined,
      depositOnlyEndTime: canBuildOnConfirmedBlock
        ? effectiveUserEventOnlyEndTime
        : undefined,
      txDeltas,
      recordCorpusPath: nodeConfig.MPF_RECORD_CORPUS,
    });
    const measuredDa = yield* verifyAdditiveCommitDaFrame({
      processed,
      additivePlan,
      daFrameInnerLimit,
      daFrameLimitBytes,
      notifyParent,
    });
    const mpfProcessingFinishedAtMs = Date.now();
    yield* Effect.logInfo(
      `pipeline_trace phase=mpf_processing_finished at_ms=${mpfProcessingFinishedAtMs.toString()} duration_ms=${Math.max(0, mpfProcessingFinishedAtMs - mpfProcessingStartedAtMs).toString()}`,
    );

    const {
      utxoRoot,
      txRoot,
      transitionTraceRoot,
      eventToStepRoot,
      transitionTraceMembers,
      eventToStepMembers,
      transitionStepCount,
      totalFees,
      ledgerDelta,
      includedDepositEntries,
      includedDepositEventIds,
      includedForcedTransactionEntries,
      includedForcedTransactionEventIds,
      includedWithdrawalEntries,
      includedWithdrawalEventIds,
      nativeMpfReplay,
      nativeMpfHandle,
    } = processed;

    const processedMempoolTxs = processed.processedMempoolTxs;
    const sizeOfProcessedTxs = processed.sizeOfProcessedTxs;
    if (processed.rejectedMempoolTxHashes.length > 0) {
      yield* Effect.logWarning(
        `Rejected ${processed.rejectedMempoolTxHashes.length} malformed tx(s) during commitment preprocessing.`,
      );
    }
    if (includedDepositEntries.length > 0) {
      yield* Effect.logInfo(
        `🔹 Commitment pre-state includes ${includedDepositEntries.length} due deposit UTxO(s).`,
      );
    }
    if (includedWithdrawalEntries.length > 0) {
      yield* Effect.logInfo(
        `🔹 Commitment pre-state includes ${includedWithdrawalEntries.length} due withdrawal event(s).`,
      );
    }
    if (includedForcedTransactionEntries.length > 0) {
      yield* Effect.logInfo(
        `🔹 Commitment source set includes ${includedForcedTransactionEntries.length} due tx-order event(s).`,
      );
    }

    const optEndTime = establishEndTimeFromTxRequests(processedMempoolTxs);
    const submissionContracts = yield* MidgardContracts;
    const submissionLucid = yield* acquireCommitLucidOnce;
    if (availableConfirmedBlock === "") {
      const candidate = {
        endTimeMs: fixedHistoryEndTime.getTime(),
        roots: {
          utxos: utxoRoot,
          transactions: txRoot,
          transitionTrace: transitionTraceRoot,
          eventToStep: eventToStepRoot,
        } satisfies CommitCandidateRoots,
      };
      return {
        type: "SkippedSubmissionOutput",
        candidate,
      } satisfies WorkerOutput;
    } else {
      yield* Effect.logInfo(
        "🔹 Previous submitted block is now confirmed, deserializing...",
      );
      const latestBlock = yield* deserializeStateQueueUTxO(
        availableConfirmedBlock,
      );

      const commonCommitInput = {
        measuredDa,
        seal,
        contracts: submissionContracts,
        deploymentIdentity,
        hubOraclePolicyId,
        latestBlock,
        endTime: fixedHistoryEndTime,
        blockTimeMs,
        includedDepositEntries,
        includedDepositEventIds,
        includedForcedTransactionEntries,
        includedForcedTransactionEventIds,
        includedWithdrawalEntries,
        includedWithdrawalEventIds,
        workerInput,
        commitAnchor,
        blockEndTimeCapMs,
        utxoRoot,
        txRoot,
        transitionTraceRoot,
        eventToStepRoot,
        transitionTraceMembers,
        eventToStepMembers,
        transitionStepCount,
        totalFees,
        ledgerDelta,
        selectedBaseUtxosRoot: commitBase.root,
        afterDaFrameAccepted: notifyParent?.(COMMIT_DA_FRAME_FITS_NOTICE),
        nativeMpfReplay,
        nativeMpfHandle,
      };
      const submission = Option.isNone(optEndTime)
        ? submitDepositOnlyCommit(commonCommitInput)
        : submitTxBackedCommit({
            continuations:
              pages === undefined ? [] : yield* pages.build(processed),
            ...commonCommitInput,
            processedMempoolTxs,
            sizeOfProcessedTxs,
          });
      const output = yield* submission.pipe(
        Effect.provideService(Lucid, submissionLucid),
      );
      if (
        nativeMpfState &&
        "nativeMpfPromotion" in output &&
        output.nativeMpfPromotion
      )
        nativeMpfState.preserve = true;
      return output;
    }
  }).pipe(Effect.scoped);
