import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import type { SqlClient } from "@effect/sql";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { NodeConfig } from "../../services/config.make-config.js";
import {
  HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
  historyCommitTimingBudget,
} from "../../services/history-commit-window.js";
import {
  IntentJournal,
  journaledIntent,
} from "../../services/intent-journal.js";
import { Lucid } from "../../services/lucid.js";
import type { ContractDeploymentIdentityValue } from "../../services/midgard-contracts.load-reference-script-auth-validator.js";
import {
  type NoInlineSubmitDefer,
  type TxSignError,
  TxSubmitError,
} from "../../transactions/utils.await-required-output-visibility.js";
import { handleSignSubmitNoConfirmation } from "../../transactions/utils.await-submitted-transaction-confirmation.js";
import type { NoInlineSubmitRecoveryOptions } from "../../transactions/utils.submit-recovery-options.js";
import {
  COMMIT_MINIMUM_FUTURE_BUFFER_MS,
  type CommitTimingBudget,
  commitTimingBudget,
  formatCommitTimingBudget,
  makeSubmitSlotAnchoredClock,
  resolveAlignedCommitEndTime,
  resolveCommitValidityInterval,
} from "../utils/commit-end-time.js";
import {
  fetchRealStateQueueWitnessContext,
  invalidateStateQueueWitnessCache,
} from "../utils/scheduler-refresh.fetch-real-state-queue-witness-context.js";
import type {
  CommitTimingDueWork,
  RealStateQueueWitnessContext,
} from "../utils/scheduler-refresh.scheduler-refresh-due-work-from-no-inline-submit-defer.js";
import {
  getLatestBlockDatumEndTime,
  hashBlockHeaderLocal,
  resolveCommitAppendFenceReferencesLocal,
  updateLatestBlocksDatumAndGetTheNewHeaderLocal,
} from "./state-queue.js";

const COMMIT_WINDOW_STABILIZATION_MAX_ATTEMPTS = 4;

/** Whether a no-inline defer left anything to resubmit: the pre-submit check
 * defers before the signed intent is persisted, so nothing was sent; the
 * provider-slot and early-validity defers follow the persist and a provider
 * refusal of the bytes as not yet valid; the follower's intent stage (S6)
 * resubmits the journaled bytes unchanged on each new tip until they land or
 * are dead. */
export const commitSubmitDeferMessage = (defer: NoInlineSubmitDefer) =>
  `Commit block submit deferred in no-inline mode (${defer.kind}, current slot ${defer.currentSlot.toString()}, target slot ${defer.targetSlot.toString()}, due slot ${defer.dueSlot.toString()}): ${
    defer.kind === "pre_submit_validity"
      ? "before its signed intent was persisted; nothing was sent"
      : "the provider refused its persisted signed intent as not yet valid; the signed intent is retained for rebroadcast of its exact bytes"
  }`;

/** The commit's deferred submit as an error that carries the due slot. */
export const commitSubmitDeferError = (
  defer: NoInlineSubmitDefer,
  headerHash: string,
) =>
  new TxSubmitError({
    message: commitSubmitDeferMessage(defer),
    txHash: headerHash,
    dueSlot: defer.dueSlot,
    cause: defer,
  });

export type BuiltCommitTx = {
  readonly preparedTxHash: string;
  readonly newHeaderHash: string;
  readonly newHeader: SDK.Header;
  readonly newHeaderCbor: Buffer;
  /** The header's covered window end. */
  readonly blockEndTimeMs: number;
  /** The node's `block_time`: the commit's inclusive validity upper bound. */
  readonly blockTimeMs: number;
  readonly txValidFromMs: number;
  readonly txValidToMs: number;
  readonly signAndSubmitProgram: Effect.Effect<
    string,
    TxSignError | TxSubmitError
  >;
  readonly txSize: number;
};

export type CommitBuildResult = BuiltCommitTx | CommitTimingDueWork;

const isCommitTimingDueWork = (
  value: RealStateQueueWitnessContext | CommitTimingDueWork,
): value is CommitTimingDueWork => "type" in value;

export const buildUnsignedCommitTx = (
  contracts: SDK.MidgardValidators,
  latestBlock: SDKStateQueue.StateQueueUTxO,
  utxosRoot: string,
  txsRoot: string,
  depositsRoot: string,
  withdrawalsRoot: string,
  transitionCommitments: SDK.HeaderTransitionCommitments,
  _consensusProfile: ContractDeploymentIdentityValue["consensusProfile"],
  endDate: Date,
  maximumEndTimeMs?: number,
  fixedBlockTimeMs?: number,
): Effect.Effect<
  CommitBuildResult,
  | SDKStateQueue.StateQueueError
  | SDK.DataCoercionError
  | SDK.HeaderTransitionCommitmentsError
  | SDK.HashingError
  | SDK.LucidError
  | SDK.LinkedListError
  | TxSignError
  | TxSubmitError,
  Lucid | NodeConfig | SqlClient.SqlClient | IntentJournal
> =>
  Effect.gen(function* () {
    const journal = yield* IntentJournal;
    // The plan opens before this build's first L1 read. The caller's
    // read of `latestBlock` precedes it; that tail is the commit's input, so
    // the commit lands only on a chain that holds it.
    const plan = yield* journal.openPlan;
    // The selected fixed clock crosses the worker boundary; an ambient
    // follower service does not determine this attempt's timing policy.
    const ownedWindow = fixedBlockTimeMs !== undefined;
    const checkTimingBudget = ownedWindow
      ? historyCommitTimingBudget
      : commitTimingBudget;
    const lucid = yield* Lucid;
    const nodeConfig = yield* NodeConfig;
    const submitSlotSnapshot = lucid.submitSlotSnapshot;
    const initialSubmitSlotSnapshot = yield* submitSlotSnapshot().pipe(
      Effect.mapError(
        (cause) =>
          new SDK.LucidError({
            message:
              "Failed to acquire the submit-slot snapshot for commit timing",
            cause,
          }),
      ),
    );
    const anchoredNowMs = makeSubmitSlotAnchoredClock(
      initialSubmitSlotSnapshot.observedAtMs,
    );
    const latestEndTime = Number(
      (yield* getLatestBlockDatumEndTime(latestBlock.datum)).getTime(),
    );
    const candidateEndTimeMs = endDate.getTime();
    if (
      !Number.isSafeInteger(candidateEndTimeMs) ||
      candidateEndTimeMs <= latestEndTime
    ) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Refusing to build a block with a non-monotonic semantic end-time",
          cause: `candidate_end_time_ms=${String(candidateEndTimeMs)},latest_end_time_ms=${latestEndTime.toString()}`,
        }),
      );
    }

    if (
      fixedBlockTimeMs !== undefined &&
      (!Number.isSafeInteger(fixedBlockTimeMs) ||
        candidateEndTimeMs > fixedBlockTimeMs ||
        (transitionCommitments.l2TransactionCount > 0n &&
          candidateEndTimeMs !== fixedBlockTimeMs))
    )
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Selected coverage or normal transactions disagree with the fixed commit clock",
          cause: {
            candidateEndTimeMs,
            fixedBlockTimeMs,
            l2TransactionCount: transitionCommitments.l2TransactionCount,
          },
        }),
      );

    // The worker's Lucid service starts without a selected wallet. Select the
    // operator wallet before any scheduler refresh or witness lookup that
    // depends on wallet address or spendable operator inputs.
    yield* lucid.switchToOperatorsMainWallet;
    let commitValidityResolutionNow = anchoredNowMs();
    const resolveCommitValidityWindow = () =>
      resolveAlignedCommitEndTime({
        lucid: lucid.api,
        latestEndTime,
        candidateEndTime: fixedBlockTimeMs ?? candidateEndTimeMs,
        nowMs: commitValidityResolutionNow,
        minimumFutureBufferMs: ownedWindow
          ? HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS
          : COMMIT_MINIMUM_FUTURE_BUFFER_MS,
      });
    const fixedHistoryEnd = fixedBlockTimeMs;
    const finalEndTimeCap =
      fixedHistoryEnd === undefined
        ? maximumEndTimeMs
        : Math.min(fixedHistoryEnd, maximumEndTimeMs ?? fixedHistoryEnd);
    const enforceCommitValidityCap = (
      commitValidityWindow: ReturnType<typeof resolveCommitValidityWindow>,
      stage: string,
    ) =>
      finalEndTimeCap !== undefined &&
      commitValidityWindow.resolvedEndTime - 1 > finalEndTimeCap
        ? Effect.fail(
            new SDKStateQueue.StateQueueError({
              message:
                "Resolved commit transaction validity exceeds the selected scheduler window cap",
              cause: `stage=${stage},resolved_valid_to_ms=${commitValidityWindow.resolvedEndTime.toString()},resolved_header_end_time_ms=${(commitValidityWindow.resolvedEndTime - 1).toString()},maximum_end_time_ms=${finalEndTimeCap.toString()},candidate_end_time_ms=${candidateEndTimeMs.toString()},aligned_candidate_valid_to_ms=${commitValidityWindow.alignedCandidateEndTime.toString()},minimum_monotonic_valid_to_ms=${commitValidityWindow.minimumMonotonicEndTime.toString()},minimum_current_time_valid_to_ms=${commitValidityWindow.minimumCurrentTimeEndTime.toString()}`,
            }),
          )
        : Effect.void;
    let commitValidityWindow = resolveCommitValidityWindow();
    yield* enforceCommitValidityCap(commitValidityWindow, "initial_resolution");
    let witnessContext: RealStateQueueWitnessContext | undefined;
    let lastFailedBudget: CommitTimingBudget | undefined;
    for (
      let stabilizationAttempts = 1;
      stabilizationAttempts <= COMMIT_WINDOW_STABILIZATION_MAX_ATTEMPTS;
      stabilizationAttempts += 1
    ) {
      const preWitnessBudget = checkTimingBudget({
        checkpoint: "pre_witness",
        resolvedEndTimeMs: commitValidityWindow.resolvedEndTime,
        nowMs: anchoredNowMs(),
      });
      if (!preWitnessBudget.satisfied) {
        lastFailedBudget = preWitnessBudget;
        commitValidityResolutionNow = anchoredNowMs();
        const refreshedCommitValidityWindow = resolveCommitValidityWindow();
        yield* Effect.logWarning(
          `Commit timing budget too low before witness assembly; rebuilding with refreshed transaction validity (${formatCommitTimingBudget(preWitnessBudget)},candidate_end=${candidateEndTimeMs},next_valid_to=${refreshedCommitValidityWindow.resolvedEndTime},attempt=${stabilizationAttempts}/${COMMIT_WINDOW_STABILIZATION_MAX_ATTEMPTS}).`,
        );
        yield* enforceCommitValidityCap(
          refreshedCommitValidityWindow,
          "pre_witness_refresh",
        );
        commitValidityWindow = refreshedCommitValidityWindow;
        continue;
      }

      const witnessEndTime = commitValidityWindow.resolvedEndTime;
      yield* enforceCommitValidityCap(
        commitValidityWindow,
        "before_witness_lookup",
      );
      const witnessResult = yield* fetchRealStateQueueWitnessContext(
        lucid.api,
        contracts,
        witnessEndTime,
        lucid.referenceScriptsAddress,
        submitSlotSnapshot,
        false,
      );
      if (isCommitTimingDueWork(witnessResult)) {
        return witnessResult;
      }
      const appendFenceReferences =
        yield* resolveCommitAppendFenceReferencesLocal(
          lucid.api,
          {
            stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
            stateQueuePolicyId: contracts.stateQueue.policyId,
          },
          latestBlock,
        );
      witnessContext = { ...witnessResult, ...appendFenceReferences };
      const preBuildBudget = checkTimingBudget({
        checkpoint: "pre_build",
        resolvedEndTimeMs: witnessEndTime,
        nowMs: anchoredNowMs(),
      });
      if (!preBuildBudget.satisfied) {
        lastFailedBudget = preBuildBudget;
        commitValidityResolutionNow = anchoredNowMs();
        const refreshedCommitValidityWindow = resolveCommitValidityWindow();
        yield* Effect.logWarning(
          `Commit timing budget too low after witness assembly; rebuilding with refreshed transaction validity (${formatCommitTimingBudget(preBuildBudget)},candidate_end=${candidateEndTimeMs},previous_valid_to=${commitValidityWindow.resolvedEndTime},next_valid_to=${refreshedCommitValidityWindow.resolvedEndTime},attempt=${stabilizationAttempts}/${COMMIT_WINDOW_STABILIZATION_MAX_ATTEMPTS}).`,
        );
        yield* enforceCommitValidityCap(
          refreshedCommitValidityWindow,
          "pre_build_refresh",
        );
        commitValidityWindow = refreshedCommitValidityWindow;
        continue;
      }

      const {
        alignedCandidateEndTime,
        minimumMonotonicEndTime,
        resolvedEndTime: txValidToMs,
      } = commitValidityWindow;
      // The block time is the commit's inclusive validity upper bound; the
      // header names it as its slot, and every validity verdict in the block
      // is taken at that slot.
      const { validFromMs: txValidFromMs, inclusiveUpperBoundMs: blockTimeMs } =
        resolveCommitValidityInterval({
          lucid: lucid.api,
          submitSlotSnapshot: initialSubmitSlotSnapshot,
          validToMs: txValidToMs,
        });
      // The selected event window is fixed independently of transaction validity.
      const blockEndTimeMs =
        fixedBlockTimeMs === undefined ? blockTimeMs : candidateEndTimeMs;
      if (txValidToMs !== alignedCandidateEndTime) {
        yield* Effect.logWarning(
          `Adjusted commit transaction validity and bound the committed header to its inclusive upper bound (candidate_end=${candidateEndTimeMs},header_end=${blockEndTimeMs},candidate_valid_to=${alignedCandidateEndTime},minimum=${minimumMonotonicEndTime},selected_valid_from=${txValidFromMs},selected_valid_to=${txValidToMs},latest_block_end=${latestEndTime}).`,
        );
      }
      yield* enforceCommitValidityCap(
        commitValidityWindow,
        "before_header_build",
      );
      yield* Effect.logInfo("🔹 Finding updated block datum and new header...");
      const { nodeDatum: updatedNodeDatum, header: newHeader } =
        yield* updateLatestBlocksDatumAndGetTheNewHeaderLocal(
          lucid.api,
          latestBlock.datum,
          utxosRoot,
          txsRoot,
          depositsRoot,
          withdrawalsRoot,
          transitionCommitments,
          BigInt(blockEndTimeMs),
          {
            blockSlot: BigInt(lucid.api.unixTimeToSlot(blockTimeMs)),
            expectedNetworkId: nodeConfig.NETWORK === "Mainnet" ? 1n : 0n,
            minFeeA: nodeConfig.MIN_FEE_A,
            minFeeB: nodeConfig.MIN_FEE_B,
          },
        );

      const newHeaderHash = yield* hashBlockHeaderLocal(newHeader);
      yield* Effect.logInfo(`🔹 New header hash is: ${newHeaderHash}`);
      yield* Effect.logInfo(
        "🔹 Building commitment with real state_queue witness context.",
      );
      yield* Effect.logInfo("🔹 Building block commitment transaction...");

      const { tx: txBuilder } =
        yield* SDKStateQueue.buildCommitBlockHeaderTxProgram({
          lucid: lucid.api,
          contracts,
          latestBlock,
          updatedNodeDatum,
          newHeader,
          validFrom: txValidFromMs,
          validTo: txValidToMs,
          witness: witnessContext,
          headerNodeLovelace: SDKStateQueue.STATE_QUEUE_NODE_MIN_LOVELACE,
        }).pipe(
          Effect.tapError(() =>
            Effect.sync(() => invalidateStateQueueWitnessCache(lucid.api)),
          ),
        );

      const txSize = txBuilder.toCBOR().length / 2;
      yield* Effect.logInfo(
        `🔹 Transaction built successfully. Size: ${txSize}`,
      );

      const preSubmitBudget = checkTimingBudget({
        checkpoint: "pre_submit",
        resolvedEndTimeMs: txValidToMs,
        nowMs: anchoredNowMs(),
      });
      if (!preSubmitBudget.satisfied) {
        lastFailedBudget = preSubmitBudget;
        commitValidityResolutionNow = anchoredNowMs();
        const refreshedCommitValidityWindow = resolveCommitValidityWindow();
        yield* Effect.logWarning(
          `Commit timing budget too low before submission; rebuilding transaction validity before pending journal preparation (${formatCommitTimingBudget(preSubmitBudget)},candidate_end=${candidateEndTimeMs},previous_valid_to=${commitValidityWindow.resolvedEndTime},next_valid_to=${refreshedCommitValidityWindow.resolvedEndTime},attempt=${stabilizationAttempts}/${COMMIT_WINDOW_STABILIZATION_MAX_ATTEMPTS}).`,
        );
        yield* enforceCommitValidityCap(
          refreshedCommitValidityWindow,
          "pre_submit_refresh",
        );
        commitValidityWindow = refreshedCommitValidityWindow;
        continue;
      }

      yield* enforceCommitValidityCap(
        commitValidityWindow,
        "before_pending_journal_preparation",
      );

      const submitRecoveryOptions: NoInlineSubmitRecoveryOptions = {
        label: "commit-block",
        slotSnapshot: submitSlotSnapshot,
        requireSlotForBoundedTx: true,
        maxPreSubmitWaitMs: preSubmitBudget.remainingBudgetMs,
        inlineWaitPolicy: "defer_positive_wait",
        noInlineSubmitDefer: {
          key: `commit-block:${newHeaderHash}`,
          dependencyKey: `commit-block:${newHeaderHash}`,
          invalidationKey: `commit-block:${newHeaderHash}`,
        },
        // The signed intent is journaled: the own-journal disposition releases
        // it once its base output is spent, and landed-block processing
        // records a landing.
        unknownInputsFailFast: true,
      };
      const signAndSubmitProgram = handleSignSubmitNoConfirmation(
        lucid.api,
        txBuilder,
        journaledIntent(
          "commit",
          `commit:tail=${latestBlock.utxo.txHash}#${latestBlock.utxo.outputIndex.toString()}`,
          plan,
          Buffer.from(newHeaderHash, "hex"),
        ),
        submitRecoveryOptions,
      )
        .pipe(
          Effect.flatMap((result) =>
            result.status === "submitted"
              ? Effect.succeed(result.txHash)
              : Effect.fail(
                  commitSubmitDeferError(result.defer, newHeaderHash),
                ),
          ),
        )
        .pipe(
          Effect.tapError(() =>
            Effect.sync(() => invalidateStateQueueWitnessCache(lucid.api)),
          ),
          Effect.provideService(IntentJournal, journal),
          Effect.withSpan("handleSignSubmit-commit-block"),
        );

      return {
        preparedTxHash: txBuilder.toHash(),
        newHeaderHash,
        newHeader,
        newHeaderCbor: Buffer.from(
          LucidData.to(newHeader as never, SDK.Header as never),
          "hex",
        ),
        blockEndTimeMs,
        blockTimeMs,
        txValidFromMs,
        txValidToMs,
        signAndSubmitProgram,
        txSize,
      };
    }

    return yield* Effect.fail(
      new SDKStateQueue.StateQueueError({
        message:
          "Failed to stabilize the commit timing budget before building the block commitment transaction",
        cause: `attempts=${COMMIT_WINDOW_STABILIZATION_MAX_ATTEMPTS},candidate_end_time_ms=${candidateEndTimeMs.toString()},last_failed_checkpoint=${lastFailedBudget?.checkpoint ?? "none"},last_selected_valid_to_ms=${commitValidityWindow.resolvedEndTime},last_budget=${lastFailedBudget === undefined ? "none" : formatCommitTimingBudget(lastFailedBudget)},witness_context=${witnessContext === undefined ? "missing" : "present"},clock_anchor_observed_at_ms=${initialSubmitSlotSnapshot.observedAtMs},clock_now_ms=${anchoredNowMs()}`,
      }),
    );
  });
