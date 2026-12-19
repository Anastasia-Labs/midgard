import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import type { SqlClient } from "@effect/sql";
import { coreToTxOutput } from "@lucid-evolution/lucid";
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
import {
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
  type BuiltCommitTx,
  type CommitBlock,
  type CommitBuildResult,
  commitSubmitDeferError,
  commitSubmitDeferMessage,
  type PrepareDaCommitProofFn,
} from "./build-unsigned-tx.types.js";
import { coSignCommitExtraSigners } from "./co-sign-extra-signers.js";
import {
  getLatestBlockDatumEndTime,
  prepareCommitBlocks,
  updateLatestBlocksDatumAndGetTheNewHeaderLocal,
  verifyCommitTailUnchangedLocal,
} from "./state-queue.js";

export {
  type BuiltCommitTx,
  type CommitBuildResult,
  commitSubmitDeferError,
  commitSubmitDeferMessage,
  type PrepareDaCommitProofFn,
};

const COMMIT_WINDOW_STABILIZATION_MAX_ATTEMPTS = 4;

const isCommitTimingDueWork = (
  value: RealStateQueueWitnessContext | CommitTimingDueWork,
): value is CommitTimingDueWork => "type" in value;

export const buildUnsignedCommitTx = <DaE = never, DaR = never>(
  contracts: SDK.MidgardValidators,
  latestBlock: SDKStateQueue.StateQueueUTxO,
  candidates: readonly CommitBlock<DaE, DaR>[],
  endDate: Date,
  maximumEndTimeMs: number | undefined,
  fixedBlockTimeMs: number | undefined,
): Effect.Effect<
  CommitBuildResult,
  | SDKStateQueue.StateQueueError
  | SDK.DataCoercionError
  | SDK.HeaderTransitionCommitmentsError
  | SDK.HashingError
  | SDK.LucidError
  | SDK.LinkedListError
  | TxSignError
  | TxSubmitError
  | DaE,
  Lucid | NodeConfig | SqlClient.SqlClient | IntentJournal | DaR
> =>
  Effect.gen(function* () {
    const first = candidates[0];
    if (
      first === undefined ||
      candidates.length > SDK.MAX_COMMIT_BLOCKS ||
      (candidates.length > 1 &&
        (fixedBlockTimeMs === undefined ||
          endDate.getTime() !== fixedBlockTimeMs))
    )
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message: `An append requires 1 to ${SDK.MAX_COMMIT_BLOCKS.toString()} blocks and a common fixed clock for continuations`,
          cause: candidates.length,
        }),
      );
    const {
      utxosRoot,
      txsRoot,
      depositsRoot,
      withdrawalsRoot,
      transitionCommitments,
      totalFees,
    } = first;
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
      yield* verifyCommitTailUnchangedLocal(
        {
          stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
          stateQueuePolicyId: contracts.stateQueue.policyId,
        },
        latestBlock,
      );
      witnessContext = witnessResult;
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
      const { header: firstHeader } =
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
            totalFees,
          },
        );

      const { blocks: prepared, daVerifierExtraRefInputs } =
        yield* prepareCommitBlocks(
          lucid.api,
          firstHeader,
          candidates,
          blockEndTimeMs,
          blockTimeMs,
          anchoredNowMs,
        );
      yield* Effect.logInfo("🔹 Building block commitment transaction...");

      const { built, count, limit } =
        yield* SDKStateQueue.buildFittingCommitBlockHeaderTxProgram({
          lucid: lucid.api,
          contracts,
          latestBlock,
          blocks: prepared,
          validFrom: txValidFromMs,
          validTo: txValidToMs,
          witness: { ...witnessContext, daVerifierExtraRefInputs },
        }).pipe(
          Effect.tapError(() =>
            Effect.sync(() => invalidateStateQueueWitnessCache(lucid.api)),
          ),
        );

      const {
        tx: txBuilder,
        signers,
        txSize,
        newHeaderHashes,
        newNodeDatumCbors,
      } = built;
      const blocks = prepared.slice(0, count);

      const newHeaderHash = newHeaderHashes[newHeaderHashes.length - 1]!;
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

      // The mint redeemer commits contiguous child outputs. Read the first
      // position from the completed body, after wallet balancing.
      const outputs = txBuilder.toTransaction().body().outputs();
      const firstUnit =
        contracts.stateQueue.policyId +
        SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
        newHeaderHashes[0]!;
      let firstOutputIndex = 0;
      while (
        firstOutputIndex < outputs.len() &&
        coreToTxOutput(outputs.get(firstOutputIndex)).assets[firstUnit] !== 1n
      )
        firstOutputIndex++;
      if (firstOutputIndex === outputs.len())
        return yield* Effect.fail(
          new SDKStateQueue.StateQueueError({
            message: "Completed commitment is missing the first child output",
            cause: firstUnit,
          }),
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
      const signAndSubmitProgram = coSignCommitExtraSigners({
        txBuilder,
        extraRequiredSigners: signers,
        operatorKeyHash: witnessContext.operatorKeyHash,
        network: nodeConfig.NETWORK,
        celestiaAuthoritySeedPhrase:
          nodeConfig.MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE,
      })
        .pipe(
          Effect.zipRight(
            handleSignSubmitNoConfirmation(
              lucid.api,
              txBuilder,
              journaledIntent(
                "commit",
                `commit:tail=${latestBlock.utxo.txHash}#${latestBlock.utxo.outputIndex.toString()}`,
                plan,
                Buffer.from(newHeaderHash, "hex"),
              ),
              submitRecoveryOptions,
            ),
          ),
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
        blocks: blocks.map(({ header }, index) => ({
          headerHash: newHeaderHashes[index]!,
          headerCbor: SDK.encodeHeaderCbor(header),
          outputIndex: firstOutputIndex + index,
          nodeDatumCbor: newNodeDatumCbors[index]!,
        })),
        blockEndTimeMs,
        blockTimeMs,
        txValidFromMs,
        txValidToMs,
        signAndSubmitProgram,
        txSize,
        ...(limit === "ledger" ? { commitBlockFit: count } : {}),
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
