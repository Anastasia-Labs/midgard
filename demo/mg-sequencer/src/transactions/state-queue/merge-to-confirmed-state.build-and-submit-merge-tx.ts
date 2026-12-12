import * as SDK from "@al-ft/midgard-sdk";
import { LucidEvolution } from "@lucid-evolution/lucid";
import { Duration, Effect, Metric, Ref } from "effect";

import { DatabaseError } from "../../database/utils/common.js";
import { emitQueueStateMetrics } from "../../fibers/queue-metrics.js";
import { Globals } from "../../services/globals.globals.js";
import { Database, NodeConfig } from "../../services/index.js";
import {
  type IntentJournal,
  journaledIntent,
  openPlan,
} from "../../services/intent-journal.js";
import { readConfirmedMmrPeaks } from "../../services/landed-state-queue.js";
import {
  fetchReferenceScriptUtxosProgram,
  referenceScriptByName,
} from "../reference-scripts.js";
import {
  TxConfirmError,
  TxSignError,
  TxSubmitError,
} from "../utils.await-required-output-visibility.js";
import {
  awaitSubmittedTransactionConfirmation,
  fetchFirstBlockTxs,
  signSubmitTransaction,
} from "../utils.js";
import { TxExpiredError } from "../utils.tx-expiry.js";
import {
  captureMergeLocalLedgerGate,
  mergeSubmitRecoveryOptions,
  ownMergeInFlightSkip,
  registerMergeNoInlineSubmitDueWork,
} from "./merge-to-confirmed-state.capture-merge-local-ledger-gate.js";
import {
  feeCreditReferenceScripts,
  feeCreditReferenceScriptSpecs,
  feeCreditSpentUtxos,
  resolveMergeFeeCreditForHeader,
} from "./merge-to-confirmed-state.fee-credit.js";
import {
  type CanonicalMergeCandidateReadiness,
  failMergeWithCode,
  fetchCanonicalMergeCandidateReadiness,
  mergeSemanticSkipResult,
  type MergeTxResult,
  preflightDecodeBlockTxs,
} from "./merge-to-confirmed-state.fetch-canonical-merge-candidate-readiness.js";
import {
  diagnoseMissingBlockTxs,
  mergeDurationTimer,
  mergeFailureCounter,
  type MergeOptions,
} from "./merge-to-confirmed-state.merge-options.js";
import {
  readMergeWalletView,
  requireMergeWalletInputs,
} from "./merge-to-confirmed-state.merge-wallet.js";

export type BuildAndSubmitMergeOptions = MergeOptions & {
  /** Pre-fetched candidate from the merge fiber, avoiding a redundant L1 read. */
  readonly candidate?: Extract<
    CanonicalMergeCandidateReadiness,
    { readonly status: "candidate" }
  >;
  /** True when the caller already verified the local submit-ledger gate for `candidate`. */
  readonly localLedgerGateReady?: boolean;
};

/**
 * Build and submit the merge transaction.
 *
 * @returns An Effect that resolves to either a submitted merge transaction or a
 *          structured skip result explaining why no merge was attempted.
 */
export const buildAndSubmitMergeTx = (
  lucid: LucidEvolution,
  fetchConfig: SDK.StateQueueFetchConfig,
  contracts: SDK.MidgardValidators,
  options?: BuildAndSubmitMergeOptions,
): Effect.Effect<
  MergeTxResult,
  | SDK.CmlDeserializationError
  | SDK.DataCoercionError
  | SDK.HashingError
  | SDK.LinkedListError
  | SDK.LucidError
  | SDK.StateQueueError
  | DatabaseError
  | TxSubmitError
  | TxConfirmError
  | TxExpiredError
  | TxSignError,
  Database | Globals | NodeConfig | IntentJournal
> =>
  Effect.gen(function* () {
    const mergeStartedAt = Date.now();
    const globals = yield* Globals;
    // The plan opens before the merge's first L1 read.
    const plan = yield* openPlan;
    yield* Effect.logInfo("🔸 Merging of oldest block started.");

    const candidate: CanonicalMergeCandidateReadiness =
      options?.candidate !== undefined
        ? options.candidate
        : yield* Effect.zipRight(
            Effect.logInfo(
              "🔸 Fetching confirmed state and the first block in queue from L1...",
            ),
            fetchCanonicalMergeCandidateReadiness(
              lucid,
              fetchConfig,
              contracts,
            ),
          );
    if (candidate.status === "candidate") {
      const {
        confirmedUTxO,
        firstBlockUTxO,
        readiness: oldestBlockReadiness,
      } = candidate;
      yield* Effect.logInfo(
        `🔸 First block found: ${firstBlockUTxO.utxo.txHash}#${firstBlockUTxO.utxo.outputIndex}`,
      );
      if (oldestBlockReadiness.status !== "ready") {
        if (oldestBlockReadiness.status === "skipped_oldest_block_challenged") {
          yield* Effect.logInfo(
            `🔸 Skipping merge because oldest block has an active DA availability challenge (${oldestBlockReadiness.reason}).`,
          );
        } else if (
          oldestBlockReadiness.status === "skipped_oldest_block_proven_fraud"
        ) {
          yield* Effect.logInfo(
            `🔸 Skipping merge because completed fraud requires state correction (${oldestBlockReadiness.reason}).`,
          );
        } else if (
          oldestBlockReadiness.status === "skipped_oldest_block_event_orphaned"
        ) {
          yield* Effect.logInfo(
            `🔸 Skipping merge because the oldest block's event left the chain; it waits for a landed correction or a rollback that removes it (${oldestBlockReadiness.reason}).`,
          );
        } else {
          yield* Effect.logInfo(
            `🔸 Oldest block is not mature enough for merge yet (${oldestBlockReadiness.reason}).`,
          );
        }
        return mergeSemanticSkipResult(oldestBlockReadiness);
      }
      const mergeMaturity = {
        validFromUnixTime: oldestBlockReadiness.validFromUnixTime,
        readyAfterUnixTime: oldestBlockReadiness.readyAfterUnixTime,
      };
      const recomputedHeaderHash = oldestBlockReadiness.headerHash;
      const headerHash = Buffer.from(recomputedHeaderHash, "hex");
      // Fetch transactions from the first block's retained DA payload
      yield* Effect.logInfo(
        "🔸 Looking up its transactions from the retained DA blobs...",
      );
      const { txs: firstBlockTxs, txHashes: firstBlockTxHashes } =
        yield* fetchFirstBlockTxs(headerHash).pipe(
          Effect.withSpan("fetchFirstBlockTxs"),
        );
      const missingBlockTxsDiagnosis = diagnoseMissingBlockTxs(
        firstBlockTxHashes.length,
        firstBlockTxs.length,
      );
      if (missingBlockTxsDiagnosis !== undefined) {
        return yield* failMergeWithCode(
          "E_MERGE_MISSING_BLOCK_TXS",
          "Failed to merge block into confirmed state",
          {
            headerHash: headerHash.toString("hex"),
            ...missingBlockTxsDiagnosis,
          },
        );
      }
      if (firstBlockTxHashes.length === 0) {
        yield* Effect.logInfo(
          `🔸 No native block tx payloads indexed for header=${headerHash.toString("hex")}; treating merge replay as a no-op for immutable txs.`,
        );
      }
      const preflightDecodedBlockTxsResult = yield* Effect.either(
        preflightDecodeBlockTxs(firstBlockTxs),
      );
      if (preflightDecodedBlockTxsResult._tag === "Left") {
        return yield* failMergeWithCode(
          "E_MERGE_BLOCK_TX_DECODE_FAILED",
          "Failed preflight decode of block transactions before merge submission",
          {
            headerHash: headerHash.toString("hex"),
            failingTx: preflightDecodedBlockTxsResult.left,
            txCount: firstBlockTxs.length,
          },
        );
      }
      const preflightDecodedBlockTxs = preflightDecodedBlockTxsResult.right;
      yield* Effect.logInfo(
        `🔸 Preflight decoded ${preflightDecodedBlockTxs.length} block tx(s) successfully (header=${headerHash.toString("hex")}).`,
      );
      yield* Effect.logInfo("🔸 Building merge transaction...");

      if (options?.localLedgerGateReady !== true) {
        const localLedgerGate = yield* captureMergeLocalLedgerGate({
          lucid,
          validFromUnixTime: mergeMaturity.validFromUnixTime,
          headerHash: recomputedHeaderHash,
          candidateIdentity: oldestBlockReadiness.candidateIdentity,
          submitSlotSnapshot: options?.submitSlotSnapshot,
        });
        if (localLedgerGate.status === "retry_later") {
          return {
            status: "skipped_oldest_block_local_ledger_not_ready",
            headerHash: recomputedHeaderHash,
            reason: localLedgerGate.reason,
            readyAfterUnixTime: mergeMaturity.readyAfterUnixTime,
            nowUnixTime: oldestBlockReadiness.nowUnixTime,
          } satisfies MergeTxResult;
        }
      }

      yield* Effect.logInfo(
        `🔸 Merge policy: state_queue=${fetchConfig.stateQueuePolicyId}`,
      );

      const { data: confirmedState } =
        yield* SDK.getConfirmedStateFromStateQueueDatum(confirmedUTxO.datum);
      const firstHeader = candidate.blockHeader;
      let mmrAppendWitness: SDK.MmrAppendWitness | undefined;
      if (
        SDK.headerNeedsMmrEntry(
          firstHeader.withdrawalsRoot,
          firstHeader.forcedTransactionsRoot,
        )
      ) {
        const mmrPeakState =
          confirmedState.eventBlocksCount === 0n
            ? SDK.EMPTY_MMR_PEAK_STATE
            : yield* readConfirmedMmrPeaks();
        const { witness, currentRoot: localMmrRoot } =
          SDK.buildMmrAppendWitnessFromPeaks(mmrPeakState);
        if (
          mmrPeakState.eventBlocksCount !== confirmedState.eventBlocksCount ||
          localMmrRoot !== confirmedState.mmrRoot.toLowerCase()
        ) {
          return yield* Effect.fail(
            new SDK.StateQueueError({
              message:
                "Local confirmed MMR peak state does not match on-chain ConfirmedState",
              cause: {
                expectedCount: confirmedState.eventBlocksCount.toString(),
                localCount: mmrPeakState.eventBlocksCount.toString(),
                expectedRoot: confirmedState.mmrRoot,
                localRoot: localMmrRoot,
              },
            }),
          );
        }
        mmrAppendWitness = witness;
      }

      const [correctionLockRefInput, feeCredit] = yield* Effect.all(
        [
          SDK.fetchCorrectionLockUTxOProgram(lucid, {
            correctionLockAddress:
              contracts.correctionLock.spendingScriptAddress,
            hubOraclePolicyId: contracts.hubOracle.policyId,
          }).pipe(
            Effect.mapError(
              (cause) =>
                new SDK.StateQueueError({
                  message:
                    "Failed to fetch authenticated correction-lock witness for merge transaction",
                  cause,
                }),
            ),
          ),
          resolveMergeFeeCreditForHeader(lucid, contracts, firstHeader),
        ],
        { concurrency: "unbounded" },
      );

      const resolvedReferenceScripts =
        options?.referenceScriptsAddress === undefined
          ? []
          : yield* fetchReferenceScriptUtxosProgram(
              lucid,
              options.referenceScriptsAddress,
              [
                {
                  name: "state-queue spending",
                  script: contracts.stateQueue.spendingScript,
                },
                {
                  name: "state-queue minting",
                  script: contracts.stateQueue.mintingScript,
                },
                {
                  name: "state-queue merge withdrawal",
                  script: contracts.stateQueue.yields.merge.withdrawalScript,
                },
                ...feeCreditReferenceScriptSpecs(contracts, feeCredit),
              ],
              contracts.referenceScriptAuth,
            );
      const referenceScripts: SDK.StateQueueMergeReferenceScripts | undefined =
        options?.referenceScriptsAddress === undefined
          ? undefined
          : {
              stateQueueSpending: referenceScriptByName(
                resolvedReferenceScripts,
                "state-queue spending",
              ),
              stateQueueMinting: referenceScriptByName(
                resolvedReferenceScripts,
                "state-queue minting",
              ),
              ...feeCreditReferenceScripts(resolvedReferenceScripts, feeCredit),
            };
      const stateQueueMergeYieldRefInput = referenceScriptByName(
        resolvedReferenceScripts,
        "state-queue merge withdrawal",
      );

      const operatorWalletView = yield* readMergeWalletView(lucid);
      const inFlight = ownMergeInFlightSkip(
        operatorWalletView.held,
        candidate,
        feeCreditSpentUtxos(feeCredit),
      );
      if (inFlight !== undefined) return yield* inFlight;
      const presetWalletInputs = yield* requireMergeWalletInputs(
        operatorWalletView.utxos,
      );
      yield* Effect.logInfo(
        `🔸 Using ${presetWalletInputs.length.toString()} operator wallet view input(s) for merge tx (source=${operatorWalletView.source}, held=${operatorWalletView.held.size.toString()}).`,
      );

      const builtMerge = yield* SDK.buildMergeToConfirmedStateTxProgram({
        lucid,
        fetchConfig,
        contracts,
        confirmedUTxO,
        firstBlockUTxO,
        validFrom: mergeMaturity.validFromUnixTime,
        producerSigns: candidate.isBlockProducer,
        ...(mmrAppendWitness === undefined ? {} : { mmrAppendWitness }),
        ...(feeCredit === undefined ? {} : { feeCredit }),
        presetWalletInputs,
        correctionLockRefInput,
        stateQueueMergeYieldRefInput,
        referenceScripts,
      }).pipe(Effect.tapError(() => Metric.increment(mergeFailureCounter)));
      const txBuilder = builtMerge.tx;

      // Submit the transaction
      /**
       * Normalizes transaction-submission failures during confirmed-state merging.
       */
      const onSubmitFailure = (err: TxSubmitError) =>
        Effect.gen(function* () {
          yield* Effect.logError(`Submit tx error: ${err.message}`);
          return yield* Effect.fail(
            new TxSubmitError({
              message: "failed to submit the merge tx",
              cause: err,
              txHash: txBuilder.toHash(),
            }),
          );
        });
      /**
       * Normalizes transaction-confirmation failures during confirmed-state merging.
       */
      const onConfirmFailure = (err: TxConfirmError) =>
        Effect.gen(function* () {
          yield* Effect.logError(`Confirm tx error: ${err.message}`);
          return yield* Effect.fail(
            new TxConfirmError({
              message: "failed to confirm the merge tx",
              cause: err,
              txHash: txBuilder.toHash(),
            }),
          );
        });
      const txHash = txBuilder.toHash();
      const submitRecoveryOptions = yield* mergeSubmitRecoveryOptions({
        lucid,
        stateQueue: contracts.stateQueue,
        headerHash: recomputedHeaderHash,
        validFromUnixTime: mergeMaturity.validFromUnixTime,
        candidateIdentity: oldestBlockReadiness.candidateIdentity,
        submitSlotSnapshot: options?.submitSlotSnapshot,
      });
      // Only signing and submission; the merge writes no local ledger.
      // Landed-block processing folds the block once the follower's landed
      // queue shows the merge.
      const submitOutcome = yield* signSubmitTransaction(
        lucid,
        txBuilder,
        journaledIntent(
          "merge",
          `merge:head=${headerHash.toString("hex")}`,
          plan,
          headerHash,
        ),
        submitRecoveryOptions,
      ).pipe(
        Effect.map(
          (submission) => ({ status: "submitted", submission }) as const,
        ),
        Effect.catchTag("NoInlineSubmitDefer", (defer) =>
          Effect.succeed({ status: "deferred", defer } as const),
        ),
        Effect.catchTag("TxSubmitError", onSubmitFailure),
        Effect.tapErrorTag("TxSignError", (e) =>
          Effect.logError(`TxSignError: ${e.message}`),
        ),
        Effect.withSpan("handleSignSubmit-merge-tx"),
      );
      if (
        submitOutcome.status === "submitted" &&
        submitOutcome.submission.lostRace === true
      )
        return {
          status: "skipped_merge_candidate_changed",
          headerHash: recomputedHeaderHash,
          reason: `another transaction merged the block before ${txHash}`,
        } satisfies MergeTxResult;
      if (submitOutcome.status === "deferred") {
        const dueWork = yield* registerMergeNoInlineSubmitDueWork(
          submitOutcome.defer,
          lucid,
          options?.submitSlotSnapshot,
        );
        yield* Effect.logInfo(
          `🔸 Skipping merge after no-inline submit defer (kind=${dueWork.kind},key=${dueWork.key},callerLabel=${dueWork.callerLabel},deferKind=${submitOutcome.defer.kind},current_slot=${dueWork.observedSlot.toString()},due_slot=${dueWork.dueSlot.toString()},wait_ms=${dueWork.waitMs.toString()},slot_source=${dueWork.slotSource},dependency_key=${dueWork.dependencyKey},invalidation_key=${dueWork.invalidationKey},headerHash=${recomputedHeaderHash}).`,
        );
        return {
          status: "skipped_oldest_block_local_ledger_not_ready",
          headerHash: recomputedHeaderHash,
          reason: `no_inline_submit_defer,kind=${submitOutcome.defer.kind},current_slot=${submitOutcome.defer.currentSlot.toString()},target_slot=${submitOutcome.defer.targetSlot.toString()},due_slot=${submitOutcome.defer.dueSlot.toString()},wait_ms=${submitOutcome.defer.waitMs.toString()},slot_source=${submitOutcome.defer.slotSource}`,
          readyAfterUnixTime: mergeMaturity.readyAfterUnixTime,
          nowUnixTime: oldestBlockReadiness.nowUnixTime,
        } satisfies MergeTxResult;
      }
      yield* awaitSubmittedTransactionConfirmation(
        lucid,
        submitOutcome.submission,
        submitRecoveryOptions,
      ).pipe(
        Effect.catchTag("TxConfirmError", onConfirmFailure),
        Effect.withSpan("await-merge-tx-confirmation"),
      );
      yield* Effect.logInfo("🔸 ☑️  Merge transaction confirmed on L1.");
      return {
        status: "merged",
        headerHash: headerHash.toString("hex"),
        txHash,
      } satisfies MergeTxResult;
    } else {
      yield* Ref.set(globals.BLOCKS_IN_QUEUE, 0);
      yield* emitQueueStateMetrics;
      yield* Effect.logInfo("🔸 No blocks found in queue.");
      yield* mergeDurationTimer(
        Effect.succeed(Duration.millis(Date.now() - mergeStartedAt)),
      );
      return {
        status: "no_queued_block",
        reason: "no_first_block_utxo",
        queueLength: 0,
      } satisfies MergeTxResult;
    }
  });
