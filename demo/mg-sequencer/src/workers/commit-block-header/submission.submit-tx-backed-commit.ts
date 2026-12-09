import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import * as SDK from "@al-ft/midgard-sdk/core";
import { fromHex } from "@lucid-evolution/lucid";
import { Effect, Option } from "effect";

import {
  PendingBlockFinalizationsDB,
  ProcessedMempoolDB,
} from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import { Columns as TxColumns } from "../../database/utils/tx.js";
import { emptyRootHexProgram } from "../../mpf/store.empty-root-hex-program.js";
import { Database } from "../../services/database.js";
import { configuredCommitAnchorClock } from "../../services/history-commit-window.js";
import type { NodeConfig } from "../../services/index.js";
import type {
  CommitSubmitRefusal,
  WorkerOutput,
} from "../utils/commit-block-header.js";
import { selectCommitRoots } from "../utils/commit-block-planner.plan-scheduler-aware-commit-selection.js";
import {
  failedSubmissionProgram,
  skippedSubmissionProgram,
} from "../utils/commit-submission.js";
import { buildUnsignedCommitTx } from "./build-unsigned-tx.js";
import {
  attributeDaFrameRefusal,
  type CommitDaFrameRefusedNormalTxError,
} from "./commit-da-oversize-eviction.js";
import {
  resolveDepositsRoot,
  resolveForcedTransactionsRoot,
  resolveWithdrawalsRoot,
} from "./event-roots.js";
import {
  assertLiveTailCommitBase,
  assertPendingJournalCompleteness,
  buildPendingJournalMetadata,
  resolveLiveTailCommitBase,
  resolvePendingJournalLedgerState,
  revalidateStateQueueLease,
} from "./pending-journal.js";
import {
  commitDaPayloadSections,
  makePrepareDaCommitProof,
} from "./submission.assert-pre-submit-da-payload-size.js";
import { commitSubmitFailureOutput } from "./submission.classify-submit-failure.js";
import {
  assertCommitUserEventSourceCompleteness,
  journalUtxoEntries,
} from "./submission.commit-event-sources.js";
import {
  awaitNextCommitWindow,
  submitWithDurableIntent,
} from "./submission.submit-with-durable-intent.js";
import type {
  SubmitDepositOnlyCommitInput,
  SubmitTxBackedCommitInput,
} from "./submission.tx-backed-input.js";
import { makeEventCommitments } from "./transition-commitments.js";

export type { SubmitDepositOnlyCommitInput };

type BlockCommitCoreInput = SubmitTxBackedCommitInput & {
  readonly mode: "tx_backed" | "user_event_only";
};

/**
 * Shared submission pipeline for both tx-backed and user-event-only commits.
 */
const submitBlockCommit = ({
  mode,
  contracts,
  deploymentIdentity,
  hubOraclePolicyId,
  latestBlock,
  endTime,
  blockTimeMs,
  includedDepositEntries,
  includedDepositEventIds,
  includedForcedTransactionEntries,
  includedForcedTransactionEventIds,
  includedWithdrawalEntries,
  includedWithdrawalEventIds,
  utxoRoot,
  txRoot,
  transitionTraceRoot,
  eventToStepRoot,
  validationTracesRoot,
  transitionTraceMembers,
  eventToStepMembers,
  validationTraceMembers,
  transitionStepCount,
  validationTraceCount,
  totalFees,
  ledgerDelta,
  selectedBaseUtxosRoot,
  processedMempoolTxs,
  transactionRootValues,
  mempoolTxHashes,
  mempoolTxSourceTable,
  workerInput,
  commitAnchor,
  sizeOfProcessedTxs,
  blockEndTimeCapMs,
  afterDaFrameAccepted,
  nativeMpfReplay,
}: BlockCommitCoreInput) =>
  Effect.gen(function* () {
    const emptyRoot = yield* emptyRootHexProgram;
    const [optDepositsRoot, optForcedTransactionsRoot, optWithdrawalsRoot] =
      yield* Effect.all(
        [
          resolveDepositsRoot(includedDepositEntries),
          resolveForcedTransactionsRoot(includedForcedTransactionEntries),
          resolveWithdrawalsRoot(includedWithdrawalEntries),
        ],
        { concurrency: "unbounded" },
      );
    const isTxBacked = mode === "tx_backed";
    if (
      !isTxBacked &&
      Option.isNone(optDepositsRoot) &&
      Option.isNone(optForcedTransactionsRoot) &&
      Option.isNone(optWithdrawalsRoot)
    ) {
      yield* Effect.logInfo("🔹 Nothing to commit.");
      return { type: "NothingToCommitOutput" } as WorkerOutput;
    }

    const depositsRoot = Option.isSome(optDepositsRoot)
      ? optDepositsRoot.value
      : SDK.EMPTY_MERKLE_TREE_ROOT;
    const withdrawalsRoot = Option.isSome(optWithdrawalsRoot)
      ? optWithdrawalsRoot.value
      : SDK.EMPTY_MERKLE_TREE_ROOT;
    const forcedTransactionsRoot = Option.isSome(optForcedTransactionsRoot)
      ? optForcedTransactionsRoot.value
      : SDK.EMPTY_MERKLE_TREE_ROOT;
    const currentBlockMempoolTxsCount = processedMempoolTxs.length;
    if (isTxBacked && currentBlockMempoolTxsCount <= 0) {
      return yield* Effect.fail(
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message:
            "Refusing to submit a tx-backed commit with an empty pending tx journal",
          cause: `tx_root=${txRoot},deposits=${includedDepositEventIds.length},withdrawals=${includedWithdrawalEventIds.length}`,
        }),
      );
    }

    const roots = isTxBacked
      ? { utxoRoot, txRoot }
      : selectCommitRoots({
          hasTxRequests: false,
          computedUtxoRoot: utxoRoot,
          computedTxRoot: txRoot,
          emptyRoot,
        });
    yield* assertPendingJournalCompleteness({
      txRoot: roots.txRoot,
      emptyTxRoot: emptyRoot,
      txMemberCount: currentBlockMempoolTxsCount,
      depositsRoot,
      depositMemberCount: includedDepositEventIds.length,
      forcedTransactionsRoot,
      forcedTransactionMemberCount: includedForcedTransactionEventIds.length,
      withdrawalsRoot,
      withdrawalMemberCount: includedWithdrawalEventIds.length,
      transitionTraceRoot,
      transitionTraceMemberCount: transitionTraceMembers.length,
      eventToStepRoot,
      eventToStepMemberCount: eventToStepMembers.length,
      validationTracesRoot,
      validationTraceMemberCount: validationTraceMembers.length,
      expectedValidationTraceCount: validationTraceCount,
    });
    const transitionCommitments = yield* makeEventCommitments(
      {
        withdrawalsRoot,
        forcedTransactionsRoot,
        transactionsRoot: roots.txRoot,
        depositsRoot,
        transitionTraceRoot,
        eventToStepRoot,
      },
      {
        withdrawalCount: BigInt(includedWithdrawalEventIds.length),
        forcedTransactionCount: BigInt(
          includedForcedTransactionEventIds.length,
        ),
        l2TransactionCount: BigInt(currentBlockMempoolTxsCount),
        depositCount: BigInt(includedDepositEventIds.length),
        transitionStepCount: BigInt(transitionStepCount),
      },
    );
    const submittedAwaitingConfirmationOutput = (
      submittedTxHash: string,
      txSize: number,
      blockEndTimeMs: number,
      submittedHeaderHash: string,
    ) =>
      Effect.succeed({
        type: "SubmittedAwaitingConfirmationOutput",
        submittedTxHash,
        txSize,
        mempoolTxsCount:
          (isTxBacked ? currentBlockMempoolTxsCount : 0) +
          workerInput.data.mempoolTxsCountSoFar,
        sizeOfBlocksTxs:
          (isTxBacked ? sizeOfProcessedTxs : 0) +
          workerInput.data.sizeOfProcessedTxsSoFar,
        blockEndTimeMs,
        submittedHeaderHash,
        submittedUtxosRoot: roots.utxoRoot,
      } satisfies WorkerOutput);

    const preservePayload = (
      submitRefusal: CommitSubmitRefusal,
    ): Effect.Effect<WorkerOutput, never, Database> => {
      if (!isTxBacked) {
        return Effect.succeed({
          type: "SkippedSubmissionOutput",
          mempoolTxsCount: 0,
          sizeOfProcessedTxs: 0,
          submitRefusal,
        } satisfies WorkerOutput);
      }
      const selectedPayloadAlreadyDeferred =
        mempoolTxSourceTable === ProcessedMempoolDB.tableName;
      const newlyDeferredTxsCount = selectedPayloadAlreadyDeferred
        ? 0
        : currentBlockMempoolTxsCount;
      const newlyDeferredTxsSize = selectedPayloadAlreadyDeferred
        ? 0
        : sizeOfProcessedTxs;
      return Effect.gen(function* () {
        if (selectedPayloadAlreadyDeferred) {
          yield* Effect.logWarning(
            "🔹 Commit submission was refused while the selected tx payload was already in ProcessedMempoolDB; preserving durable retry rows without another transfer.",
          );
          return yield* failedSubmissionProgram(
            newlyDeferredTxsCount,
            newlyDeferredTxsSize,
            submitRefusal,
          );
        }
        const transferResult = yield* Effect.either(
          skippedSubmissionProgram(processedMempoolTxs, [...mempoolTxHashes]),
        );
        if (transferResult._tag === "Left") {
          const error = `Commit submission was refused and deferred transfer failed: submit=${submitRefusal.detail}; transfer=${formatUnknownError(
            transferResult.left,
          )}`;
          yield* Effect.logError(`🔹 ${error}`);
          return { type: "FailureOutput", error } satisfies WorkerOutput;
        }
        return yield* failedSubmissionProgram(
          newlyDeferredTxsCount,
          newlyDeferredTxsSize,
          submitRefusal,
        );
      });
    };

    yield* Effect.logInfo(`🔹 Deposits root is: ${depositsRoot}`);
    yield* Effect.logInfo(
      `🔹 Forced transactions root is: ${forcedTransactionsRoot}`,
    );
    yield* Effect.logInfo(`🔹 Withdrawals root is: ${withdrawalsRoot}`);

    const daContent = {
      includedDepositEntries,
      includedForcedTransactionEntries,
      includedWithdrawalEntries,
      processedMempoolTxs,
      ...(transactionRootValues === undefined ? {} : { transactionRootValues }),
      transitionTraceMembers,
      eventToStepMembers,
      validationTraceMembers,
    };
    const expectedCounts = {
      withdrawalCount: transitionCommitments.withdrawalCount,
      forcedTransactionCount: transitionCommitments.forcedTransactionCount,
      l2TransactionCount: transitionCommitments.l2TransactionCount,
      depositCount: transitionCommitments.depositCount,
      totalEventCount: transitionCommitments.totalEventCount,
      transitionStepCount: transitionCommitments.transitionStepCount,
      validationTraceCount: BigInt(validationTraceCount),
    };

    return yield* revalidateStateQueueLease(workerInput).pipe(
      Effect.zipRight(
        PendingBlockFinalizationsDB.assertNoUnreconciledSignedSubmission,
      ),
      Effect.andThen(resolveLiveTailCommitBase(contracts, latestBlock)),
      Effect.flatMap((commitBaseTail) =>
        Effect.gen(function* () {
          const sections = yield* commitDaPayloadSections(daContent);
          return yield* buildUnsignedCommitTx(
            contracts,
            commitBaseTail,
            roots.utxoRoot,
            roots.txRoot,
            depositsRoot,
            withdrawalsRoot,
            transitionCommitments,
            endTime,
            blockEndTimeCapMs,
            blockTimeMs,
            makePrepareDaCommitProof<
              CommitDaFrameRefusedNormalTxError,
              NodeConfig,
              never
            >({
              contracts,
              deploymentIdentity,
              hubOraclePolicyId,
              sections,
              counts: expectedCounts,
              ...(isTxBacked ? { processedMempoolTxs } : {}),
              includedDepositEntries,
              includedForcedTransactionEntries,
              includedWithdrawalEntries,
              ...(afterDaFrameAccepted === undefined
                ? {}
                : { afterDaFrameAccepted }),
              ...(isTxBacked
                ? {
                    onDaFrameRefusal: (error) =>
                      attributeDaFrameRefusal(error, {
                        processedMempoolTxs,
                        includedDepositEntries,
                        includedForcedTransactionEntries,
                        includedWithdrawalEntries,
                        ...(deploymentIdentity === undefined
                          ? {}
                          : { deploymentIdentity }),
                      }),
                  }
                : {}),
            }),
            totalFees,
          );
        }).pipe(
          Effect.flatMap((buildResult) => {
            if ("dueWork" in buildResult) {
              return Effect.succeed({
                type: "RegisteredDueWorkOutput",
                dueWork: buildResult.dueWork,
              } satisfies WorkerOutput);
            }
            const {
              preparedTxHash,
              newHeaderHash,
              newHeaderCbor,
              daPayloadCbor,
              blockEndTimeMs,
              blockTimeMs,
              signAndSubmitProgram,
              txSize,
            } = buildResult;
            return Effect.gen(function* () {
              const headerHashBuffer = Buffer.from(fromHex(newHeaderHash));
              const metadata = yield* buildPendingJournalMetadata({
                latestBlock: commitBaseTail,
                workerInput,
                blockEndTimeMs,
                expectedRoots: {
                  utxosRoot: roots.utxoRoot,
                  forcedTransactionsRoot,
                  transactionsRoot: roots.txRoot,
                  depositsRoot,
                  withdrawalsRoot,
                  transitionTraceRoot:
                    transitionCommitments.transitionTraceRoot,
                  eventToStepRoot: transitionCommitments.eventToStepRoot,
                  validationTracesRoot,
                },
                expectedCounts,
                hubOraclePolicyId,
              });
              const journalLedgerState =
                yield* resolvePendingJournalLedgerState({
                  recordedBaseUtxosRoot: metadata.baseRoots.utxosRoot,
                  selectedBaseUtxosRoot,
                  transitionDelta: ledgerDelta,
                });
              const beforeJournalInsert =
                assertCommitUserEventSourceCompleteness({
                  blockEndTimeMs,
                  commitAnchor,
                  ...(yield* configuredCommitAnchorClock),
                  includedDepositEntries,
                  includedForcedTransactionEntries,
                  includedWithdrawalEntries,
                });
              const prepared =
                yield* PendingBlockFinalizationsDB.preparePendingSubmission(
                  {
                    headerHash: headerHashBuffer,
                    preparedTxHash: Buffer.from(preparedTxHash, "hex"),
                    headerCbor: newHeaderCbor,
                    metadata,
                    blockEndTime: new Date(blockEndTimeMs),
                    blockTime: new Date(blockTimeMs),
                    depositEventIds: includedDepositEventIds,
                    depositEntries: includedDepositEntries,
                    forcedTransactionEventIds:
                      includedForcedTransactionEventIds,
                    forcedTransactionEntries: includedForcedTransactionEntries,
                    withdrawalEventIds: includedWithdrawalEventIds,
                    withdrawalEntries: includedWithdrawalEntries,
                    mempoolTxIds: isTxBacked
                      ? processedMempoolTxs.map(
                          (entry) => entry[TxColumns.TX_ID],
                        )
                      : [],
                    mempoolTxs: isTxBacked ? processedMempoolTxs : [],
                    mempoolTxSourceTable: isTxBacked
                      ? mempoolTxSourceTable
                      : "none",
                    transitionTraceMembers,
                    eventToStepMembers,
                    validationTraceMembers,
                    ...(daPayloadCbor === undefined ? {} : { daPayloadCbor }),
                    ledgerDelta: {
                      spent: journalLedgerState.ledgerDelta.spent,
                      produced: journalUtxoEntries(
                        journalLedgerState.ledgerDelta.produced,
                      ),
                    },
                    nativeMpfReplay,
                  },
                  { beforeJournalInsert },
                );
              if (prepared.kind === "held")
                return yield* awaitNextCommitWindow(prepared.heldHeaderHash);
              return yield* Effect.matchEffect(
                revalidateStateQueueLease(workerInput).pipe(
                  Effect.andThen(
                    assertLiveTailCommitBase(contracts, commitBaseTail),
                  ),
                  Effect.andThen(
                    submitWithDurableIntent(
                      headerHashBuffer,
                      signAndSubmitProgram,
                    ),
                  ),
                ),
                {
                  onFailure: (error) =>
                    commitSubmitFailureOutput({
                      error,
                      headerHash: headerHashBuffer,
                      preservePayload,
                    }),
                  onSuccess: (txHash) =>
                    submittedAwaitingConfirmationOutput(
                      txHash,
                      txSize,
                      blockEndTimeMs,
                      newHeaderHash,
                    ),
                },
              );
            });
          }),
        ),
      ),
    );
  });

export const submitTxBackedCommit = (input: SubmitTxBackedCommitInput) =>
  submitBlockCommit({ ...input, mode: "tx_backed" });

export const submitDepositOnlyCommit = (input: SubmitDepositOnlyCommitInput) =>
  submitBlockCommit({
    ...input,
    mode: "user_event_only",
    processedMempoolTxs: [],
    mempoolTxHashes: [],
    mempoolTxSourceTable: "none",
    sizeOfProcessedTxs: 0,
  });
