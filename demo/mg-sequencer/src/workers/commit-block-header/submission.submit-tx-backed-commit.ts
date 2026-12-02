import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import * as SDK from "@al-ft/midgard-sdk/core";
import { fromHex } from "@lucid-evolution/lucid";
import { Effect, Option } from "effect";

import { resolveSequencerDaPublisher } from "../../da/da-backend.js";
import {
  PendingBlockFinalizationsDB,
  ProcessedMempoolDB,
} from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import { Columns as TxColumns } from "../../database/utils/tx.js";
import { emptyRootHexProgram } from "../../mpf/store.empty-root-hex-program.js";
import { Database } from "../../services/database.js";
import { configuredCommitAnchorClock } from "../../services/history-commit-window.js";
import { Lucid } from "../../services/lucid.js";
import type {
  CommitSubmitRefusal,
  WorkerOutput,
} from "../utils/commit-block-header.js";
import {
  failedSubmissionProgram,
  skippedSubmissionProgram,
} from "../utils/commit-submission.js";
import { buildUnsignedCommitTx } from "./build-unsigned-tx.js";
import { attributeDaFrameRefusal } from "./commit-da-oversize-eviction.js";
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
  assertCommitInputsWithinBlockEndTime,
  assertPreSubmitDaPayloadSize,
  commitDaPayloadCbor,
  commitDaPayloadSections,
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
import type { SubmitTxBackedCommitInput } from "./submission.tx-backed-input.js";
import { makeEventCommitments } from "./transition-commitments.js";

export const submitTxBackedCommit = ({
  contracts,
  consensusProfile,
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
}: SubmitTxBackedCommitInput) =>
  Effect.gen(function* () {
    const emptyRoot = yield* emptyRootHexProgram;
    const [optDepositsRoot, optForcedTransactionsRoot, optWithdrawalsRoot] =
      yield* Effect.all(
        [
          resolveDepositsRoot(includedDepositEntries),
          resolveForcedTransactionsRoot(
            includedForcedTransactionEntries,
            consensusProfile,
          ),
          resolveWithdrawalsRoot(includedWithdrawalEntries),
        ],
        { concurrency: "unbounded" },
      );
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
    if (currentBlockMempoolTxsCount <= 0) {
      return yield* Effect.fail(
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message:
            "Refusing to submit a tx-backed commit with an empty pending tx journal",
          cause: `tx_root=${txRoot},deposits=${includedDepositEventIds.length},withdrawals=${includedWithdrawalEventIds.length}`,
        }),
      );
    }
    yield* assertPendingJournalCompleteness({
      txRoot,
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
        transactionsRoot: txRoot,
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
          currentBlockMempoolTxsCount + workerInput.data.mempoolTxsCountSoFar,
        sizeOfBlocksTxs:
          sizeOfProcessedTxs + workerInput.data.sizeOfProcessedTxsSoFar,
        blockEndTimeMs,
        submittedHeaderHash,
        submittedUtxosRoot: utxoRoot,
      } satisfies WorkerOutput);
    const selectedPayloadAlreadyDeferred =
      mempoolTxSourceTable === ProcessedMempoolDB.tableName;
    const newlyDeferredTxsCount = selectedPayloadAlreadyDeferred
      ? 0
      : currentBlockMempoolTxsCount;
    const newlyDeferredTxsSize = selectedPayloadAlreadyDeferred
      ? 0
      : sizeOfProcessedTxs;
    const preserveTxPayloadForRetry = (
      submitRefusal: CommitSubmitRefusal,
    ): Effect.Effect<WorkerOutput, never, Database> =>
      Effect.gen(function* () {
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
          skippedSubmissionProgram(processedMempoolTxs, mempoolTxHashes),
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
      transactionRootValues,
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

    const submitCommitAttempt = () =>
      revalidateStateQueueLease(workerInput).pipe(
        Effect.zipRight(
          PendingBlockFinalizationsDB.assertNoUnreconciledSignedSubmission,
        ),
        Effect.andThen(
          resolveLiveTailCommitBase(contracts, latestBlock, consensusProfile),
        ),
        Effect.flatMap((commitBaseTail) =>
          Effect.gen(function* () {
            const sections = yield* commitDaPayloadSections(daContent);
            const lucid = yield* Lucid;
            return yield* buildUnsignedCommitTx(
              contracts,
              commitBaseTail,
              utxoRoot,
              txRoot,
              depositsRoot,
              withdrawalsRoot,
              transitionCommitments,
              consensusProfile,
              endTime,
              blockEndTimeCapMs,
              blockTimeMs,
              ({ headerHash, header, blockEndTimeMs }) =>
                Effect.gen(function* () {
                  yield* assertPreSubmitDaPayloadSize({
                    headerHash,
                    header,
                    sections,
                  }).pipe(
                    Effect.catchTag("DatabaseError", (error) =>
                      attributeDaFrameRefusal(error, {
                        processedMempoolTxs,
                        includedDepositEntries,
                        includedForcedTransactionEntries,
                        includedWithdrawalEntries,
                      }),
                    ),
                  );
                  yield* afterDaFrameAccepted ?? Effect.void;
                  yield* assertCommitInputsWithinBlockEndTime({
                    blockEndTimeMs,
                    processedMempoolTxs,
                    includedDepositEntries,
                    includedForcedTransactionEntries,
                    includedWithdrawalEntries,
                  });
                  const daPayloadCbor = yield* commitDaPayloadCbor({
                    headerHash,
                    header,
                    counts: expectedCounts,
                    sections,
                  });
                  const daPublisher = yield* Effect.tryPromise({
                    try: () =>
                      resolveSequencerDaPublisher({
                        contracts,
                        deploymentIdentity,
                        hubOraclePolicyId,
                        lucid: lucid.api,
                      }),
                    catch: (cause) =>
                      new DatabaseError({
                        table: PendingBlockFinalizationsDB.tableName,
                        message: "Failed to resolve DA publisher before commit",
                        cause,
                      }),
                  });
                  const daCommitProof = yield* Effect.tryPromise({
                    try: () =>
                      daPublisher.publish({
                        headerHash,
                        payloadEnvelopeCbor: daPayloadCbor,
                      }),
                    catch: (cause) =>
                      new DatabaseError({
                        table: PendingBlockFinalizationsDB.tableName,
                        message:
                          "Failed to publish DA payload before L1 commit",
                        cause,
                      }),
                  });
                  return { daCommitProof, daPayloadCbor };
                }),
            );
          }).pipe(
            Effect.flatMap((buildResult) => {
              if ("dueWork" in buildResult) {
                const output: WorkerOutput = {
                  type: "RegisteredDueWorkOutput",
                  dueWork: buildResult.dueWork,
                };
                return Effect.succeed(output);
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
                    utxosRoot: utxoRoot,
                    forcedTransactionsRoot,
                    transactionsRoot: txRoot,
                    depositsRoot,
                    withdrawalsRoot,
                    transitionTraceRoot:
                      transitionCommitments.transitionTraceRoot,
                    eventToStepRoot: transitionCommitments.eventToStepRoot,
                    validationTracesRoot,
                  },
                  expectedCounts,
                  consensusProfile,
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
                      forcedTransactionEntries:
                        includedForcedTransactionEntries,
                      withdrawalEventIds: includedWithdrawalEventIds,
                      withdrawalEntries: includedWithdrawalEntries,
                      mempoolTxIds: processedMempoolTxs.map(
                        (entry) => entry[TxColumns.TX_ID],
                      ),
                      mempoolTxs: processedMempoolTxs,
                      mempoolTxSourceTable,
                      transitionTraceMembers,
                      eventToStepMembers,
                      validationTraceMembers,
                      daPayloadCbor: daPayloadCbor!,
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
                        preservePayload: preserveTxPayloadForRetry,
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

    return yield* submitCommitAttempt();
  });
