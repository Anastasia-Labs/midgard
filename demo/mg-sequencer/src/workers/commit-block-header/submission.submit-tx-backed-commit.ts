import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect, Option } from "effect";

import {
  PendingBlockFinalizationsDB,
  ProcessedMempoolDB,
} from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import { emptyRootHexProgram } from "../../mpf/store.empty-root-hex-program.js";
import { Database } from "../../services/database.js";
import { configuredCommitAnchorClock } from "../../services/history-commit-window.js";
import type { NodeConfig } from "../../services/index.js";
import type {
  CommitSubmitRefusal,
  WorkerOutput,
} from "../utils/commit-block-header.js";
import { selectCommitRoots } from "../utils/commit-block-planner.plan-scheduler-aware-commit-selection.js";
import { commitDaEntries } from "../utils/commit-da-entries.js";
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
import { makePrepareDaCommitProof } from "./submission.assert-pre-submit-da-payload-size.js";
import { commitSubmitFailureOutput } from "./submission.classify-submit-failure.js";
import { assertCommitUserEventSourceCompleteness } from "./submission.commit-event-sources.js";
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

const prepareBlock = (block: BlockCommitCoreInput, first: boolean) =>
  Effect.gen(function* () {
    const {
      seal,
      measuredDa,
      mode,
      contracts,
      deploymentIdentity,
      hubOraclePolicyId,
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
      transitionTraceMembers,
      eventToStepMembers,
      transitionStepCount,
      totalFees,
      processedMempoolTxs,
      afterDaFrameAccepted,
    } = block;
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
    )
      return undefined;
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
    const daContent = {
      includedDepositEntries,
      includedForcedTransactionEntries,
      includedWithdrawalEntries,
      processedMempoolTxs,
      transitionTraceMembers,
      eventToStepMembers,
    };
    const expectedCounts = {
      withdrawalCount: transitionCommitments.withdrawalCount,
      forcedTransactionCount: transitionCommitments.forcedTransactionCount,
      l2TransactionCount: transitionCommitments.l2TransactionCount,
      depositCount: transitionCommitments.depositCount,
      totalEventCount: transitionCommitments.totalEventCount,
      transitionStepCount: transitionCommitments.transitionStepCount,
    };

    const content = measuredDa?.entries ?? (yield* commitDaEntries(daContent));
    const baseRoots = {
      utxosRoot: roots.utxoRoot,
      forcedTransactionsRoot,
      transactionsRoot: roots.txRoot,
      depositsRoot,
      withdrawalsRoot,
    };
    return {
      block,
      baseRoots,
      expectedCounts,
      expectedRoots: {
        ...baseRoots,
        transitionTraceRoot: transitionCommitments.transitionTraceRoot,
        eventToStepRoot: transitionCommitments.eventToStepRoot,
      },
      candidate: {
        utxosRoot: roots.utxoRoot,
        txsRoot: roots.txRoot,
        depositsRoot,
        withdrawalsRoot,
        transitionCommitments,
        totalFees,
        prepareDaCommitProof: makePrepareDaCommitProof<
          CommitDaFrameRefusedNormalTxError,
          NodeConfig,
          never
        >({
          contracts,
          deploymentIdentity,
          hubOraclePolicyId,
          content,
          measuredBytes: measuredDa?.bytes,
          seal,
          ...(isTxBacked ? { processedMempoolTxs } : {}),
          includedDepositEntries,
          includedForcedTransactionEntries,
          includedWithdrawalEntries,
          ...(!first || afterDaFrameAccepted === undefined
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
      },
    };
  });

/** The first block alone covers the event window. All members share one
 * mutation lease, one L1 transaction and one durable submission intent. */
const submitBlockCommit = (input: BlockCommitCoreInput) =>
  Effect.gen(function* () {
    const {
      mode,
      contracts,
      hubOraclePolicyId,
      latestBlock,
      endTime,
      workerInput,
      includedDepositEntries,
      includedForcedTransactionEntries,
      includedWithdrawalEntries,
      mempoolTxSourceTable,
      commitAnchor,
      blockEndTimeCapMs,
    } = input;
    const isTxBacked = mode === "tx_backed";
    const candidates = [
      input,
      ...(input.continuations ?? []).map(
        (child): BlockCommitCoreInput => ({
          ...input,
          ...child,
          seal: child.seal,
          measuredDa: child.measuredDa,
          includedDepositEntries: [],
          includedDepositEventIds: [],
          includedForcedTransactionEntries: [],
          includedForcedTransactionEventIds: [],
          includedWithdrawalEntries: [],
          includedWithdrawalEventIds: [],
        }),
      ),
    ];
    const proposed = (yield* Effect.forEach(candidates, (child, index) =>
      prepareBlock(child, index === 0),
    )).filter((child) => child !== undefined);
    if (proposed.length === 0)
      return { type: "NothingToCommitOutput" } satisfies WorkerOutput;
    yield* revalidateStateQueueLease(workerInput);
    yield* PendingBlockFinalizationsDB.assertNoUnreconciledSignedSubmission;
    const commitBaseTail = yield* resolveLiveTailCommitBase(
      contracts,
      latestBlock,
    );
    const built = yield* buildUnsignedCommitTx(
      contracts,
      commitBaseTail,
      proposed.map((child) => child.candidate),
      endTime,
      blockEndTimeCapMs,
      input.blockTimeMs,
    );
    if ("dueWork" in built)
      return {
        type: "RegisteredDueWorkOutput",
        dueWork: built.dueWork,
      } satisfies WorkerOutput;
    const { blockEndTimeMs, blockTimeMs, txSize, signAndSubmitProgram } = built;
    // A smaller L1 prefix leaves the remaining mempool rows untouched.
    const assembled = proposed.slice(0, built.blocks.length);
    const children = assembled.map(({ block }) => block);
    const preparedTxHash = Buffer.from(built.preparedTxHash, "hex");
    const base = yield* buildPendingJournalMetadata({
      latestBlock: commitBaseTail,
      workerInput,
      blockEndTimeMs,
      hubOraclePolicyId,
      expectedRoots: assembled[0]!.expectedRoots,
      expectedCounts: assembled[0]!.expectedCounts,
    });
    const journals = yield* Effect.forEach(
      assembled,
      ({ block, expectedRoots, expectedCounts }, index) =>
        Effect.gen(function* () {
          const { headerHash, headerCbor } = built.blocks[index]!;
          // The per-child base is its actual predecessor output from the same L1 body.
          const parent = built.blocks[index - 1];
          const metadata =
            parent === undefined
              ? base
              : {
                  ...base,
                  expectedRoots,
                  expectedCounts,
                  baseTailHeaderHash: Buffer.from(parent.headerHash, "hex"),
                  baseTailDatumCbor: parent.nodeDatumCbor,
                  baseTailOutRef: `${built.preparedTxHash}#${parent.outputIndex.toString()}`,
                  baseRoots: assembled[index - 1]!.baseRoots,
                  blockStartTime: new Date(blockTimeMs),
                };
          const { ledgerDelta } = yield* resolvePendingJournalLedgerState({
            recordedBaseUtxosRoot: metadata.baseRoots.utxosRoot,
            selectedBaseUtxosRoot: block.selectedBaseUtxosRoot,
            transitionDelta: block.ledgerDelta,
          });
          return {
            headerHash: Buffer.from(headerHash, "hex"),
            preparedTxHash,
            headerCbor,
            metadata,
            blockEndTime: new Date(blockEndTimeMs),
            blockTime: new Date(blockTimeMs),
            depositEventIds: block.includedDepositEventIds,
            depositEntries: block.includedDepositEntries,
            forcedTransactionEventIds: block.includedForcedTransactionEventIds,
            forcedTransactionEntries: block.includedForcedTransactionEntries,
            withdrawalEventIds: block.includedWithdrawalEventIds,
            withdrawalEntries: block.includedWithdrawalEntries,
            mempoolTxs: block.processedMempoolTxs,
            ledgerDelta,
            nativeMpfReplay: block.nativeMpfReplay,
          } satisfies PendingBlockFinalizationsDB.PrepareInput;
        }),
    );
    const prepared =
      yield* PendingBlockFinalizationsDB.preparePendingSubmission(
        journals[0]!,
        {
          continuations: journals.slice(1),
          beforeJournalInsert: assertCommitUserEventSourceCompleteness({
            blockEndTimeMs,
            commitAnchor,
            ...(yield* configuredCommitAnchorClock),
            includedDepositEntries,
            includedForcedTransactionEntries,
            includedWithdrawalEntries,
          }),
        },
      );
    if (prepared.kind === "held")
      return yield* awaitNextCommitWindow(prepared.heldHeaderHash);
    const currentBlockMempoolTxsCount = children.reduce(
      (n, child) => n + child.processedMempoolTxs.length,
      0,
    );
    const sizeOfProcessedTxs = children.reduce(
      (n, child) => n + child.sizeOfProcessedTxs,
      0,
    );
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
          skippedSubmissionProgram(
            children.flatMap((c) => c.processedMempoolTxs),
            children.flatMap((c) => c.mempoolTxHashes),
          ),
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

    return yield* Effect.matchEffect(
      revalidateStateQueueLease(workerInput).pipe(
        Effect.andThen(assertLiveTailCommitBase(contracts, commitBaseTail)),
        Effect.andThen(
          submitWithDurableIntent(
            journals.map((child) => child.headerHash),
            signAndSubmitProgram,
          ),
        ),
      ),
      {
        onFailure: (error) =>
          commitSubmitFailureOutput({
            error,
            headerHash: journals[0]!.headerHash,
            preservePayload,
          }),
        onSuccess: (submittedTxHash) =>
          Effect.succeed({
            type: "SubmittedAwaitingConfirmationOutput",
            submittedTxHash,
            txSize,
            mempoolTxsCount:
              currentBlockMempoolTxsCount +
              workerInput.data.mempoolTxsCountSoFar,
            sizeOfBlocksTxs:
              sizeOfProcessedTxs + workerInput.data.sizeOfProcessedTxsSoFar,
            blockEndTimeMs,
            ...(input.nativeMpfHandle === undefined
              ? {}
              : {
                  nativeMpfPromotion: {
                    handle: input.nativeMpfHandle,
                    blockCount: built.blocks.length,
                  },
                }),
            submittedHeaderHash: built.blocks.at(-1)!.headerHash,
            submittedUtxosRoot: assembled.at(-1)!.expectedRoots.utxosRoot,
          } satisfies WorkerOutput),
      },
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
