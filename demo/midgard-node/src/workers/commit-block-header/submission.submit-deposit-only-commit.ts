import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { fromHex } from "@lucid-evolution/lucid";
import { Effect, Option } from "effect";

import type { CommitAnchor } from "../../database/commit-anchor.js";
import {
  DepositsDB,
  ForcedTransactionsDB,
  PendingBlockFinalizationsDB,
  WithdrawalsDB,
} from "../../database/index.js";
import type { LedgerDelta } from "../../mpf/ledger-delta.js";
import { emptyRootHexProgram } from "../../mpf/store.empty-root-hex-program.js";
import type {
  RetainedEventToStepMember,
  RetainedTransitionTraceMember,
} from "../../mpf/trace-events.js";
import type { NativeMpfReplayBuild } from "../../mpf/transition-trace.apply-trace-ledger-ops-to-mpf.js";
import type { RetainedValidationTraceMember } from "../../mpf/validation-trace.js";
import { configuredCommitAnchorClock } from "../../services/history-commit-window.js";
import type { ContractDeploymentIdentityValue } from "../../services/index.js";
import type {
  WorkerInput,
  WorkerOutput,
} from "../utils/commit-block-header.js";
import { selectCommitRoots } from "../utils/commit-block-planner.plan-scheduler-aware-commit-selection.js";
import { buildUnsignedCommitTx } from "./build-unsigned-tx.js";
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
import { type CommitSubmissionHooks } from "./submission-hooks.js";
import { makeEventCommitments } from "./transition-commitments.js";

export const submitDepositOnlyCommit = ({
  contracts,
  consensusProfile,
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
  workerInput,
  commitAnchor,
  blockEndTimeCapMs,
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
  afterDaFrameAccepted,
  nativeMpfReplay,
}: CommitSubmissionHooks & {
  readonly contracts: SDK.MidgardValidators;
  readonly consensusProfile: ContractDeploymentIdentityValue["consensusProfile"];
  readonly hubOraclePolicyId: string;
  readonly latestBlock: SDKStateQueue.StateQueueUTxO;
  readonly endTime: Date;
  readonly blockTimeMs?: number;
  readonly includedDepositEntries: readonly DepositsDB.Entry[];
  readonly includedDepositEventIds: readonly Buffer[];
  readonly includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
  readonly includedForcedTransactionEventIds: readonly Buffer[];
  readonly includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
  readonly includedWithdrawalEventIds: readonly Buffer[];
  readonly workerInput: WorkerInput;
  /** The commit anchor the end time was planned under (`commitEventHorizon`). */
  readonly commitAnchor?: CommitAnchor;
  readonly blockEndTimeCapMs?: number;
  readonly utxoRoot: string;
  readonly txRoot: string;
  readonly transitionTraceRoot: string;
  readonly eventToStepRoot: string;
  readonly validationTracesRoot: string;
  readonly transitionTraceMembers: readonly RetainedTransitionTraceMember[];
  readonly eventToStepMembers: readonly RetainedEventToStepMember[];
  readonly validationTraceMembers: readonly RetainedValidationTraceMember[];
  readonly transitionStepCount: number;
  readonly validationTraceCount: number;
  readonly ledgerDelta: LedgerDelta;
  readonly selectedBaseUtxosRoot: string;
  readonly nativeMpfReplay: NativeMpfReplayBuild;
}) =>
  Effect.gen(function* () {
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
    if (
      Option.isNone(optDepositsRoot) &&
      Option.isNone(optForcedTransactionsRoot) &&
      Option.isNone(optWithdrawalsRoot)
    ) {
      yield* Effect.logInfo("🔹 Nothing to commit.");
      return {
        type: "NothingToCommitOutput",
      } as WorkerOutput;
    }

    const emptyRoot = yield* emptyRootHexProgram;
    const depositsRoot = Option.isSome(optDepositsRoot)
      ? optDepositsRoot.value
      : SDK.EMPTY_MERKLE_TREE_ROOT;
    const withdrawalsRoot = Option.isSome(optWithdrawalsRoot)
      ? optWithdrawalsRoot.value
      : SDK.EMPTY_MERKLE_TREE_ROOT;
    const forcedTransactionsRoot = Option.isSome(optForcedTransactionsRoot)
      ? optForcedTransactionsRoot.value
      : SDK.EMPTY_MERKLE_TREE_ROOT;
    yield* Effect.logInfo(`🔹 Deposits root is: ${depositsRoot}`);
    yield* Effect.logInfo(
      `🔹 Forced transactions root is: ${forcedTransactionsRoot}`,
    );
    yield* Effect.logInfo(`🔹 Withdrawals root is: ${withdrawalsRoot}`);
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
        mempoolTxsCount: workerInput.data.mempoolTxsCountSoFar,
        sizeOfBlocksTxs: workerInput.data.sizeOfProcessedTxsSoFar,
        blockEndTimeMs,
        submittedHeaderHash,
        submittedUtxosRoot: roots.utxoRoot,
      } satisfies WorkerOutput);
    const roots = selectCommitRoots({
      hasTxRequests: false,
      computedUtxoRoot: utxoRoot,
      computedTxRoot: txRoot,
      emptyRoot,
    });
    yield* assertPendingJournalCompleteness({
      txRoot: roots.txRoot,
      emptyTxRoot: emptyRoot,
      txMemberCount: 0,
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
        l2TransactionCount: 0n,
        depositCount: BigInt(includedDepositEventIds.length),
        transitionStepCount: BigInt(transitionStepCount),
      },
    );

    const submitCommitAttempt = () =>
      revalidateStateQueueLease(workerInput).pipe(
        Effect.zipRight(
          PendingBlockFinalizationsDB.assertNoUnreconciledSignedSubmission,
        ),
        Effect.andThen(
          resolveLiveTailCommitBase(contracts, latestBlock, consensusProfile),
        ),
        Effect.flatMap((commitBaseTail) =>
          buildUnsignedCommitTx(
            contracts,
            commitBaseTail,
            roots.utxoRoot,
            roots.txRoot,
            depositsRoot,
            withdrawalsRoot,
            transitionCommitments,
            consensusProfile,
            endTime,
            blockEndTimeCapMs,
            blockTimeMs,
          ).pipe(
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
                newHeader,
                newHeaderCbor,
                blockEndTimeMs,
                blockTimeMs,
                signAndSubmitProgram,
                txSize,
              } = buildResult;
              return Effect.gen(function* () {
                const headerHashBuffer = Buffer.from(fromHex(newHeaderHash));
                yield* assertPreSubmitDaPayloadSize({
                  headerHash: newHeaderHash,
                  header: newHeader,
                  includedDepositEntries,
                  includedForcedTransactionEntries,
                  includedWithdrawalEntries,
                  processedMempoolTxs: [],
                  transitionTraceMembers,
                  eventToStepMembers,
                  validationTraceMembers,
                });
                yield* afterDaFrameAccepted ?? Effect.void;
                yield* assertCommitInputsWithinBlockEndTime({
                  blockEndTimeMs,
                  includedDepositEntries,
                  includedForcedTransactionEntries,
                  includedWithdrawalEntries,
                });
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
                  expectedCounts: {
                    withdrawalCount: transitionCommitments.withdrawalCount,
                    forcedTransactionCount:
                      transitionCommitments.forcedTransactionCount,
                    l2TransactionCount:
                      transitionCommitments.l2TransactionCount,
                    depositCount: transitionCommitments.depositCount,
                    totalEventCount: transitionCommitments.totalEventCount,
                    transitionStepCount:
                      transitionCommitments.transitionStepCount,
                    validationTraceCount: BigInt(validationTraceCount),
                  },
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
                const daPayloadCbor = yield* commitDaPayloadCbor({
                  headerHash: newHeaderHash,
                  header: newHeader,
                  counts: metadata.expectedCounts,
                  includedDepositEntries,
                  includedForcedTransactionEntries,
                  includedWithdrawalEntries,
                  processedMempoolTxs: [],
                  transitionTraceMembers,
                  eventToStepMembers,
                  validationTraceMembers,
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
                      mempoolTxIds: [],
                      mempoolTxs: [],
                      mempoolTxSourceTable: "none",
                      transitionTraceMembers,
                      eventToStepMembers,
                      validationTraceMembers,
                      daPayloadCbor,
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
                        // A user-event-only commit holds no tx payload.
                        preservePayload: (submitRefusal) =>
                          Effect.succeed({
                            type: "SkippedSubmissionOutput",
                            mempoolTxsCount: 0,
                            sizeOfProcessedTxs: 0,
                            submitRefusal,
                          } satisfies WorkerOutput),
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
