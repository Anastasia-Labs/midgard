import type { DaEntry } from "@al-ft/midgard-core/da-blob";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { SqlClient } from "@effect/sql";
import { type LucidEvolution } from "@lucid-evolution/lucid";
import { Effect, Option, Schedule } from "effect";

import { needsCommitteeSealPort } from "../da/da-backend.js";
import { makeDaThreadHost } from "../da/da-thread.host.js";
import { daSealClient } from "../da/da-thread.seal-client.js";
import { NodeConfig } from "../services/config.make-config.js";
import type { IntentJournal } from "../services/intent-journal.js";
import { findLandedStateQueueHeaderOutRef } from "../services/landed-state-queue.js";
import { Lucid } from "../services/lucid.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import {
  awaitExactTransactionConfirmation,
  type TxSignError,
  type TxSubmitError,
} from "../transactions/utils.await-required-output-visibility.js";
import {
  EXPLICIT_COMMIT_BLOCK_VISIBILITY_DELAY,
  EXPLICIT_COMMIT_BLOCK_VISIBILITY_RETRIES,
  EXPLICIT_COMMIT_CONFIRMATION_POLL_INTERVAL_MS,
  EXPLICIT_COMMIT_CONFIRMATION_TIMEOUT_MS,
} from "./commit-block-header.pending-user-event-counts-up-to.js";
import { buildUnsignedCommitTx } from "./commit-block-header/build-unsigned-tx.js";
import { fetchLatestCommittedBlockLocal } from "./commit-block-header/state-queue.js";
import { publishCommitDaPayload } from "./commit-block-header/submission.assert-pre-submit-da-payload-size.js";
import { makeEventCommitments } from "./commit-block-header/transition-commitments.js";
import type { CommitPlanningNotice } from "./commit-planning-notice.js";
import {
  type CommitBuildAlarmNotice,
  type IntentRefusalHoldsNotice,
  type MempoolLedgerRevertedNotice,
  type RegisteredDueWorkOutput,
  WorkerOutput,
} from "./utils/commit-block-header.js";
import { type CommitDaFrameNotice } from "./utils/commit-block-planner.commit-da-frame-notice.js";
import { type EarliestCommitSchedulerPlan } from "./utils/commit-block-planner.js";
import { resolveExplicitCommitCandidateEndTimeMs } from "./utils/commit-end-time.js";

export const shouldPreserveCommitMpfRoots = (output: WorkerOutput): boolean => {
  switch (output.type) {
    case "SubmittedAwaitingConfirmationOutput":
    case "SuccessfulSubmissionOutput":
    case "SkippedSubmissionOutput":
      return true;
    case "FailureOutput":
    case "AwaitingCommitBaseOutput":
    case "AwaitingNextCommitWindowOutput":
    case "RegisteredDueWorkOutput":
    case "NothingToCommitOutput":
      return false;
  }
};

export const workerPreIngestionDueWorkOutputFromPlan = (
  plan: EarliestCommitSchedulerPlan,
): RegisteredDueWorkOutput | undefined =>
  plan.status === "register_due_work"
    ? {
        type: "RegisteredDueWorkOutput",
        dueWork: plan.dueWork,
      }
    : undefined;

export const shouldShortCircuitIdleCommitAttempt = ({
  candidateTxCount,
  processedPendingTxCount,
  pendingUserEventCount,
}: {
  readonly candidateTxCount: number;
  readonly processedPendingTxCount: number;
  readonly pendingUserEventCount: number;
}): boolean =>
  candidateTxCount === 0 &&
  processedPendingTxCount === 0 &&
  pendingUserEventCount === 0;

export type ExplicitBlockHeaderCommitParams = {
  readonly daEntries: readonly DaEntry[];
  readonly utxosRoot: string;
  readonly transactionsRoot: string;
  readonly depositsRoot: string;
  readonly withdrawalsRoot: string;
  // A committed block carries at least one event, so a caller names one: a
  // non-empty transactions, deposits or withdrawals root with its matching
  // count (> 0) and, because total_event_count > 0, non-empty transition
  // roots. The committee checks those roots against the supplied entries.
  readonly l2TransactionCount?: bigint;
  readonly depositCount?: bigint;
  readonly withdrawalCount?: bigint;
  readonly transitionTraceRoot?: string;
  readonly eventToStepRoot?: string;
  readonly endTimeMs?: number;
  readonly awaitConfirmation?: boolean;
};

export type ExplicitBlockHeaderCommitOutput = {
  readonly submittedTxHash: string;
  readonly headerHash: string;
  readonly blockOutRef: string | null;
  readonly txSize: number;
  readonly blockEndTimeMs: number;
  readonly roots: {
    readonly utxosRoot: string;
    readonly transactionsRoot: string;
    readonly depositsRoot: string;
    readonly withdrawalsRoot: string;
  };
};

const waitForTxConfirmation = (
  lucid: LucidEvolution,
  txHash: string,
): Effect.Effect<void, SDK.LucidError> =>
  Effect.tryPromise({
    try: () =>
      awaitExactTransactionConfirmation(lucid, txHash, {
        timeout: EXPLICIT_COMMIT_CONFIRMATION_TIMEOUT_MS,
        checkInterval: EXPLICIT_COMMIT_CONFIRMATION_POLL_INTERVAL_MS,
      }).then(() => undefined),
    catch: (cause) =>
      new SDK.LucidError({
        message: "Failed to confirm explicit block-header commit transaction",
        cause,
      }),
  });

/** The committed block's outref, once the landed queue holds it. */
const fetchCommittedBlockOutRef = ({
  headerHash,
}: {
  readonly headerHash: string;
}): Effect.Effect<string, SDKStateQueue.StateQueueError, SqlClient.SqlClient> =>
  findLandedStateQueueHeaderOutRef(headerHash, "the explicit commit").pipe(
    Effect.flatMap((outRef) =>
      outRef === null
        ? Effect.fail(
            new SDKStateQueue.StateQueueError({
              message: "The committed block is not in the landed state queue",
              cause: `header_hash=${headerHash}`,
            }),
          )
        : Effect.succeed(outRef),
    ),
    Effect.retry(
      Schedule.intersect(
        Schedule.fixed(EXPLICIT_COMMIT_BLOCK_VISIBILITY_DELAY),
        Schedule.recurs(EXPLICIT_COMMIT_BLOCK_VISIBILITY_RETRIES),
      ),
    ),
  );

/**
 * Explicit operator command helper for live fault-proof drills. The supplied
 * roots are committed through the same real state_queue, scheduler, and active
 * operator transaction builder used by the production block worker, but no
 * local database finalization is attempted.
 */
export const commitExplicitBlockHeaderProgram = (
  params: ExplicitBlockHeaderCommitParams,
): Effect.Effect<
  ExplicitBlockHeaderCommitOutput,
  | SDKStateQueue.StateQueueError
  | SDK.DataCoercionError
  | SDK.HeaderTransitionCommitmentsError
  | SDK.LucidError
  | SDK.LinkedListError
  | SDK.HashingError
  | TxSignError
  | TxSubmitError,
  Lucid | MidgardContracts | NodeConfig | SqlClient.SqlClient | IntentJournal
> =>
  Effect.gen(function* () {
    const lucidService = yield* Lucid;
    const contracts = yield* MidgardContracts;
    const deploymentIdentity = Option.getOrUndefined(
      yield* Effect.serviceOption(ContractDeploymentIdentity),
    );
    const lucid = lucidService.api;
    const fetchConfig: SDKStateQueue.StateQueueFetchConfig = {
      stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
      stateQueuePolicyId: contracts.stateQueue.policyId,
    };

    const latestBlock = yield* fetchLatestCommittedBlockLocal(fetchConfig);
    const endTime = new Date(
      resolveExplicitCommitCandidateEndTimeMs(params.endTimeMs),
    );
    const transitionCommitments = yield* makeEventCommitments(
      {
        withdrawalsRoot: params.withdrawalsRoot,
        forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        transactionsRoot: params.transactionsRoot,
        depositsRoot: params.depositsRoot,
        transitionTraceRoot:
          params.transitionTraceRoot ?? SDK.EMPTY_MERKLE_TREE_ROOT,
        eventToStepRoot: params.eventToStepRoot ?? SDK.EMPTY_MERKLE_TREE_ROOT,
      },
      {
        withdrawalCount: params.withdrawalCount ?? 0n,
        forcedTransactionCount: 0n,
        l2TransactionCount: params.l2TransactionCount ?? 0n,
        depositCount: params.depositCount ?? 0n,
      },
    );
    const host = needsCommitteeSealPort(deploymentIdentity)
      ? makeDaThreadHost()
      : undefined;
    const explicitBuildResult = yield* buildUnsignedCommitTx(
      contracts,
      latestBlock,
      [
        {
          utxosRoot: params.utxosRoot,
          txsRoot: params.transactionsRoot,
          depositsRoot: params.depositsRoot,
          withdrawalsRoot: params.withdrawalsRoot,
          transitionCommitments,
          totalFees: 0n,
          prepareDaCommitProof: ({ headerHash, header, blockTimeMs }) =>
            Effect.gen(function* () {
              const port = host?.sealPort();
              return yield* publishCommitDaPayload({
                contracts,
                deploymentIdentity,
                hubOraclePolicyId: contracts.hubOracle.policyId,
                headerHash,
                header,
                blockTimeMs,
                content: { transactions: [], entries: params.daEntries },
                seal: port === undefined ? undefined : daSealClient(port),
              }).pipe(Effect.ensuring(Effect.sync(() => port?.close())));
            }).pipe(
              Effect.mapError(
                (cause) =>
                  new SDKStateQueue.StateQueueError({
                    message:
                      "Failed to publish DA payload for explicit block commit",
                    cause,
                  }),
              ),
            ),
        },
      ],
      endTime,
      undefined,
      undefined,
    ).pipe(
      Effect.ensuring(
        host === undefined ? Effect.void : Effect.promise(() => host.stop()),
      ),
    );
    if ("dueWork" in explicitBuildResult) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Explicit block commit discovered scheduler due work instead of a ready transaction",
          cause: `kind=${explicitBuildResult.dueWork.kind},due_slot=${explicitBuildResult.dueWork.dueSlot.toString()},wait_ms=${explicitBuildResult.dueWork.waitMs.toString()}`,
        }),
      );
    }
    const { blocks, blockEndTimeMs, signAndSubmitProgram, txSize } =
      explicitBuildResult;
    const newHeaderHash = blocks[0]!.headerHash;

    const submittedTxHash = yield* signAndSubmitProgram;
    const shouldAwait = params.awaitConfirmation ?? true;
    if (shouldAwait) {
      yield* waitForTxConfirmation(lucid, submittedTxHash);
    }
    const blockOutRef = shouldAwait
      ? yield* fetchCommittedBlockOutRef({
          headerHash: newHeaderHash,
        })
      : null;

    return {
      submittedTxHash,
      headerHash: newHeaderHash,
      blockOutRef,
      txSize,
      blockEndTimeMs,
      roots: {
        utxosRoot: params.utxosRoot,
        transactionsRoot: params.transactionsRoot,
        depositsRoot: params.depositsRoot,
        withdrawalsRoot: params.withdrawalsRoot,
      },
    };
  });

/** Posts a message to the parent ahead of the worker's output. */
export type NotifyCommitWorkerParent = (
  message:
    | MempoolLedgerRevertedNotice
    | CommitDaFrameNotice
    | CommitPlanningNotice
    | IntentRefusalHoldsNotice
    | CommitBuildAlarmNotice,
) => Effect.Effect<void>;
