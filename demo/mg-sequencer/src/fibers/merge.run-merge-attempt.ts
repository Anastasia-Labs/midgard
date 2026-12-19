import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Effect, Ref } from "effect";

import { DatabaseError } from "../database/utils/common.js";
import { Globals } from "../services/globals.globals.js";
import { Database, NodeConfig } from "../services/index.js";
import type { IntentJournal } from "../services/intent-journal.js";
import { Lucid } from "../services/lucid.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { mergeSubmitValidityEvidence } from "../transactions/state-queue/merge-readiness.js";
import {
  buildAndSubmitMergeTx,
  captureMergeLocalLedgerGate,
  fetchCanonicalMergeCandidateReadiness,
  slotFromUnixTime,
} from "../transactions/state-queue/merge-to-confirmed-state.js";
import {
  TxConfirmError,
  TxSignError,
  TxSubmitError,
} from "../transactions/utils.await-required-output-visibility.js";
import { TxExpiredError } from "../transactions/utils.tx-expiry.js";
import {
  logSemanticSkip,
  type MergeActionResult,
  mergeActionSemanticSkipResult,
  registeredMergeDueWorkSkip,
  type SubmittedMerge,
} from "./merge.registered-merge-due-work-skip.js";
import { emitQueueStateMetrics } from "./queue-metrics.js";

/**
 * Runs one merge attempt on the dedicated pre-bound `lucid.mergeApi` handle:
 * reads the oldest queued block, checks maturity / challenge / fraud / local
 * submit-ledger readiness, and builds, signs, submits, and confirms the merge
 * transaction. It never touches `lucid.api`, `L1_CONTROL_PLANE`, or
 * `StateQueueMutationLeasesDB`, so merges run concurrently with block
 * commitment.
 */
export const runMergeAttempt = (): Effect.Effect<
  MergeActionResult | SubmittedMerge,
  | SDK.CmlDeserializationError
  | SDK.DataCoercionError
  | SDK.HashingError
  | SDK.LinkedListError
  | SDK.LucidError
  | SDKStateQueue.StateQueueError
  | SDK.CmlUnexpectedError
  | SDK.CborSerializationError
  | DatabaseError
  | TxConfirmError
  | TxExpiredError
  | TxSubmitError
  | TxSignError,
  Lucid | MidgardContracts | Database | Globals | NodeConfig | IntentJournal
> =>
  Effect.gen(function* () {
    const startedAtMs = Date.now();
    const globals = yield* Globals;
    const lucid = yield* Lucid;
    const contracts = yield* MidgardContracts;
    const { stateQueue: stateQueueAuthValidator } = contracts;
    const fetchConfig: SDKStateQueue.StateQueueFetchConfig = {
      stateQueueAddress: stateQueueAuthValidator.spendingScriptAddress,
      stateQueuePolicyId: stateQueueAuthValidator.policyId,
    };

    const candidate = yield* fetchCanonicalMergeCandidateReadiness(
      lucid.mergeApi,
      fetchConfig,
      contracts,
    );
    if (candidate.status !== "candidate") {
      yield* Ref.set(globals.BLOCKS_IN_QUEUE, 0);
      yield* emitQueueStateMetrics;
      yield* Effect.logInfo(
        `🔸 Skipping merge because no queued block is present (${candidate.reason}).`,
      );
      return {
        status: "no_queued_block",
        reason: candidate.reason,
        queueLength: 0,
      } satisfies MergeActionResult;
    }
    if (candidate.readiness.status !== "ready") {
      yield* logSemanticSkip(candidate.readiness);
      return mergeActionSemanticSkipResult(candidate.readiness);
    }

    const validFromSlot = yield* slotFromUnixTime(
      lucid.mergeApi,
      candidate.readiness.validFromUnixTime,
    );
    const mergeDueWorkSkip = yield* registeredMergeDueWorkSkip(
      mergeSubmitValidityEvidence({
        headerHash: candidate.readiness.headerHash,
        validFromSlot,
        candidateIdentity: candidate.readiness.candidateIdentity,
      }),
    );
    if (mergeDueWorkSkip !== undefined) {
      return mergeDueWorkSkip;
    }

    const localLedgerGate = yield* captureMergeLocalLedgerGate({
      lucid: lucid.mergeApi,
      validFromUnixTime: candidate.readiness.validFromUnixTime,
      headerHash: candidate.readiness.headerHash,
      candidateIdentity: candidate.readiness.candidateIdentity,
      submitSlotSnapshot: lucid.submitSlotSnapshot,
    });
    if (localLedgerGate.status === "retry_later") {
      return {
        status: "skipped_oldest_block_local_ledger_not_ready",
        headerHash: candidate.readiness.headerHash,
        reason: localLedgerGate.reason,
        readyAfterUnixTime: candidate.readiness.readyAfterUnixTime,
        nowUnixTime: candidate.readiness.nowUnixTime,
      } satisfies MergeActionResult;
    }

    const mergeTxResult = yield* buildAndSubmitMergeTx(
      lucid.mergeApi,
      fetchConfig,
      contracts,
      {
        candidate,
        localLedgerGateReady: true,
        referenceScriptsAddress: lucid.referenceScriptsAddress,
        submitSlotSnapshot: lucid.submitSlotSnapshot,
      },
    );
    if (mergeTxResult.status !== "merged") {
      return {
        status: mergeTxResult.status,
        reason: mergeTxResult.reason,
        ...(mergeTxResult.headerHash === undefined
          ? {}
          : { headerHash: mergeTxResult.headerHash }),
        ...(mergeTxResult.queueLength === undefined
          ? {}
          : { queueLength: mergeTxResult.queueLength }),
        ...(mergeTxResult.readyAfterUnixTime === undefined
          ? {}
          : { readyAfterUnixTime: mergeTxResult.readyAfterUnixTime }),
        ...(mergeTxResult.nowUnixTime === undefined
          ? {}
          : { nowUnixTime: mergeTxResult.nowUnixTime }),
      } satisfies MergeActionResult;
    }
    return {
      status: "submitted",
      headerHash: mergeTxResult.headerHash,
      txHash: mergeTxResult.txHash,
      count: mergeTxResult.count,
      startedAtMs,
      trigger: "mature",
    } satisfies SubmittedMerge;
  });
