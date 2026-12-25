import { retentionDeadlineForBlock } from "@al-ft/midgard-core";
import { isReplayLocalFault } from "@al-ft/midgard-fault-proofs/block-replay";
import { isRetainedDaPayloadUnavailableError } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import {
  isValidationTraceReplayHeldError,
  type VALIDATION_TRACE_REPLAY_HELD,
  type VALIDATION_TRACE_REPLAY_STUCK,
} from "@al-ft/midgard-fault-proofs/validation-trace-dispute/replay-hold";
import {
  validationTraceCaseOpenAtRisk,
  validationTraceCaseOpenWindowEndMs,
} from "@al-ft/midgard-fault-proofs/validation-trace-dispute/stage-unbuilt";
import {
  FraudProofL1RefusedError,
  isFraudProofL1WaitError,
} from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import { isWatcherRetainedDaTransportUnavailable } from "@al-ft/midgard-replica/da";
import { isWatcherL1TransientFailure } from "@al-ft/midgard-replica/l1";
import type {
  WatcherAuthenticatedStateQueueObservation,
  WatcherReleasedHeaderProof,
  WatcherStateQueueHeaderObservation,
} from "@al-ft/midgard-replica/state-queue";
import { StateQueueNode } from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import { WATCHER_PACKAGE_NAME } from "../runtime/package-name.js";
import {
  awaitsRetainedDaPayload,
  verificationRecorder,
} from "./fault-decision-bridge.classification-record.js";
import type { BridgeDependencies } from "./fault-decision-bridge.selected-target.js";
import type { WatcherDecisionSupersedeHoldReason } from "./fault-proof-progress-authority.js";
import {
  replayLocalFaultHolds,
  type WatcherReplayLocalFaultHold,
} from "./replay-local-fault-bound.js";

/** A header held on a local replay fault whose backoff has not passed: it
 * is deferred without a classification. */
class WatcherReplayLocalFaultWaiting extends Error {
  constructor(readonly hold: WatcherReplayLocalFaultHold) {
    super(`${hold.reason}: ${hold.detail}`);
  }
}

/**
 * What the bridge does with one header it could not classify:
 * - `defer`: keep the classified prefix and retry this header and the rest of
 *   the queue on a later wake. Nothing is journaled.
 * - `skip`: record the header unverified and go on with the next one.
 * - `fail`: record the header `failed`; like a deferral it keeps the
 *   classified prefix and retries this header and the rest of the queue on
 *   a later wake, and the pass then fails with the error.
 */
type WatcherClassificationMiss = "defer" | "skip" | "fail";

/** Operator warning, once per header and kind, never once per attempt. */
export type WatcherClassificationWarning = Readonly<
  | {
      event: "classification_deferred";
      headerHash: string;
      cause:
        | "l1_source_refused"
        | "l1_source_unavailable"
        | "retained_da_transport_unavailable"
        | "retained_da_payload_unavailable"
        | "replay_local_fault"
        | typeof VALIDATION_TRACE_REPLAY_HELD
        | typeof VALIDATION_TRACE_REPLAY_STUCK;
    }
  | {
      event: "unverified_past_horizon";
      headerHash: string;
      /** The header whose public DA payload was not served. */
      missingPayloadHeaderHash: string;
      challengeableUntilMs: string;
    }
  | {
      /** A header matured before this watcher decided on it: no fraud proof
       * against it can land any more (`fault-decision-bridge.matured-headers`). */
      event: "unverified_matured";
      headerHash: string;
      /** `block_time + block_maturity_ms`, at or before the follower's tip. */
      maturedAtMs: string;
    }
  | {
      event: "fault_decision_supersede_held";
      headerHash: string;
      cause: WatcherDecisionSupersedeHoldReason;
    }
  | {
      event: "correction_lock_unreproduced";
      headerHash: string;
      fraudProofAssetName: string;
    }
  | {
      event: "correction_lock_finishing_removal";
      headerHash: string;
      fraudProofAssetName: string;
      fraudProofOutRef: string;
    }
  | {
      event: "correction_lock_finishing_removal_failed";
      headerHash: string;
      fraudProofAssetName: string;
      message: string;
    }
>;

/**
 * The header's challengeability horizon, from its node's block_time. The DA
 * store may retain a payload past this horizon (a deployment can promise a
 * longer history window), so the store's prune reason cannot say whether the
 * header is still challengeable: only the horizon itself does. The watcher
 * skips an unavailable payload only once `nowMs` is strictly past it.
 */
const challengeability = (
  header: WatcherStateQueueHeaderObservation,
  nowMs: bigint,
) => {
  const { challengeableUntilMs } = retentionDeadlineForBlock({
    blockTimeMs: Number(
      Data.from(header.stateQueueNodeCborHex, StateQueueNode).block_time,
    ),
  });
  return {
    past: nowMs > BigInt(challengeableUntilMs),
    challengeableUntilMs,
  };
};

/** The end of `header`'s case open window; `undefined` when its node
 * cannot be read. */
const caseOpenWindowEndMs = (
  header: WatcherStateQueueHeaderObservation,
): number | undefined => {
  try {
    return validationTraceCaseOpenWindowEndMs(
      Data.from(header.stateQueueNodeCborHex, StateQueueNode).block_time,
    );
  } catch {
    return undefined;
  }
};

/**
 * The classification failures `handle` defers or settles on their own terms,
 * rather than failing the header: a replay held on a local fault, an L1
 * source or this watcher's DA node that did not answer, a refused L1 read, a
 * local replay fault, a held script re-execution, and a retained-DA payload
 * that was not served.
 * Every other failure fails the header. A fault detector failing with one of
 * these fails its decision pass rather than being withheld
 * (fault-detector-isolation.ts).
 */
export const isClassificationMissHandled = (error: unknown): boolean =>
  error instanceof WatcherReplayLocalFaultWaiting ||
  isWatcherL1TransientFailure(error) ||
  isFraudProofL1WaitError(error) ||
  isReplayLocalFault(error) ||
  isValidationTraceReplayHeldError(error) ||
  isWatcherRetainedDaTransportUnavailable(error) ||
  isRetainedDaPayloadUnavailableError(error);

const MAXIMUM_WARNED_HEADERS = 4_096;

/**
 * Readiness reason prefix: a header, and every one after it, is not checked
 * because the follower refuses a read its classification needs
 * (`<prefix>:<refusal>`).
 */
export const WATCHER_CLASSIFICATION_L1_REFUSED = "classification_l1_refused";

type MissInput = Readonly<{
  error: unknown;
  observation: WatcherAuthenticatedStateQueueObservation;
  index: number;
  merged: ReadonlyMap<string, WatcherReleasedHeaderProof>;
  verification: ReturnType<typeof verificationRecorder>;
  subjectDigest: string | null;
}>;

export const classificationMissRecorder = (
  dependencies: Pick<
    BridgeDependencies,
    "daFetchAlert" | "nowMs" | "monotonicNowMs" | "warn"
  >,
) => {
  const pastHorizon = new Set<string>();
  const warned = new Set<string>();
  const warnOnce = (warning: WatcherClassificationWarning): void => {
    const cause = "cause" in warning ? warning.cause : "";
    const key = `${warning.event}:${warning.headerHash}:${cause}`;
    if (warned.has(key)) return;
    if (warned.size >= MAXIMUM_WARNED_HEADERS) warned.clear();
    warned.add(key);
    dependencies.warn?.(warning);
  };
  const nowMs = dependencies.nowMs ?? (() => BigInt(Date.now()));
  const localFaults = replayLocalFaultHolds(
    dependencies.monotonicNowMs ?? (() => performance.now()),
  );
  let localFaultPass = { token: -1, waiting: localFaults.pass() };
  /** Why each header's latest attempt left it unclassified, for the misses
   * readiness names. */
  const readinessHolds = new Map<
    string,
    Readonly<{ reason: string; detail: string }>
  >();
  /**
   * The missing payload is now accounted for by this header's own record, so
   * its failed fetch stops holding readiness, unless a DA fetcher still names
   * the missing header: then its alert stands until none does. The deferral
   * stays visible.
   */
  const accountFor = (missingHeaderHash: string): void =>
    dependencies.daFetchAlert?.settle(missingHeaderHash);
  const handle = (input: MissInput): WatcherClassificationMiss => {
    const { error, subjectDigest, verification } = input;
    const header = input.observation.finalizedHeaders[input.index]!;
    // Held back without an attempt: what the last one found still stands.
    if (error instanceof WatcherReplayLocalFaultWaiting) return "defer";
    readinessHolds.delete(header.headerHash);
    if (!isClassificationMissHandled(error)) return "fail";
    // The follower answered, and cannot give the read: it says nothing about
    // the header, but no wait is known to change it, so nothing from this
    // header on is checked until it does, and readiness says so.
    if (error instanceof FraudProofL1RefusedError) {
      if (subjectDigest !== null)
        verification.record(subjectDigest, "pending_l1");
      warnOnce({
        event: "classification_deferred",
        headerHash: header.headerHash,
        cause: "l1_source_refused",
      });
      readinessHolds.set(header.headerHash, {
        reason: `${WATCHER_CLASSIFICATION_L1_REFUSED}:${error.reason}`,
        detail: `${header.headerHash}: ${error.detail}`,
      });
      return "defer";
    }
    // The follower, the node or a provider did not answer, or moved while a
    // snapshot was read (see `isWatcherL1TransientFailure`); or this
    // watcher's own DA node is not up, so no source was asked. Either way
    // the read is incomplete, which says nothing about the header.
    if (isWatcherL1TransientFailure(error) || isFraudProofL1WaitError(error)) {
      if (subjectDigest !== null)
        verification.record(subjectDigest, "pending_l1");
      warnOnce({
        event: "classification_deferred",
        headerHash: header.headerHash,
        cause: "l1_source_unavailable",
      });
      return "defer";
    }
    // This watcher's own replay failed, which says nothing about the
    // header: it is held by name and classified again on a later wake once
    // its backoff passed, for as long as the fault recurs.
    if (isReplayLocalFault(error)) {
      warnOnce({
        event: "classification_deferred",
        headerHash: header.headerHash,
        cause: "replay_local_fault",
      });
      readinessHolds.set(
        header.headerHash,
        localFaults.fault(header.headerHash, error.message),
      );
      return "defer";
    }
    // Its script re-execution threw on an event that may be the one that
    // fails, and no earlier finding decides the block: not a verdict, so it
    // is classified again on a later wake, held by name meanwhile. Once the
    // case its finding would open is at risk (stage-unbuilt.ts), the hold
    // is an alarm, logged at error level.
    if (isValidationTraceReplayHeldError(error)) {
      const by = validationTraceCaseOpenAtRisk(
        caseOpenWindowEndMs(header),
        Number(nowMs()),
      );
      const hold = {
        reason: error.readiness,
        detail:
          by === undefined
            ? error.message
            : `${error.message}, and its case must open by ${by}`,
      };
      readinessHolds.set(header.headerHash, hold);
      if (by !== undefined)
        process.stderr.write(
          `${JSON.stringify({ packageName: WATCHER_PACKAGE_NAME, level: "error", ...hold })}\n`,
        );
      warnOnce({
        event: "classification_deferred",
        headerHash: header.headerHash,
        cause: error.readiness,
      });
      return "defer";
    }
    if (isWatcherRetainedDaTransportUnavailable(error)) {
      if (subjectDigest !== null)
        verification.record(subjectDigest, "pending_da");
      warnOnce({
        event: "classification_deferred",
        headerHash: header.headerHash,
        cause: "retained_da_transport_unavailable",
      });
      return "defer";
    }
    if (subjectDigest === null || !isRetainedDaPayloadUnavailableError(error))
      return "fail";
    const own = challengeability(header, nowMs());
    if (own.past) {
      // Nothing about this header can be challenged any more: the DA store's
      // horizon is 1.5 x maturity, and the state queue refuses every removal
      // after maturity. Waiting, even on a source that did not answer, cannot
      // change that, and it would hold every later header behind this one.
      // An in-window miss never reaches this arm. A predecessor's payload
      // needs no separate horizon check: commit times only grow along the queue.
      pastHorizon.add(header.headerHash);
      verification.recordPastHorizon(subjectDigest);
      accountFor(error.headerHash);
      warnOnce({
        event: "unverified_past_horizon",
        headerHash: header.headerHash,
        missingPayloadHeaderHash: error.headerHash,
        challengeableUntilMs: own.challengeableUntilMs.toString(),
      });
      return "skip";
    }
    // An unreachable source said nothing about the payload: always wait.
    if (
      error.availability !== "unreachable" &&
      !awaitsRetainedDaPayload(
        error,
        input.observation,
        input.index,
        input.merged,
      )
    )
      return "fail";
    verification.record(subjectDigest, "pending_da");
    accountFor(error.headerHash);
    warnOnce({
      event: "classification_deferred",
      headerHash: header.headerHash,
      cause: "retained_da_payload_unavailable",
    });
    return "defer";
  };
  return Object.freeze({
    /**
     * Throws, for `resolve` to defer, while `headerHash` is held on a local
     * replay fault whose backoff has not passed, or whose retry this pass
     * (`token`) already gave another header.
     */
    assertDue: (headerHash: string, token: number): void => {
      if (localFaultPass.token !== token)
        localFaultPass = { token, waiting: localFaults.pass() };
      const hold = localFaultPass.waiting(headerHash);
      if (hold !== undefined) throw new WatcherReplayLocalFaultWaiting(hold);
    },
    /** Drops the readiness hold of every header no longer to be classified:
     * out of the queue, skipped, or waiting on its availability. */
    retain: (due: (headerHash: string) => boolean): void => {
      for (const headerHash of readinessHolds.keys())
        if (!due(headerHash)) readinessHolds.delete(headerHash);
    },
    /** Drops `headerHash`'s readiness hold: its latest attempt was no miss. */
    attempted: (headerHash: string): void => {
      readinessHolds.delete(headerHash);
    },
    /** `headerHash` was classified: its local-fault hold is released. */
    classified: (headerHash: string): void =>
      localFaults.progressed(headerHash),
    /** The headers whose classification waits on held re-executions, a local
     * replay fault or a refused L1 read. */
    readiness: (): readonly Readonly<{ reason: string; detail: string }>[] =>
      Object.freeze([...readinessHolds.values()]),
    /**
     * A header already skipped past its horizon stays skipped: time only
     * moves it further past, so its DA is not read again.
     */
    skippedPastHorizon: (headerHash: string): boolean =>
      pastHorizon.has(headerHash),
    /**
     * Resolves one classification failure. A failure keeps its fail-closed
     * path and is recorded `failed`; a diagnostics failure fails it too.
     */
    resolve: (
      input: MissInput,
    ):
      | Readonly<{ outcome: "defer" | "skip" }>
      | Readonly<{ outcome: "fail"; failure: unknown }> => {
      let outcome: WatcherClassificationMiss;
      try {
        outcome = handle(input);
      } catch (diagnosticError) {
        return { outcome: "fail", failure: diagnosticError };
      }
      if (outcome !== "fail") return { outcome };
      if (input.subjectDigest === null)
        return { outcome, failure: input.error };
      try {
        input.verification.record(input.subjectDigest, "failed");
      } catch (diagnosticError) {
        return {
          outcome,
          failure: new AggregateError(
            [input.error, diagnosticError],
            "fault classification and failure diagnostics failed",
            { cause: input.error },
          ),
        };
      }
      return { outcome, failure: input.error };
    },
  });
};
