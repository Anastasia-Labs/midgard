import { isRetainedDaPayloadUnavailableError } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import type {
  HeaderDecision,
  HeaderHealthyDecision,
} from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import type {
  WatcherAuthenticatedStateQueueObservation,
  WatcherStateQueueHeaderObservation,
} from "@al-ft/midgard-replica/state-queue";

import {
  type BridgeApplication,
  type BridgeDependencies,
  exactLockedFraudProof,
  type WatcherFaultDecisionTarget,
} from "./fault-decision-bridge.selected-target.js";
import { canonicalDigest } from "./fault-decision-journal.exact-record.js";
import {
  WATCHER_INSTALLED_WORKFLOW_CATEGORIES,
  type WatcherFaultProofHeaderClassificationInput,
} from "./fault-proof-application.production-dependencies.js";
import type { WatcherFaultProofDeadline } from "./fault-proof-supervisor.validate-job.js";

type Verified = Readonly<{
  header: WatcherStateQueueHeaderObservation;
  predecessor: WatcherStateQueueHeaderObservation | undefined;
  deadline: WatcherFaultProofDeadline;
  expired: boolean;
  policies: string;
  decision: HeaderHealthyDecision;
}>;

// Appending a child spends the terminal list output. The follower inherits
// the original mint point and transaction across the link edit. Never
// transfer a finding to a new inclusion, even under the same header hash.
const sameMint = (
  prior: Verified["predecessor"],
  current: Verified["predecessor"],
) =>
  prior === current ||
  (prior !== undefined &&
    current !== undefined &&
    prior.headerHash === current.headerHash &&
    prior.observedTransactionHash === current.observedTransactionHash &&
    (prior.queueOutRef === current.queueOutRef ||
      (prior.nextHeaderHash === null && current.nextHeaderHash !== null)) &&
    prior.daCommitment === current.daCommitment &&
    prior.observedChainPointId === current.observedChainPointId &&
    prior.stateQueueNodeCborHex === current.stateQueueNodeCborHex &&
    BigInt(prior.finalityDepth) <= BigInt(current.finalityDepth));

/** A pass carries only detached negative findings for unchanged, event-free
 * headers. Its caller retires them with the observation on rollback. An entry
 * is copied forward only if visited again, so departures and misses drop it. */
export const classificationPass = (
  {
    application,
    dependencies,
    maximumClassificationConcurrency: width,
  }: {
    readonly application: BridgeApplication;
    readonly dependencies: Pick<
      BridgeDependencies,
      "readRecords" | "resolvePredecessorHeader"
    >;
    readonly maximumClassificationConcurrency: number;
  },
  candidate: WatcherAuthenticatedStateQueueObservation,
  target: WatcherFaultDecisionTarget | null,
  previous?: ReadonlyMap<string, Verified>,
) => {
  const verified = new Map<string, Verified>();
  // Only reusable results advance the prefix. Counting attempts could
  // strand later headers behind the same event-bearing first page forever.
  const yieldAfter = (previous?.size ?? 0) + width;
  const lock = candidate.finalizedCorrectionLock;
  const required =
    target?.headerHash ?? (lock && exactLockedFraudProof(lock)?.headerHash);
  const through =
    required == null
      ? -1
      : candidate.finalizedHeaders.findIndex(
          (header) => header.headerHash === required,
        );
  const events = application.replayEventWindows;
  const refresh = async (headerHash: string) => ({
    windows: await events!.capture(headerHash),
    durable: new Set(
      (await dependencies.readRecords()).map(
        ({ decision }) => decision.headerHash,
      ),
    ),
  });
  let snapshot: ReturnType<typeof refresh> | undefined;

  const classify = async (
    input: WatcherFaultProofHeaderClassificationInput,
    deadline: WatcherFaultProofDeadline,
    expired: boolean,
  ): Promise<HeaderDecision | null> => {
    const { header, observation, authenticatedObservationDigest, predecessor } =
      input;
    const { headerHash } = header;
    const eligible =
      events !== undefined && header.availabilityChallenge === null;
    const prior = eligible ? previous?.get(headerHash) : undefined;
    if (
      prior !== undefined &&
      prior.expired === expired &&
      sameMint(prior.header, header) &&
      sameMint(prior.predecessor, predecessor) &&
      (prior.decision.authenticatedObservationDigest ===
        authenticatedObservationDigest ||
        prior.header.finalityDepth !== header.finalityDepth) &&
      prior.deadline.headerBlockTimeMs === deadline.headerBlockTimeMs &&
      prior.deadline.maturityAtMs === deadline.maturityAtMs &&
      prior.deadline.latestSafeStartAtMs === deadline.latestSafeStartAtMs
    ) {
      const { windows, durable } = await (snapshot ??= refresh(headerHash));
      if (
        !durable.has(headerHash) &&
        windows(observation.header) === prior.policies
      ) {
        // The authenticated observation includes depth. Only the detached
        // healthy summary follows a deeper observation. It cannot authorize
        // a proof, acknowledge availability or enter the decision journal.
        let decision = prior.decision;
        if (
          decision.authenticatedObservationDigest !==
          authenticatedObservationDigest
        ) {
          const { decisionDigest: _old, ...body } = decision;
          const current = { ...body, authenticatedObservationDigest };
          decision = Object.freeze({
            ...current,
            decisionDigest: canonicalDigest(current),
          });
        }
        verified.set(
          headerHash,
          prior.header === header && prior.predecessor === predecessor
            ? prior
            : { ...prior, header, predecessor, decision },
        );
        return decision;
      }
    }

    const decision = await application
      .classifyHeader(input)
      .catch((error: unknown) => {
        if (
          expired &&
          isRetainedDaPayloadUnavailableError(error) &&
          error.headerHash === headerHash
        )
          return null;
        throw error;
      });
    if (decision === null) return null;
    const scope = WATCHER_INSTALLED_WORKFLOW_CATEGORIES;
    if (
      decision.headerHash !== headerHash ||
      decision.authenticatedObservationDigest !==
        authenticatedObservationDigest ||
      decision.launchScope.length !== scope.length ||
      decision.launchScope.some((category, index) => category !== scope[index])
    ) {
      throw new Error(
        "production classifier changed the authenticated queue identity",
      );
    }
    if (decision.decision === "fault_detected") return decision;

    // The SDK's live decision keys the whole DA payload and predecessor
    // ledger. Only a fault can start a proof and needs that authority.
    const summary = Object.freeze({ ...decision });
    if (eligible && summary.decision === "healthy") {
      const policies = events.verified(decision)?.(observation.header);
      if (policies !== undefined)
        verified.set(headerHash, {
          header,
          predecessor,
          deadline,
          policies,
          expired,
          decision: summary,
        });
    }
    return summary;
  };
  return {
    classify,
    verified,
    // Always reach the current target or lock, and finish any short tail.
    shouldYield: (next: number, end: number) =>
      verified.size >= yieldAfter && next > through && end - next >= width,
    reused: (decision: HeaderDecision) =>
      previous?.get(decision.headerHash)?.decision === decision,
    // The same authenticated view already supplies the interior links. Only
    // a departed parent or one lacking its attestation needs a history read.
    predecessor: async (
      observation: WatcherAuthenticatedStateQueueObservation,
      index: number,
      hash: string,
    ) => {
      const queued = observation.finalizedHeaders[index - 1];
      if (queued?.headerHash === hash && queued.daCommitment.length !== 0)
        return queued;
      return await dependencies.resolvePredecessorHeader?.(
        observation.finalizedHeaders[index]!,
        hash,
      );
    },
  };
};
