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

type Verified = Readonly<{
  inclusion: string;
  events: string;
  decision: HeaderHealthyDecision;
}>;

/** The header's L1 inclusion: the minting transaction, its chain point and the
 * node's current data, which carries the header, block time, DA commitment,
 * challenge status and proof state. The header commits its predecessor's
 * ledger root. Depth and the list output's location are left out: a rollback
 * above the mint or a child's append moves them, not the verdict. */
const inclusionOf = (header: WatcherStateQueueHeaderObservation): string =>
  [
    header.observedTransactionHash,
    header.observedChainPointId,
    header.stateQueueNodeCborHex,
  ].join(":");

/** How long one pass extends the verified prefix before the L1 view, the DA
 * probes and earlier faults get their turn. */
const PASS_BUDGET_MS = 10_000;

/** Headers that left the queue and keep their finding: a rollback of the merge
 * returns the header, matured, and no pass would classify it again. */
const DEPARTED_FINDINGS = 64;

/** The detached healthy findings of the queue's headers. They outlive passes
 * and rollbacks, since each is reused only for its exact inclusion and events.
 * Process memory only, so a new release rechecks every queued header once. */
export const verifiedHeaders = () => {
  const entries = new Map<string, Verified>();
  return Object.freeze({
    entries,
    /** The healthy finding of exactly this header inclusion, if any. */
    find: (
      header: WatcherStateQueueHeaderObservation,
    ): HeaderHealthyDecision | undefined => {
      const entry = entries.get(header.headerHash);
      return entry?.inclusion === inclusionOf(header)
        ? entry.decision
        : undefined;
    },
    /** Keeps the queue's findings and the newest departed ones. */
    retain: (candidate: WatcherAuthenticatedStateQueueObservation): void => {
      const queued = new Set(
        candidate.finalizedHeaders.map(({ headerHash }) => headerHash),
      );
      const departed = [...entries.keys()].filter((hash) => !queued.has(hash));
      for (const headerHash of departed.slice(0, -DEPARTED_FINDINGS))
        entries.delete(headerHash);
    },
  });
};

export const classificationPass = (
  {
    application,
    dependencies,
  }: {
    readonly application: BridgeApplication;
    readonly dependencies: Pick<
      BridgeDependencies,
      "monotonicNowMs" | "readRecords" | "resolvePredecessorHeader"
    >;
  },
  candidate: WatcherAuthenticatedStateQueueObservation,
  target: WatcherFaultDecisionTarget | null,
  verified: Map<string, Verified>,
) => {
  const monotonicNowMs =
    dependencies.monotonicNowMs ?? (() => performance.now());
  const startedMs = monotonicNowMs();
  // Only a finding no earlier pass had lets a pass yield. Counting repeats
  // would strand every header behind one that each pass must classify again.
  let extended = false;
  const reused = new WeakSet<HeaderDecision>();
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
    expired: boolean,
  ): Promise<HeaderDecision | null> => {
    const { header, observation, authenticatedObservationDigest } = input;
    const { headerHash } = header;
    const inclusion = inclusionOf(header);
    const prior = verified.get(headerHash);
    if (prior?.inclusion === inclusion) {
      const { windows, durable } = await (snapshot ??= refresh(headerHash));
      if (
        !durable.has(headerHash) &&
        windows(observation.header) === prior.events
      ) {
        // The authenticated observation includes depth. Only the detached
        // healthy summary follows a new depth. It cannot authorize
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
        verified.set(headerHash, { ...prior, decision });
        reused.add(decision);
        return decision;
      }
    }
    verified.delete(headerHash);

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
    if (summary.decision === "healthy") {
      const due = events?.verified(decision)?.(observation.header);
      if (due !== undefined) {
        extended ||= prior?.inclusion !== inclusion || prior.events !== due;
        verified.set(headerHash, { inclusion, events: due, decision: summary });
      }
    }
    return summary;
  };
  return {
    classify,
    targetIndex: target === null ? -1 : through,
    // Refresh L1 after extending the verified prefix, always reaching the
    // current target or lock before yielding. A pending payload is usually
    // confirmed by the next pass. Going past it replays its whole gap's ledger
    // at once, so only a pass that found nothing new before it does that.
    shouldYield: (next: number, pending: boolean) =>
      extended &&
      next > through &&
      (pending || monotonicNowMs() - startedMs >= PASS_BUDGET_MS),
    reused: (decision: HeaderDecision) => reused.has(decision),
    // The same authenticated view already supplies the interior links. Only
    // a departed parent or one lacking its attestation needs a history read.
    predecessor: async (index: number, hash: string) => {
      const queued = candidate.finalizedHeaders[index - 1];
      if (queued?.headerHash === hash && queued.daCommitment.length !== 0)
        return queued;
      return await dependencies.resolvePredecessorHeader?.(
        candidate.finalizedHeaders[index]!,
        hash,
      );
    },
  };
};
