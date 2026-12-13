import {
  classifyHeader as classifyProductionHeaderV1,
  createHeaderClassifier,
  headerDecisionReplayContext,
  isStructuralTransitionTraceDecision,
  retainedPayloadReplaySource,
} from "@al-ft/midgard-fault-proofs";
import { isWatcherRetainedDaTransportUnavailable } from "@al-ft/midgard-replica/da";
import { EMPTY_MERKLE_TREE_ROOT } from "@al-ft/midgard-sdk/core";

import type { WatcherConfig } from "../runtime/config.watcher-config.js";
import { type WatcherRetainedDaRuntimeOwner } from "../storage/retained-da-runtime.retained-da-request-permits.js";
import {
  WATCHER_PREDECESSOR_AUTHORITY_CATEGORIES,
  type WatcherFaultProofApplication,
} from "./fault-proof-application.production-dependencies.js";
import type { WatcherReplayedLedger } from "./replayed-ledger.js";

type ReplayApplication = Readonly<{
  watcherConfig: WatcherConfig;
  retainedDaOwner: WatcherRetainedDaRuntimeOwner;
  replayedLedger: WatcherReplayedLedger | undefined;
}>;

/** The checkpoint and classifier share this application's owned DA runtime. */
export const watcherReplayCheckpointAdvance = ({
  watcherConfig,
  replayedLedger,
  retainedDaOwner,
  isAdmitted,
}: ReplayApplication &
  Readonly<{
    isAdmitted(): boolean;
  }>): WatcherFaultProofApplication["advanceReplayedLedger"] => {
  return async (observation) => {
    if (replayedLedger === undefined)
      throw new Error("the watcher has no replay ledger");
    if (!isAdmitted()) throw new Error("watcher replay application is closed");
    try {
      if (replayedLedger.daReader !== undefined) {
        return await replayedLedger.advance(observation, []);
      }
      const retainedDa = await retainedDaOwner.createRuntime(watcherConfig);
      try {
        return await replayedLedger.advance(
          observation,
          retainedDa.sources,
          retainedDa.ledgerSnapshotPeers,
        );
      } finally {
        await retainedDa.close();
      }
    } catch (error) {
      if (!isWatcherRetainedDaTransportUnavailable(error)) throw error;
      return [
        {
          reason: "replayed_ledger_source_pending",
          detail: error instanceof Error ? error.message : String(error),
        },
      ];
    }
  };
};

export const classifyWatcherReplayedHeader = async ({
  request: input,
  assertAuthority,
  watcherConfig,
  retainedDaOwner,
  replayedLedger,
  loadClassifier,
}: ReplayApplication &
  Readonly<{
    assertAuthority?: () => void;
    request: Parameters<WatcherFaultProofApplication["classifyHeader"]>[0];
    loadClassifier(
      headerHash: string,
    ): ReturnType<typeof createHeaderClassifier>;
  }>) => {
  const replayTarget = replayedLedger?.classificationTarget?.(
    input.header,
    assertAuthority,
  );
  const retainedDa =
    replayedLedger?.daReader !== undefined
      ? undefined
      : await retainedDaOwner.createRuntime(watcherConfig);
  try {
    const availability =
      replayedLedger === undefined
        ? undefined
        : replayedLedger.daReader !== undefined
          ? { binding: replayedLedger.daBinding }
          : replayedLedger.availabilityAuthority === undefined
            ? undefined
            : {
                binding: replayedLedger.daBinding,
                authority: replayedLedger.availabilityAuthority,
              };
    const replaySource = retainedPayloadReplaySource({
      ...(replayedLedger?.daReader === undefined
        ? {}
        : { daReader: replayedLedger.daReader }),
      ...(availability === undefined ? {} : { availability }),
      sources: retainedDa?.sources ?? [],
      retries: input.retries,
    });
    const classificationLedger = replayedLedger?.ledgerAt(
      replaySource.sources,
      input.retries,
    );
    let ledgerReadFailed = false;
    let ledgerReadFailure: unknown;
    const predecessorLedgerAt =
      classificationLedger === undefined
        ? undefined
        : async (headerHash: string) => {
            try {
              return await classificationLedger(headerHash);
            } catch (error) {
              ledgerReadFailed = true;
              ledgerReadFailure = error;
              throw error;
            }
          };
    const decision = await classifyProductionHeaderV1({
      classifier: await loadClassifier(input.observation.headerHash),
      scratch: replayedLedger?.scratch,
      replayTarget,
      observation: input.observation,
      authenticatedObservationDigest: input.authenticatedObservationDigest,
      ...(predecessorLedgerAt === undefined ? {} : { predecessorLedgerAt }),
      sources: replaySource.sources,
      ...(input.retries === undefined ? {} : { retries: input.retries }),
    });
    // The generic post-ledger admission records unknown sources as unavailable.
    // A live follower/DA read miss must remain a retryable classification miss.
    if (ledgerReadFailed) throw ledgerReadFailure;
    replayTarget?.assertCurrent();
    const replayContext = headerDecisionReplayContext(decision);
    // A structural transition proof opens only the block and L1 events.
    // Ledger-relative proofs still need the authenticated non-empty parent.
    if (
      decision.decision === "fault_detected" &&
      input.observation.header.prevUtxosRoot !== EMPTY_MERKLE_TREE_ROOT &&
      replayContext?.predecessor === undefined &&
      WATCHER_PREDECESSOR_AUTHORITY_CATEGORIES.includes(decision.category) &&
      !isStructuralTransitionTraceDecision(decision)
    ) {
      throw new Error(
        `${decision.category} classifier decision omitted the authenticated predecessor ledger`,
      );
    }
    return decision;
  } finally {
    await retainedDa?.close();
  }
};
