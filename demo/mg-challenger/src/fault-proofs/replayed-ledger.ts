import { AsyncLocalStorage } from "node:async_hooks";

import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { type DaReader, isDaError } from "@al-ft/midgard-da";
import { isReplayLocalFault } from "@al-ft/midgard-fault-proofs/block-replay";
import type { LedgerAt } from "@al-ft/midgard-fault-proofs/ledger-at";
import type { LedgerStore } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  createReplayedLedger,
  type ReplayedLedgerRefusal,
  type ReplayedLedgerSource,
  type ReplayedLedgerUnverified,
  type ReplayedLedgerVerifiedHead,
  type ReplayTarget,
} from "@al-ft/midgard-fault-proofs/replayed-ledger";
import { retainedPayloadReplaySource } from "@al-ft/midgard-fault-proofs/retained-payload-replay-source";
import {
  isRetainedDaPayloadUnavailableError,
  type RetainedDaPayloadSource,
} from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import {
  FraudProofL1CheckpointChangedError,
  isFraudProofL1WaitError,
} from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import type { WatcherLedgerSnapshotPeer } from "@al-ft/midgard-replica/da";
import { createWatcherLedgerSnapshotBootstrap } from "@al-ft/midgard-replica/da";
import { isWatcherL1TransientFailure } from "@al-ft/midgard-replica/l1";
import type { WatcherFollowerReplaySource } from "@al-ft/midgard-replica/l1-follower";
import type {
  WatcherAuthenticatedStateQueueObservation,
  WatcherStateQueueHeaderObservation,
} from "@al-ft/midgard-replica/state-queue";
import { StateQueueNode } from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";

import type { VerifiedWatcherDeploymentIdentity } from "../runtime/deployment-identity.parse-trust-roots.js";
import { watcherDeploymentProtocolScriptAuthority } from "../runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import { watcherDeploymentAvailabilityChallengeAuthorityOptional } from "../runtime/deployment-identity.watcher-deployment-availability-challenge-authority.js";
import type { WatcherDecisionReadiness } from "../runtime/watcher-runtime.decision-driver.js";
import { replayLocalFaultHolds } from "./replay-local-fault-bound.js";
import type { WatcherReplayLostRoots } from "./replay-lost-roots.js";
import type {
  WatcherReplayRefusalPhase,
  WatcherReplayRefusals,
} from "./replay-refusals.js";
import { logWatcherReplayUnverified } from "./replay-unverified.js";

export type WatcherReplayedLedger = Readonly<{
  scratch?: LedgerStore["scratch"];
  classificationTarget?(
    header: WatcherStateQueueHeaderObservation,
    assertAuthority?: () => void,
  ): ReplayTarget;
  ledgerAt(
    sources: readonly RetainedDaPayloadSource[],
    retries?: number,
  ): LedgerAt;
  /** `snapshotPeers` serve the confirmed head's ledger when there is no
   * verified head, or when the head's parent ledger is neither held nor
   * derivable (`ledger-snapshot-bootstrap.ts`). */
  advance(
    observation: WatcherAuthenticatedStateQueueObservation,
    sources: readonly RetainedDaPayloadSource[],
    snapshotPeers?: readonly WatcherLedgerSnapshotPeer[],
  ): Promise<readonly WatcherDecisionReadiness[]>;
  /** The headers a replay asked a payload for whose ledger the store has not
   * been found to hold, while the follower still shows them
   * (`registerWatcherDaFetcher`). */
  mayStillFetch(): Iterable<string>;
  /** Optional modular `@al-ft/midgard-da` reader (e.g. `CelestiaDaBackend`). */
  daReader?: DaReader;
  /** Reads the committed `da_commitment` + `availability_challenge` for a header. */
  daBinding: WatcherFollowerReplaySource["daBinding"];
  /** Deployment's committee availability commitment authority (`undefined` for `celestia-v1`). */
  availabilityAuthority?: () => SDK.DaPayloadAvailabilityAuthority;
}>;

/**
 * A replay failure that says only that its L1 or DA source has not answered
 * yet: the follower or node is not ready, the chain moved under the read, or
 * no retained-DA peer served the payload yet. A replay host holds it as
 * pending and replays again; every other failure stands.
 */
export const isWatcherReplaySourcePending = (error: unknown): boolean =>
  isWatcherL1TransientFailure(error) ||
  isFraudProofL1WaitError(error) ||
  isRetainedDaPayloadUnavailableError(error) ||
  (isDaError(error) && error.retryable);

/** What the committee signs a deployment's payload commitments with (`undefined` for `celestia-v1`). */
export const watcherReplayAvailabilityAuthority = (
  identity: VerifiedWatcherDeploymentIdentity,
): (() => SDK.DaPayloadAvailabilityAuthority) | undefined => {
  const challengeAuthority =
    watcherDeploymentAvailabilityChallengeAuthorityOptional(identity);
  if (challengeAuthority === undefined) return undefined;
  return (): SDK.DaPayloadAvailabilityAuthority => ({
    deploymentIdentity:
      watcherDeploymentProtocolScriptAuthority(identity).protocolScriptHashes
        .hubOracleMint,
    responseGeometry: SDK.availabilityResponseGeometry(
      challengeAuthority.parameters.responseGeometry,
    ),
  });
};

/**
 * One keeper per production application, never one per classification. The
 * ledgers live in `store`, named by root; each was checked against its
 * header's root before it was persisted, so a follower rewind cannot make
 * one wrong and the keeper outlives it. Only an operation the rewind
 * interrupts is fenced: it fails with `FraudProofL1CheckpointChangedError`.
 *
 * `advance` verifies every confirmed block between `verifiedHead` and the
 * stable confirmed head by replaying it, whatever the store already holds
 * (`ReplayedLedger.ensure`). With no verified head it first asks its
 * snapshot peers for the head's ledger, and it asks them when the walk can
 * derive neither the head's ledger nor its parent's
 * (`ledger-snapshot-bootstrap.ts`); at most once per `advance`.
 */
export const createWatcherReplayedLedger = (
  input: Readonly<{
    follower: WatcherFollowerReplaySource;
    l1SlotConfig: L1SlotConfig;
    /** The deployment's ledger store (`openSqliteLedgerStorage`). */
    store: LedgerStore;
    /** The deployment's durable verified confirmed head, kept with the
     * store (`SqliteLedgerStorage.verifiedHead`). */
    verifiedHead: ReplayedLedgerVerifiedHead;
    /** Optional modular `@al-ft/midgard-da` reader (e.g. `CelestiaDaBackend`). */
    daReader?: DaReader;
    /** The deployment's committee availability commitment authority (`undefined` for `celestia-v1`). */
    availabilityAuthority?: () => SDK.DaPayloadAvailabilityAuthority;
    /** The local-fault holds' clock, in ms (default `Date.now`). */
    nowMs?: () => number;
    /** Where the keeper's refusals are recorded (`replay-refusals.ts`). */
    refusals?: WatcherReplayRefusals;
    /** Where ledgers the store lost are recorded (`replay-lost-roots.ts`). */
    lostRoots?: WatcherReplayLostRoots;
    /** Told each confirmed block passed without a replay; by default one
     * warning line each (`replay-unverified.ts`). */
    onUnverified?: (block: ReplayedLedgerUnverified) => void;
  }>,
): WatcherReplayedLedger => {
  // A refusal met while ensuring the confirmed head's ledger runs in that
  // advance's async context; any other is a classification's replay.
  const phase = new AsyncLocalStorage<WatcherReplayRefusalPhase>();
  const { refusals, lostRoots, follower } = input;
  // The headers a replay asked a payload for. One leaves once its ledger is
  // found held, or once the follower no longer shows it (a rolled-back
  // header, or one pruned after it left the window).
  const asked = new Set<string>();
  // The snapshot peers of the advance whose `ensure` asks for a bootstrap.
  const snapshotPeers = new AsyncLocalStorage<
    readonly WatcherLedgerSnapshotPeer[]
  >();
  const bootstrap = createWatcherLedgerSnapshotBootstrap({
    store: input.store,
  });
  const keeper = createReplayedLedger({
    store: input.store,
    verifiedHead: input.verifiedHead,
    onUnverified: input.onUnverified ?? logWatcherReplayUnverified(),
    ...(refusals === undefined
      ? {}
      : {
          onRefusal: (refusal: ReplayedLedgerRefusal) =>
            refusals.record(refusal, phase.getStore() ?? "classification"),
        }),
    onHeld: (headerHash, root) => {
      asked.delete(headerHash);
      lostRoots?.held(root);
    },
    bootstrap: (utxosRoot) =>
      bootstrap(snapshotPeers.getStore() ?? [], utxosRoot),
  });
  const localFaults = replayLocalFaultHolds(input.nowMs);
  const source = (
    sources: readonly RetainedDaPayloadSource[],
    retries?: number,
  ): ReplayedLedgerSource => {
    // Reuse an already-bound DaReadSnapshot source (e.g. from classifyWatcherReplayedHeader)
    // instead of creating a second independent snapshot for the same classification pass.
    const alreadyBoundDaReader =
      input.daReader !== undefined &&
      sources.length === 1 &&
      sources[0]!.sourceId === `da-reader:${input.daReader.scheme}`;
    const retained = retainedPayloadReplaySource({
      ...(input.daReader === undefined || alreadyBoundDaReader
        ? {}
        : { daReader: input.daReader }),
      sources,
      ...(retries === undefined ? {} : { retries }),
      availability: {
        binding: follower.daBinding,
        ...(input.availabilityAuthority === undefined
          ? {}
          : { authority: input.availabilityAuthority }),
      },
    });
    return {
      headerAt: follower.headerAt,
      payloadAt: (headerHash) => {
        asked.add(headerHash);
        return retained.payloadAt(headerHash);
      },
      materialFor: follower.materialFor,
      l1SlotConfig: input.l1SlotConfig,
    };
  };
  /** Keeps the window's ledgers and lets go of headers the follower no
   * longer shows. */
  const retain = async (confirmedRoot: string) => {
    const { blocks, newestRoot } = await follower.ledgerWindow();
    const window = {
      blocks,
      newestRoot: newestRoot ?? confirmedRoot,
      confirmedRoot,
    };
    const notHeld = await keeper.retain(window);
    const kept = new Set([window.newestRoot, confirmedRoot]);
    for (const block of blocks) {
      kept.add(block.utxosRoot);
      kept.add(block.prevUtxosRoot);
    }
    lostRoots?.retained(kept, notHeld);
    for (const headerHash of [...asked])
      if ((await follower.headerAt(headerHash)) === undefined)
        asked.delete(headerHash);
  };
  return {
    scratch: input.store.scratch,
    classificationTarget: (header, assertAuthority) => {
      const epoch = follower.epoch();
      return {
        keeper,
        source: {
          headerAt: follower.headerAt,
          materialFor: follower.materialFor,
          l1SlotConfig: input.l1SlotConfig,
        },
        blockTimeMs: Number(
          Data.from(header.stateQueueNodeCborHex, StateQueueNode).block_time,
        ),
        assertCurrent: () => {
          assertAuthority?.();
          if (epoch !== follower.epoch())
            throw new FraudProofL1CheckpointChangedError(
              "the follower changed during header classification",
            );
        },
      };
    },
    mayStillFetch: () => asked.values(),
    ledgerAt: (sources, retries) => {
      const operationSource = source(sources, retries);
      return async (headerHash) => {
        const before = follower.epoch();
        const entries = await keeper.ledgerAt(operationSource)(headerHash);
        if (before !== follower.epoch())
          throw new FraudProofL1CheckpointChangedError(
            "the follower changed during ledger replay",
          );
        return entries;
      };
    },
    advance: async (observation, sources, peers = []) => {
      let head: Readonly<{ headerHash: string; utxosRoot: string }> | undefined;
      try {
        const confirmed = await follower.confirmed(observation);
        if (confirmed.state === null) {
          // The checkpoint point precedes the deployment's protocol init:
          // there is no head to check, and every ledger replays from
          // genesis. Admission history stays retained from the origin.
          if (!confirmed.current())
            throw new FraudProofL1CheckpointChangedError(
              "replay checkpoint changed while it was read",
            );
          return [];
        }
        head = {
          headerHash: confirmed.state.headerHash,
          utxosRoot: confirmed.state.utxoRoot,
        };
        // A head held on a local fault waits out its backoff.
        const waiting = localFaults.pass()(head.headerHash);
        if (waiting !== undefined) return [waiting];
        const confirmedHead = head;
        // The window is retained after each block the walk passes, so a
        // catch-up holds the window's ledgers, not every one it derived.
        const held = await snapshotPeers.run(peers, () =>
          phase.run("confirmed", () =>
            keeper.ensure(confirmedHead, source(sources), () =>
              retain(confirmedHead.utxosRoot),
            ),
          ),
        );
        if (!confirmed.current())
          throw new FraudProofL1CheckpointChangedError(
            "replay checkpoint changed while its ledger was derived",
          );
        if (!held)
          return [
            {
              reason: "replayed_ledger_checkpoint_pending",
              detail: `ledger for confirmed head ${head.headerHash} does not open its authenticated root yet`,
            },
          ];
        localFaults.progressed(head.headerHash);
        refusals?.progressed();
        // The ledger the head commits is durably held: the follower may
        // prune the admissions it needed.
        follower.checkpointDurable(confirmed.state.endTime);
        await retain(head.utxosRoot);
        return [];
      } catch (error) {
        // This watcher's own replay failed: held under its own reason, and
        // replayed again once its backoff passed, for as long as it recurs.
        if (isReplayLocalFault(error))
          return [
            localFaults.fault(
              head?.headerHash ?? "the confirmed head",
              error.message,
            ),
          ];
        if (!isWatcherReplaySourcePending(error)) throw error;
        return [
          {
            reason: "replayed_ledger_source_pending",
            detail: error instanceof Error ? error.message : String(error),
          },
        ];
      }
    },
    ...(input.daReader === undefined ? {} : { daReader: input.daReader }),
    daBinding: follower.daBinding,
    ...(input.availabilityAuthority === undefined
      ? {}
      : { availabilityAuthority: input.availabilityAuthority }),
  };
};
