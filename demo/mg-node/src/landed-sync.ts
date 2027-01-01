import {
  LedgerNotRetained,
  type LedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  createEagerLandedTipDriver,
  type EagerLandedTipDriver,
  type EagerLandedTipSyncResult,
  type ReplicaChainSource,
  type ReplicaScriptVerificationMode,
  type ReplicaTrackedTip,
} from "@al-ft/midgard-replica";

import type { MgNodeProjectionStore } from "./projection/store.js";
import type {
  LandedBlockRebaseInput,
  MgNodeSoftOverlay,
} from "./soft-feed/overlay.js";
import type { SoftFeedSubscriber } from "./soft-feed/subscriber.js";
import {
  type MgNodeSyncHealth,
  type SyncOutcome,
  syncOutcome,
} from "./sync-health.js";

/** What the replay side tells the serving side, across a thread or in process. */
export type LandedSyncMessage =
  | Readonly<{
      type: "projectionChanged";
      kind: "bootstrap" | "rollback" | "headLevels";
    }>
  | Readonly<{
      type: "projectionChanged";
      kind: "blockApplied";
      /** Absent when no soft view needs rebasing. */
      block?: LandedBlockRebaseInput;
    }>
  | Readonly<{ type: "syncOutcome"; outcome: SyncOutcome }>;

export type LandedSync = Readonly<{
  driver: EagerLandedTipDriver;
  /** Joins the sync in flight, if any. */
  sync(): Promise<EagerLandedTipSyncResult>;
  /** Resolves once no sync is in flight. */
  idle(): Promise<void>;
}>;

/** The replay side: follows the landed chain into the ledger and the projection. */
export const createLandedSync = async (
  input: Readonly<{
    store: LedgerStore;
    projection: MgNodeProjectionStore;
    source: ReplicaChainSource;
    verifyScripts: ReplicaScriptVerificationMode;
    softFeedEnabled: boolean;
    /** Whether the L1 state `source` reads is known to be current. */
    followerReady: () => boolean;
    emit: (message: LandedSyncMessage) => void;
  }>,
): Promise<LandedSync> => {
  const { store, projection, emit } = input;

  // Restore the longest retained suffix of the persisted chain so a restart
  // resumes without a destructive snapshot re-bootstrap.
  const initialChain: ReplicaTrackedTip[] = [];
  for (const entry of [...projection.persistedChain()].reverse()) {
    try {
      await store.at(entry.utxosRoot);
    } catch (error) {
      if (error instanceof LedgerNotRetained) break;
      throw error;
    }
    initialChain.unshift(entry);
  }

  const base = projection.handlers();
  const driver = createEagerLandedTipDriver({
    store,
    source: input.source,
    verifyScripts: input.verifyScripts,
    initialChain,
    handlers: {
      onSnapshotBootstrapped: async (event) => {
        await base.onSnapshotBootstrapped?.(event);
        emit({ type: "projectionChanged", kind: "bootstrap" });
      },
      onBlockApplied: async (block) => {
        await base.onBlockApplied?.(block);
        emit({
          type: "projectionChanged",
          kind: "blockApplied",
          ...(input.softFeedEnabled
            ? {
                block: {
                  headerHash: block.headerHash,
                  prevHeaderHash: block.prevHeaderHash,
                  txIds: block.txIds,
                  spent: block.spent,
                  producedOutRefs: [...block.produced.keys()],
                },
              }
            : {}),
        });
      },
      onRollback: async (event) => {
        await base.onRollback?.(event);
        emit({ type: "projectionChanged", kind: "rollback" });
      },
      onHeadLevelsChanged: async (changes) => {
        await base.onHeadLevelsChanged?.(changes);
        emit({ type: "projectionChanged", kind: "headLevels" });
      },
    },
  });

  let inFlight: Promise<EagerLandedTipSyncResult> | undefined;
  const syncOnce = async (): Promise<EagerLandedTipSyncResult> => {
    const followerReady = input.followerReady();
    const result = await driver.sync();
    emit({ type: "syncOutcome", outcome: syncOutcome(result, followerReady) });
    return result;
  };
  return Object.freeze({
    driver,
    sync: () =>
      (inFlight ??= syncOnce().finally(() => {
        inFlight = undefined;
      })),
    idle: async () => {
      await inFlight?.catch(() => undefined);
    },
  });
};

/** The serving side of `createLandedSync`. */
export const applyLandedSyncMessage = (
  message: LandedSyncMessage,
  serving: Readonly<{
    syncHealth: MgNodeSyncHealth;
    softOverlay?: MgNodeSoftOverlay;
    softFeedSubscriber?: SoftFeedSubscriber;
  }>,
): void => {
  if (message.type === "syncOutcome") {
    serving.syncHealth.observe(message.outcome);
  } else if (message.kind === "blockApplied") {
    if (message.block === undefined) return;
    serving.softOverlay?.rebaseOnLandedBlock(message.block);
    serving.softFeedSubscriber?.resync();
  } else if (message.kind !== "headLevels") {
    serving.softOverlay?.clear();
  }
};
