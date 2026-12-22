import { mkdirSync } from "node:fs";
import { join } from "node:path";

import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { softFeedGossipTopic } from "@al-ft/midgard-core/soft-feed";
import { closeBlockReplayWorkerPool } from "@al-ft/midgard-fault-proofs/block-replay";
import { LedgerNotRetained } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  createEagerLandedTipDriver,
  type EagerLandedTipDriver,
  type EagerLandedTipHandlers,
  type EagerLandedTipSyncResult,
  openReplicaLedgerStore,
  type ReplicaChainSource,
  type ReplicaLedgerStore,
  type ReplicaScriptVerificationMode,
  type ReplicaTrackedTip,
} from "@al-ft/midgard-replica";

import {
  createMgNodeHttpServer,
  type MgNodeHttpServer,
  type MgNodeProtocolInfoConfig,
  type MgNodeReadinessCheck,
} from "./http/server.js";
import {
  type MgNodePeerServer,
  startMgNodePeerServer,
} from "./p2p/peer-server.js";
import type { L1EventsReader } from "./projection/l1-events.js";
import { MgNodeProjectionStore } from "./projection/store.js";
import { MgNodeSoftOverlay } from "./soft-feed/overlay.js";
import {
  type SoftFeedSubscriber,
  startMgNodeSoftFeedSubscriber,
} from "./soft-feed/subscriber.js";
import type { EdgeStatelessPreCheck } from "./submit/edge-precheck.js";
import {
  createMultiOperatorSubmitRouter,
  type MultiOperatorSubmitRouter,
  type SequencerEndpoint,
  type SubmitBatchingOptions,
  type SubmitFetch,
} from "./submit/router.js";
import { createSyncHealth, syncOutcome } from "./sync-health.js";

export type MgNodeRuntimeOptions = Readonly<{
  /** Directory for `ledger.sqlite` and `projection.sqlite`, or `:memory:` for in-memory tests. */
  dataDir: string;
  source: ReplicaChainSource;
  l1SlotConfig: L1SlotConfig;
  protocolInfo: MgNodeProtocolInfoConfig;
  l1Events?: L1EventsReader;
  readiness?: MgNodeReadinessCheck;
  verifyScripts?: ReplicaScriptVerificationMode;
  indexHistory?: boolean;
  archive?: boolean;
  /** Block maturity duration in ms; event proof tables retain `>= 2 * blockMaturityMs`. */
  blockMaturityMs?: number;
  http?: Readonly<{
    host?: string;
    port: number;
    trustedProxyPeers?: readonly string[];
    edgePreCheck?: EdgeStatelessPreCheck | false;
  }>;
  p2p?: Readonly<{
    deploymentFingerprint: string;
    listenMultiaddrs: readonly string[];
  }>;
  softFeed?: Readonly<{
    enabled: boolean;
    peers?: readonly string[];
    activeOperatorKey?: () => Promise<string | undefined>;
    activeOperatorKeySync?: () => string | undefined;
    activeOperatorKeyTtlMs?: number;
    maxSoftTxs?: number;
    maxSoftOutputs?: number;
    maxSoftBytes?: number;
    maxQueuedMessages?: number;
  }>;
  submit?: Readonly<{
    endpoints: readonly SequencerEndpoint[];
    activeOperatorKey?: () => Promise<string | undefined>;
    forwardClientIp?: boolean;
    localAddress?: string;
    batching?: boolean | SubmitBatchingOptions;
    fetch?: SubmitFetch;
  }>;
  /** Optional polling interval in ms (default: 0 = manual `sync()` / event-driven only). */
  syncIntervalMs?: number;
}>;

export type MgNodeRuntime = Readonly<{
  ledger: ReplicaLedgerStore;
  projection: MgNodeProjectionStore;
  driver: EagerLandedTipDriver;
  submitRouter: MultiOperatorSubmitRouter;
  softOverlay?: MgNodeSoftOverlay;
  softFeedSubscriber?: SoftFeedSubscriber;
  httpServer?: MgNodeHttpServer;
  httpAddress?: Readonly<{ host: string; port: number }>;
  peerServer?: MgNodePeerServer;
  sync(): Promise<EagerLandedTipSyncResult>;
  close(): Promise<void>;
}>;

const wrapHandlersWithSoftOverlay = (
  base: EagerLandedTipHandlers,
  softOverlay: MgNodeSoftOverlay,
  resync: () => void,
): EagerLandedTipHandlers =>
  Object.freeze({
    onSnapshotBootstrapped: async (event) => {
      await base.onSnapshotBootstrapped?.(event);
      softOverlay.clear();
    },
    onBlockApplied: async (block) => {
      await base.onBlockApplied?.(block);
      softOverlay.rebaseOnLandedBlock({
        headerHash: block.headerHash,
        prevHeaderHash: block.prevHeaderHash,
        txIds: block.txIds,
        spent: block.spent,
        producedOutRefs: block.produced,
      });
      resync();
    },
    onRollback: async (event) => {
      await base.onRollback?.(event);
      softOverlay.clear();
    },
    onHeadLevelsChanged: base.onHeadLevelsChanged,
  });

/**
 * Starts a complete keyless `mg-node` instance composing `@al-ft/midgard-replica`,
 * native Rust MPF `LedgerStore`, rollback-safe SQLite read projection, the
 * ephemeral soft-feed overlay over libp2p GossipSub (unless disabled), public HTTP RPC (+ local
 * Rust UPLC `/tx/evaluate` + multi-operator `/submit` router), and optional libp2p
 * retained-DA / ledger-snapshot peer server.
 */
export const startMgNodeRuntime = async (
  options: MgNodeRuntimeOptions,
): Promise<MgNodeRuntime> => {
  const inMemory = options.dataDir === ":memory:";
  if (!inMemory) mkdirSync(options.dataDir, { recursive: true });
  const ledgerPath = inMemory
    ? ":memory:"
    : join(options.dataDir, "ledger.sqlite");
  const projectionPath = inMemory
    ? ":memory:"
    : join(options.dataDir, "projection.sqlite");

  const ledger = openReplicaLedgerStore({ path: ledgerPath });
  let projection: MgNodeProjectionStore | undefined;
  let submitRouter: MultiOperatorSubmitRouter | undefined;
  let softOverlay: MgNodeSoftOverlay | undefined;
  let softFeedSubscriber: SoftFeedSubscriber | undefined;
  let httpServer: MgNodeHttpServer | undefined;
  let peerServer: MgNodePeerServer | undefined;
  let syncTimer: NodeJS.Timeout | undefined;
  let inFlightSync: Promise<EagerLandedTipSyncResult> | undefined;
  const syncHealth = createSyncHealth();

  try {
    projection = new MgNodeProjectionStore({
      path: projectionPath,
      indexHistory: options.indexHistory,
      archive: options.archive,
      blockMaturityMs: options.blockMaturityMs,
    });

    const softFeedEnabled = options.softFeed?.enabled !== false;
    if (softFeedEnabled) {
      softOverlay = new MgNodeSoftOverlay({
        maxSoftTxs: options.softFeed?.maxSoftTxs,
        maxSoftOutputs: options.softFeed?.maxSoftOutputs,
        maxSoftBytes: options.softFeed?.maxSoftBytes,
      });
    }

    const activeOperatorKey =
      options.softFeed?.activeOperatorKey ??
      options.submit?.activeOperatorKey ??
      (async () => undefined);

    const baseHandlers = projection.handlers();
    const handlers =
      softOverlay === undefined
        ? baseHandlers
        : wrapHandlersWithSoftOverlay(baseHandlers, softOverlay, () =>
            softFeedSubscriber?.resync(),
          );

    // Restore the longest retained suffix of the persisted chain so restarting
    // mg-node resumes without triggering a destructive snapshot re-bootstrap.
    const persisted = projection.persistedChain();
    const initialChain: ReplicaTrackedTip[] = [];
    for (let i = persisted.length - 1; i >= 0; i -= 1) {
      const entry = persisted[i]!;
      try {
        await ledger.store.at(entry.utxosRoot);
        initialChain.push(entry);
      } catch (error) {
        if (error instanceof LedgerNotRetained) break;
        throw error;
      }
    }
    initialChain.reverse();

    const driver = createEagerLandedTipDriver({
      store: ledger.store,
      source: options.source,
      verifyScripts: options.verifyScripts ?? "full",
      ...(initialChain.length > 0 ? { initialChain } : {}),
      handlers,
    });

    const activeSubmitRouter = createMultiOperatorSubmitRouter({
      endpoints: options.submit?.endpoints ?? [],
      activeOperatorKey: options.submit?.activeOperatorKey,
      forwardClientIp: options.submit?.forwardClientIp,
      localAddress: options.submit?.localAddress,
      batching: options.submit?.batching,
      fetch: options.submit?.fetch,
    });
    submitRouter = activeSubmitRouter;

    const sync = (): Promise<EagerLandedTipSyncResult> => {
      if (inFlightSync !== undefined) return inFlightSync;
      inFlightSync = driver
        .sync()
        .then(async (result) => {
          syncHealth.observe(syncOutcome(result));
          if (softOverlay !== undefined) {
            const opKey =
              options.softFeed?.activeOperatorKeySync !== undefined
                ? options.softFeed.activeOperatorKeySync()
                : await activeOperatorKey().catch(() => undefined);
            if (softFeedSubscriber !== undefined) {
              softFeedSubscriber.setActiveOperatorKey(opKey);
            } else {
              softOverlay.onOperatorShiftChanged(opKey);
            }
          }
          return result;
        })
        .finally(() => {
          inFlightSync = undefined;
        });
      return inFlightSync;
    };

    let httpAddress: Readonly<{ host: string; port: number }> | undefined;
    if (options.http !== undefined) {
      httpServer = createMgNodeHttpServer({
        projection,
        softOverlay,
        ledgerStore: ledger.store,
        l1Events: options.l1Events,
        l1SlotConfig: options.l1SlotConfig,
        protocolInfo: options.protocolInfo,
        submitRouter: activeSubmitRouter,
        trustedProxyPeers: options.http.trustedProxyPeers,
        edgePreCheck: options.http.edgePreCheck,
        readiness: options.readiness,
        syncHealth,
      });
      httpAddress = await httpServer.listen(
        options.http.port,
        options.http.host ?? "127.0.0.1",
      );
    }

    if (options.p2p !== undefined) {
      peerServer = await startMgNodePeerServer({
        deploymentFingerprint: options.p2p.deploymentFingerprint,
        listenMultiaddrs: options.p2p.listenMultiaddrs,
        projection,
        ledgerStore: ledger.store,
        ...(softFeedEnabled
          ? {
              gossipsubTopics: [
                softFeedGossipTopic(options.protocolInfo.hubOraclePolicyId),
              ],
            }
          : {}),
      });
    }

    if (softOverlay !== undefined) {
      softFeedSubscriber = await startMgNodeSoftFeedSubscriber({
        hubOraclePolicyId: options.protocolInfo.hubOraclePolicyId,
        peers: options.softFeed?.peers ?? [],
        overlay: softOverlay,
        landedTipHeaderHash: () => projection?.tip()?.headerHash,
        activeOperatorKey,
        activeOperatorKeySync: options.softFeed?.activeOperatorKeySync,
        activeOperatorKeyTtlMs: options.softFeed?.activeOperatorKeyTtlMs,
        maxQueuedMessages: options.softFeed?.maxQueuedMessages,
        existingHost: peerServer?.libp2p,
      });
    }

    if (options.syncIntervalMs !== undefined && options.syncIntervalMs > 0) {
      syncTimer = setInterval(() => {
        void sync().catch(() => undefined);
      }, options.syncIntervalMs);
      syncTimer.unref?.();
    }

    let closed = false;
    return Object.freeze({
      ledger,
      projection,
      driver,
      submitRouter: activeSubmitRouter,
      ...(softOverlay === undefined ? {} : { softOverlay }),
      ...(softFeedSubscriber === undefined ? {} : { softFeedSubscriber }),
      ...(httpServer === undefined ? {} : { httpServer }),
      ...(httpAddress === undefined ? {} : { httpAddress }),
      ...(peerServer === undefined ? {} : { peerServer }),
      sync,
      close: async () => {
        if (closed) return;
        closed = true;
        if (syncTimer !== undefined) clearInterval(syncTimer);
        await inFlightSync?.catch(() => undefined);
        await softFeedSubscriber?.close();
        softOverlay?.clear();
        await httpServer?.close();
        await activeSubmitRouter.close();
        await peerServer?.close();
        projection?.close();
        await ledger.close();
        await closeBlockReplayWorkerPool();
      },
    });
  } catch (error) {
    if (syncTimer !== undefined) clearInterval(syncTimer);
    await softFeedSubscriber?.close().catch(() => undefined);
    softOverlay?.clear();
    await httpServer?.close().catch(() => undefined);
    await submitRouter?.close().catch(() => undefined);
    await peerServer?.close().catch(() => undefined);
    projection?.close();
    await ledger.close().catch(() => undefined);
    throw error;
  }
};
