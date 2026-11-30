import { mkdirSync } from "node:fs";
import { join } from "node:path";

import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { softFeedGossipTopic } from "@al-ft/midgard-core/soft-feed";
import {
  createEagerLandedTipDriver,
  type EagerLandedTipDriver,
  type EagerLandedTipHandlers,
  type EagerLandedTipSyncResult,
  openReplicaLedgerStore,
  type ReplicaChainSource,
  type ReplicaLedgerStore,
  type ReplicaScriptVerificationMode,
} from "@al-ft/midgard-replica";
import type { PhaseBConfig } from "@al-ft/midgard-validation/types";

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
import {
  MgNodeSoftOverlay,
  type SoftFeedApplyResult,
} from "./soft-feed/overlay.js";
import {
  type SoftFeedSubscriber,
  startMgNodeSoftFeedSubscriber,
} from "./soft-feed/subscriber.js";
import {
  createMultiOperatorSubmitRouter,
  type MultiOperatorSubmitRouter,
  type SequencerEndpoint,
  type SubmitFetch,
} from "./submit/router.js";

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
  txRetentionBlocks?: number;
  retainDaPayloads?: boolean;
  retainedDaPayloadBlocks?: number;
  disableNativeMpf?: boolean;
  http?: Readonly<{ host?: string; port: number }>;
  p2p?: Readonly<{
    deploymentFingerprint: string;
    listenMultiaddrs: readonly string[];
  }>;
  softFeed?: Readonly<{
    enabled: boolean;
    peers?: readonly string[];
    activeOperatorKey?: () => Promise<string | undefined>;
    listenMultiaddrs?: readonly string[];
    onBatchResult?: (result: SoftFeedApplyResult) => void;
  }>;
  submit?: Readonly<{
    endpoints: readonly SequencerEndpoint[];
    activeOperatorKey?: () => Promise<string | undefined>;
    forwardClientIp?: boolean;
    requestTimeoutMs?: number;
    fetch?: SubmitFetch;
  }>;
  maxEvaluateConcurrency?: number;
  evaluateCekVerdict?: NonNullable<PhaseBConfig["evaluateCekVerdict"]>;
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
): EagerLandedTipHandlers =>
  Object.freeze({
    onSnapshotBootstrapped: async (event) => {
      await base.onSnapshotBootstrapped?.(event);
      softOverlay.clear();
    },
    onBlockApplied: async (block) => {
      await base.onBlockApplied?.(block);
      softOverlay.onLandedTipChanged(block.headerHash);
    },
    onRollback: async (event) => {
      await base.onRollback?.(event);
      softOverlay.clear();
    },
    onHeadLevelsChanged: base.onHeadLevelsChanged,
  });

/**
 * Starts a complete keyless `mg-node` instance composing `@al-ft/midgard-replica`,
 * native Rust MPF `LedgerStore`, rollback-safe SQLite read projection, optional
 * ephemeral `--soft-feed` overlay over libp2p GossipSub, public HTTP RPC (+ local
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

  const ledger = openReplicaLedgerStore({
    path: ledgerPath,
    disableNative: options.disableNativeMpf,
  });
  let projection: MgNodeProjectionStore | undefined;
  let softOverlay: MgNodeSoftOverlay | undefined;
  let softFeedSubscriber: SoftFeedSubscriber | undefined;
  let httpServer: MgNodeHttpServer | undefined;
  let peerServer: MgNodePeerServer | undefined;
  let syncTimer: NodeJS.Timeout | undefined;
  let inFlightSync: Promise<EagerLandedTipSyncResult> | undefined;

  try {
    projection = new MgNodeProjectionStore({
      path: projectionPath,
      indexHistory: options.indexHistory,
      archive: options.archive,
      txRetentionBlocks: options.txRetentionBlocks,
      retainDaPayloads: options.retainDaPayloads,
      retainedDaPayloadBlocks: options.retainedDaPayloadBlocks,
    });

    const softFeedEnabled = options.softFeed?.enabled === true;
    if (softFeedEnabled) {
      softOverlay = new MgNodeSoftOverlay();
    }

    const activeOperatorKey =
      options.softFeed?.activeOperatorKey ??
      options.submit?.activeOperatorKey ??
      (async () => undefined);

    const baseHandlers = projection.handlers();
    const handlers =
      softOverlay === undefined
        ? baseHandlers
        : wrapHandlersWithSoftOverlay(baseHandlers, softOverlay);

    const driver = createEagerLandedTipDriver({
      store: ledger.store,
      source: options.source,
      verifyScripts: options.verifyScripts ?? "full",
      handlers,
    });

    const submitRouter = createMultiOperatorSubmitRouter({
      endpoints: options.submit?.endpoints ?? [],
      activeOperatorKey: options.submit?.activeOperatorKey,
      forwardClientIp: options.submit?.forwardClientIp,
      requestTimeoutMs: options.submit?.requestTimeoutMs,
      fetch: options.submit?.fetch,
    });

    const sync = (): Promise<EagerLandedTipSyncResult> => {
      if (inFlightSync !== undefined) return inFlightSync;
      inFlightSync = driver
        .sync()
        .then(async (result) => {
          if (softOverlay !== undefined) {
            softOverlay.onLandedTipChanged(projection?.tip()?.headerHash);
            const opKey = await activeOperatorKey().catch(() => undefined);
            softOverlay.onOperatorShiftChanged(opKey);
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
        submitRouter,
        readiness: options.readiness,
        maxEvaluateConcurrency: options.maxEvaluateConcurrency,
        evaluateCekVerdict: options.evaluateCekVerdict,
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

    if (softFeedEnabled && softOverlay !== undefined) {
      softFeedSubscriber = await startMgNodeSoftFeedSubscriber({
        hubOraclePolicyId: options.protocolInfo.hubOraclePolicyId,
        peers: options.softFeed?.peers ?? [],
        overlay: softOverlay,
        landedTipHeaderHash: () => projection?.tip()?.headerHash,
        activeOperatorKey,
        existingHost: peerServer?.libp2p,
        listenMultiaddrs: options.softFeed?.listenMultiaddrs,
        onBatchResult: options.softFeed?.onBatchResult,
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
      submitRouter,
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
        await peerServer?.close();
        projection?.close();
        await ledger.close();
      },
    });
  } catch (error) {
    if (syncTimer !== undefined) clearInterval(syncTimer);
    await softFeedSubscriber?.close().catch(() => undefined);
    softOverlay?.clear();
    await httpServer?.close().catch(() => undefined);
    await peerServer?.close().catch(() => undefined);
    projection?.close();
    await ledger.close().catch(() => undefined);
    throw error;
  }
};
