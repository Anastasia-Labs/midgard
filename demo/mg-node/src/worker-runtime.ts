import { existsSync } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { Worker } from "node:worker_threads";

import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { LedgerNotRetained } from "@al-ft/midgard-fault-proofs/ledger-store";
import type { EagerLandedTipSyncResult } from "@al-ft/midgard-replica";

import {
  type MgNodeMetricsServer,
  startMgNodeMetricsServer,
} from "./http/metrics-server.js";
import {
  createMgNodeHttpServer,
  type MgNodeHttpServer,
} from "./http/server.js";
import {
  type HistoricalLedgerStore,
  MgNodeProjectionReader,
  openReadOnlyFollowerEventsReader,
} from "./projection/reader.js";
import { MgNodeSoftOverlay } from "./soft-feed/overlay.js";
import {
  type SoftFeedSubscriber,
  startMgNodeSoftFeedSubscriber,
} from "./soft-feed/subscriber.js";
import type { EdgeStatelessPreCheck } from "./submit/edge-precheck.js";
import {
  createMultiOperatorSubmitRouter,
  type SequencerEndpoint,
  type SubmitBatchingOptions,
  type SubmitFetch,
} from "./submit/router.js";
import { createSyncHealth, type MgNodeDispute } from "./sync-health.js";
import type {
  MainToSyncWorkerMessage,
  SyncFollowerSnapshot,
  SyncWorkerInitPayload,
  SyncWorkerToMainMessage,
} from "./sync-worker.protocol.js";

export type MgNodeWorkerRuntimeOptions = Readonly<{
  sync: SyncWorkerInitPayload;
  http: Readonly<{
    host: string;
    port: number;
    /** Listen on this Unix socket instead of `host` and `port`. */
    socketPath?: string;
    trustedProxyPeers?: readonly string[];
    edgePreCheck?: EdgeStatelessPreCheck | false;
  }>;
  submit: Readonly<{
    endpoints: readonly SequencerEndpoint[];
    forwardClientIp: boolean;
    localAddress?: string;
    batching?: boolean | SubmitBatchingOptions;
    fetch?: SubmitFetch;
  }>;
  softFeed?: Readonly<{
    enabled: boolean;
    peers?: readonly string[];
    maxSoftTxs?: number;
    maxSoftOutputs?: number;
    maxSoftBytes?: number;
    maxQueuedMessages?: number;
  }>;
  /** Serves `GET /metrics` here, apart from the public listener. */
  metrics?: Readonly<{ host: string; port: number }>;
  onSyncError?: (message: string) => void;
  /** The node refused a landed block and keeps serving the state before it. */
  onDisputed?: (dispute: MgNodeDispute) => void;
  /** Fatal after startup. The CLI exits so its supervisor can restart both threads. */
  onWorkerExit?: (error: Error) => void;
}>;

export type MgNodeWorkerRuntime = Readonly<{
  httpAddress: Readonly<
    { host: string; port: number } | { socketPath: string }
  >;
  metricsAddress?: Readonly<{ host: string; port: number }>;
  peerId?: string;
  multiaddrs: readonly string[];
  sync(): Promise<EagerLandedTipSyncResult>;
  close(): Promise<void>;
}>;

const resolveSyncWorkerUrl = (): URL => {
  const adjacent = new URL("./sync-worker.js", import.meta.url);
  if (existsSync(fileURLToPath(adjacent))) return adjacent;
  const built = new URL("../dist/sync-worker.js", import.meta.url);
  if (existsSync(fileURLToPath(built))) return built;
  throw new Error(
    "Compiled mg-node sync worker not found; run @al-ft/mg-node build first",
  );
};

/**
 * Starts `mg-node` with full event-loop isolation:
 * - **Sync worker thread**: L1 follower, DA fetching, `replayBlockEvents`,
 *   `ledger.sqlite` + `projection.sqlite` writes, and libp2p peer server.
 * - **Main HTTP thread**: public HTTP RPC (`POST /submit` via persistent
 *   `undici.Pool`, concurrent SQLite WAL read-only `projection.sqlite` and
 *   `follower.sqlite` handles, local `/tx/evaluate`, and the soft feed).
 */
export const startMgNodeWorkerRuntime = async (
  options: MgNodeWorkerRuntimeOptions,
): Promise<MgNodeWorkerRuntime> => {
  const { cfg, dataDir, indexHistory, archive } = options.sync;
  const softFeedEnabled = options.softFeed?.enabled !== false;
  const worker = new Worker(resolveSyncWorkerUrl(), {
    workerData: options.sync,
    execArgv: [],
  });

  type PendingRpc = Readonly<{
    resolve: (value: unknown) => void;
    reject: (error: Error) => void;
  }>;
  const pendingRpcs = new Map<number, PendingRpc>();
  let nextRpcId = 1;
  let workerExited = false;
  let serving = false;
  let closed = false;

  const rejectAllRpcs = (reason: Error): void => {
    for (const entry of pendingRpcs.values()) entry.reject(reason);
    pendingRpcs.clear();
  };

  const rpc = <T>(
    build: (id: number) => MainToSyncWorkerMessage,
  ): Promise<T> => {
    if (workerExited) {
      return Promise.reject(new Error("mg-node sync worker has exited"));
    }
    const id = nextRpcId;
    nextRpcId += 1;
    return new Promise<T>((resolve, reject) => {
      pendingRpcs.set(id, {
        resolve: (value) => resolve(value as T),
        reject,
      });
      worker.postMessage(build(id));
    });
  };

  let followerSnapshot: SyncFollowerSnapshot = {
    currentSlot: 0,
    ready: false,
    reasons: ["initializing: sync worker starting"],
  };
  let projectionReader: MgNodeProjectionReader | undefined;
  let followerEvents:
    | ReturnType<typeof openReadOnlyFollowerEventsReader>
    | undefined;
  let softOverlay: MgNodeSoftOverlay | undefined;
  let softFeedSubscriber: SoftFeedSubscriber | undefined;
  let httpServer: MgNodeHttpServer | undefined;
  let metricsServer: MgNodeMetricsServer | undefined;
  const syncHealth = createSyncHealth({ onDisputed: options.onDisputed });

  const readyInfo = await new Promise<
    Extract<SyncWorkerToMainMessage, { type: "ready" }>
  >((resolve, reject) => {
    let settled = false;
    const onMessage = (msg: SyncWorkerToMainMessage): void => {
      if (msg.type === "ready" && !settled) {
        settled = true;
        followerSnapshot = msg.followerState;
        resolve(msg);
        return;
      }
      if (msg.type === "startupError" && !settled) {
        settled = true;
        reject(new Error(msg.message));
        return;
      }
      if (msg.type === "projectionChanged") {
        projectionReader?.refreshMeta();
        if (softOverlay !== undefined) {
          if (msg.kind === "blockApplied" && msg.headerHash !== undefined) {
            if (
              msg.prevHeaderHash !== undefined &&
              msg.txIds !== undefined &&
              msg.spent !== undefined &&
              msg.producedOutRefs !== undefined
            ) {
              softOverlay.rebaseOnLandedBlock({
                headerHash: msg.headerHash,
                prevHeaderHash: msg.prevHeaderHash,
                txIds: msg.txIds,
                spent: msg.spent,
                producedOutRefs: msg.producedOutRefs,
              });
              softFeedSubscriber?.resync();
            } else {
              softOverlay.onLandedTipChanged(msg.headerHash);
            }
          } else if (msg.kind === "bootstrap" || msg.kind === "rollback") {
            softOverlay.clear();
          }
        }
        return;
      }
      if (msg.type === "followerState") {
        followerSnapshot = msg.snapshot;
        if (softFeedSubscriber !== undefined) {
          softFeedSubscriber.setActiveOperatorKey(
            msg.snapshot.activeOperatorKey,
          );
        } else if (softOverlay !== undefined) {
          softOverlay.onOperatorShiftChanged(msg.snapshot.activeOperatorKey);
        }
        return;
      }
      if (msg.type === "syncOutcome") {
        syncHealth.observe(msg.outcome);
        return;
      }
      if (msg.type === "syncError") {
        options.onSyncError?.(msg.message);
        return;
      }
      if (msg.type === "rpcResult") {
        const pending = pendingRpcs.get(msg.id);
        if (pending === undefined) return;
        pendingRpcs.delete(msg.id);
        if (msg.ok) {
          pending.resolve(msg.value);
        } else {
          pending.reject(
            msg.notRetained === true
              ? new LedgerNotRetained(msg.message)
              : new Error(msg.message),
          );
        }
      }
    };
    const onError = (error: Error): void => {
      workerExited = true;
      followerSnapshot = {
        currentSlot: followerSnapshot.currentSlot,
        ready: false,
        reasons: [`sync_worker_error: ${error.message}`],
      };
      rejectAllRpcs(error);
      if (!settled) {
        settled = true;
        reject(error);
      } else if (!closed) {
        options.onSyncError?.(error.message);
      }
    };
    const onExit = (code: number): void => {
      workerExited = true;
      followerSnapshot = {
        currentSlot: followerSnapshot.currentSlot,
        ready: false,
        reasons: [`sync_worker_exited: worker exited with code ${code}`],
      };
      const err = new Error(`mg-node sync worker exited with code ${code}`);
      rejectAllRpcs(err);
      if (!settled) {
        settled = true;
        reject(err);
      } else if (serving && !closed) {
        void teardown();
        options.onWorkerExit?.(err);
      }
    };
    worker.on("message", onMessage);
    worker.on("error", onError);
    worker.on("exit", onExit);
  });

  const submitRouter = createMultiOperatorSubmitRouter({
    endpoints: options.submit.endpoints,
    forwardClientIp: options.submit.forwardClientIp,
    localAddress: options.submit.localAddress,
    batching: options.submit.batching,
    activeOperatorKey: async () => followerSnapshot.activeOperatorKey,
    activeOperatorCacheTtlMs: 0,
    fetch: options.submit.fetch,
  });

  const teardown = async (): Promise<void> => {
    if (closed) return;
    closed = true;
    await softFeedSubscriber?.close().catch(() => undefined);
    softOverlay?.clear();
    await httpServer?.close().catch(() => undefined);
    await metricsServer?.close().catch(() => undefined);
    await submitRouter.close().catch(() => undefined);
    followerEvents?.close();
    projectionReader?.close();
    if (!workerExited) {
      let timer: NodeJS.Timeout | undefined;
      await Promise.race([
        rpc((id) => ({ type: "shutdown", id })).catch(() => undefined),
        new Promise<void>((resolve) => {
          timer = setTimeout(resolve, 10_000);
          timer.unref?.();
        }),
      ]).finally(() => {
        if (timer !== undefined) clearTimeout(timer);
      });
      if (!workerExited) await worker.terminate();
    }
  };

  try {
    projectionReader = new MgNodeProjectionReader({
      path: join(dataDir, "projection.sqlite"),
      indexHistory: archive || indexHistory,
    });
    followerEvents = openReadOnlyFollowerEventsReader({
      followerPath: join(dataDir, "follower.sqlite"),
      network: cfg.network,
    });
    if (softFeedEnabled) {
      softOverlay = new MgNodeSoftOverlay({
        maxSoftTxs: options.softFeed?.maxSoftTxs,
        maxSoftOutputs: options.softFeed?.maxSoftOutputs,
        maxSoftBytes: options.softFeed?.maxSoftBytes,
      });
    }

    const historicalLedgerStore: HistoricalLedgerStore = Object.freeze({
      at: async (utxosRoot: string) =>
        Object.freeze({
          root: utxosRoot,
          read: async (outRefs: readonly Buffer[]) => {
            const entries = await rpc<[string, string][]>((id) => ({
              type: "readHistoricalLedger",
              id,
              utxosRoot,
              outRefsHex: outRefs.map((ref) => ref.toString("hex")),
            }));
            const map = new Map<string, Readonly<{ output: Buffer }>>();
            for (const [keyHex, outputHex] of entries) {
              map.set(keyHex, { output: Buffer.from(outputHex, "hex") });
            }
            return map;
          },
        }),
    });

    httpServer = createMgNodeHttpServer({
      projection: projectionReader,
      softOverlay,
      ledgerStore: historicalLedgerStore,
      l1Events: followerEvents.l1Events,
      l1SlotConfig: cfg.l1SlotConfig,
      protocolInfo: {
        hubOraclePolicyId: cfg.deployment.hubOracleMint,
        network: cfg.network,
        minFeeA: BigInt(cfg.minFeeA ?? 44),
        minFeeB: BigInt(cfg.minFeeB ?? 155_381),
        maxSubmitTxCborBytes:
          cfg.maxSubmitTxCborBytes ??
          MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
        currentSlot: () => followerSnapshot.currentSlot,
      },
      submitRouter,
      trustedProxyPeers: options.http.trustedProxyPeers,
      edgePreCheck: options.http.edgePreCheck,
      readiness: async () => ({
        ready: followerSnapshot.ready,
        reasons: followerSnapshot.reasons,
      }),
      syncHealth,
    });
    const httpAddress =
      options.http.socketPath === undefined
        ? await httpServer.listen(options.http.port, options.http.host)
        : await httpServer.listenSocket(options.http.socketPath);

    if (softOverlay !== undefined) {
      softFeedSubscriber = await startMgNodeSoftFeedSubscriber({
        hubOraclePolicyId: cfg.deployment.hubOracleMint,
        peers: options.softFeed?.peers ?? [],
        overlay: softOverlay,
        landedTipHeaderHash: () => projectionReader?.tip()?.headerHash,
        activeOperatorKeySync: () => followerSnapshot.activeOperatorKey,
        maxQueuedMessages: options.softFeed?.maxQueuedMessages,
      });
    }

    if (options.metrics !== undefined) {
      metricsServer = await startMgNodeMetricsServer({
        ...options.metrics,
        ready: () =>
          followerSnapshot.ready &&
          syncHealth.notReadyReason() === undefined &&
          projectionReader?.tip() !== undefined,
        syncHealth,
        softOverlay,
      });
    }

    if (workerExited)
      throw new Error("mg-node sync worker exited during startup");
    serving = true;
    return Object.freeze({
      httpAddress,
      ...(metricsServer === undefined
        ? {}
        : { metricsAddress: metricsServer.address }),
      peerId: readyInfo.peerId ?? softFeedSubscriber?.peerId,
      multiaddrs:
        readyInfo.multiaddrs.length > 0
          ? readyInfo.multiaddrs
          : (softFeedSubscriber?.multiaddrs ?? []),
      sync: () =>
        rpc<EagerLandedTipSyncResult>((id) => ({ type: "syncNow", id })),
      close: teardown,
    });
  } catch (error) {
    await teardown();
    throw error;
  }
};
