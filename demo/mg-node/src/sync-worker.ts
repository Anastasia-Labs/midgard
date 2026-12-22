import { mkdirSync } from "node:fs";
import { join } from "node:path";
import { parentPort, workerData } from "node:worker_threads";

import {
  daDeploymentFingerprintFromHex,
  daRequestResponseProtocolId,
} from "@al-ft/midgard-core/da-transport";
import { closeBlockReplayWorkerPool } from "@al-ft/midgard-fault-proofs/block-replay";
import { LedgerNotRetained } from "@al-ft/midgard-fault-proofs/ledger-store";
import { DaBlobRetainedDaSource } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import {
  createFollowerReplicaChainSource,
  createWatcherDaReaderFromManifest,
  type EagerLandedTipSyncResult,
  openReplicaLedgerStore,
  readActiveOperatorSchedule,
  watcherLedgerSnapshotPeers,
  WatcherPublicDaLibp2pTransport,
} from "@al-ft/midgard-replica";
import {
  createWatcherFollowerReplaySource,
  createWatcherFollowerUserEvents,
  createWatcherReplayRetention,
  openWatcherFollowerRuntime,
} from "@al-ft/midgard-replica/l1-follower";
import * as SDKDa from "@al-ft/midgard-sdk/da";

import { createLandedSync, type LandedSync } from "./landed-sync.js";
import {
  type MgNodePeerServer,
  startMgNodePeerServer,
} from "./p2p/peer-server.js";
import { MgNodeProjectionStore } from "./projection/store.js";
import type {
  MainToSyncWorkerMessage,
  SyncFollowerSnapshot,
  SyncWorkerInitPayload,
  SyncWorkerToMainMessage,
} from "./sync-worker.protocol.js";

const port = parentPort;
if (port === null) {
  throw new Error(
    "mg-node sync-worker must run inside a worker_threads Worker",
  );
}

const send = (message: SyncWorkerToMainMessage): void => {
  port.postMessage(message);
};

const errorMessage = (error: unknown): string =>
  error instanceof Error ? error.message : String(error);

const startWorker = async (init: SyncWorkerInitPayload): Promise<void> => {
  const { cfg } = init;

  // Validate Celestia/DA config before opening SQLite or libp2p handles.
  const daReader =
    cfg.da === undefined
      ? undefined
      : createWatcherDaReaderFromManifest({
          da: cfg.da,
          deploymentIdentity: cfg.deployment.hubOracleMint,
          verifierScriptHash:
            cfg.observationAuthority.protocolScriptHashes.daVerifierWithdraw,
          ...(cfg.celestiaRpcUrl === undefined
            ? {}
            : { celestiaRpcUrl: cfg.celestiaRpcUrl }),
          ...(cfg.celestiaAuthToken === undefined
            ? {}
            : { celestiaAuthToken: cfg.celestiaAuthToken }),
        });

  const followedScripts = [
    ...new Set([
      ...(cfg.deployment.followedScripts ?? []),
      cfg.schedulerPolicyId,
    ]),
  ];
  mkdirSync(init.dataDir, { recursive: true });
  const retention = createWatcherReplayRetention({
    slotConfig: cfg.l1SlotConfig,
    eventWaitMs: BigInt(cfg.retention?.eventWaitMs ?? 600_000),
    maximumAdmissionRangeMs:
      cfg.retention?.maximumAdmissionRangeMs === undefined
        ? undefined
        : BigInt(cfg.retention.maximumAdmissionRangeMs),
    maximumProtectionWaitMs: BigInt(
      cfg.retention?.maximumProtectionWaitMs ?? 600_000,
    ),
    ledgerRetentionMs: BigInt(cfg.retention?.ledgerRetentionMs ?? 3_600_000),
    maturityMs: BigInt(cfg.retention?.maturityMs ?? 600_000),
  });
  const follower = openWatcherFollowerRuntime({
    deployment: { ...cfg.deployment, followedScripts },
    ...(cfg.eventProjection === undefined
      ? {}
      : { eventProjection: cfg.eventProjection }),
    replayPruneFloor: retention.floor,
    storePath: join(init.dataDir, "follower.sqlite"),
    automaticRecoveryMaxDepth: cfg.automaticRecoveryMaxDepth,
    origin:
      cfg.origin === null
        ? null
        : {
            origin: {
              slot: cfg.origin.slot,
              hash: Buffer.from(cfg.origin.hash, "hex"),
            },
            hubOracleOneShot: {
              txHash: Buffer.from(cfg.origin.hubOracleOneShotTxHash, "hex"),
              index: cfg.origin.hubOracleOneShotIndex,
            },
          },
    node: {
      ...cfg.node,
      requestTimeoutMs: cfg.node.requestTimeoutMs ?? 15_000,
    },
  });

  const daPeers = cfg.daPeers ?? [];
  const snapshotPeers = cfg.snapshotPeers ?? [];
  const allDaPeers = [
    ...new Map(
      [...daPeers, ...snapshotPeers].map((peer) => [peer.peerId, peer]),
    ).values(),
  ];
  const deploymentFingerprintHex = daDeploymentFingerprintFromHex(
    cfg.deployment.hubOracleMint,
  ).toString("hex");
  const daAbort = new AbortController();
  let daTransport:
    | InstanceType<typeof WatcherPublicDaLibp2pTransport>
    | undefined;
  let userEvents:
    | ReturnType<typeof createWatcherFollowerUserEvents>
    | undefined;
  let ledger: ReturnType<typeof openReplicaLedgerStore> | undefined;
  let projection: MgNodeProjectionStore | undefined;
  let peerServer: MgNodePeerServer | undefined;
  let syncTimer: NodeJS.Timeout | undefined;
  let unsubFollower: (() => void) | undefined;
  let landedSync: LandedSync | undefined;
  let closed = false;

  const cleanup = async (): Promise<void> => {
    if (closed) return;
    closed = true;
    unsubFollower?.();
    if (syncTimer !== undefined) clearInterval(syncTimer);
    daAbort.abort();
    await landedSync?.idle();
    await peerServer?.close().catch(() => undefined);
    projection?.close();
    await ledger?.close().catch(() => undefined);
    await closeBlockReplayWorkerPool().catch(() => undefined);
    await daTransport?.stop().catch(() => undefined);
    userEvents?.close();
    await follower.close().catch(() => undefined);
  };

  try {
    if (allDaPeers.length > 0) {
      daTransport = new WatcherPublicDaLibp2pTransport();
      await daTransport.start(daAbort.signal);
    }
    const daAdmission = {
      watcherConfig: { targetNetwork: cfg.network, da: { peers: allDaPeers } },
      deploymentIdentity: {
        network: cfg.network,
        hubOraclePolicyId: cfg.deployment.hubOracleMint,
      },
    };
    const daPeerById = new Map(daPeers.map((peer) => [peer.peerId, peer]));
    const retainedDaSources =
      daTransport !== undefined && daPeers.length > 0
        ? (() => {
            const transport = daTransport;
            return [
              new DaBlobRetainedDaSource({
                sourceId: "mg-node-libp2p-da",
                deploymentFingerprint: deploymentFingerprintHex,
                peers: daPeers.map((peer) => ({ peerId: peer.peerId })),
                timeoutMs: cfg.daRequestTimeoutMs,
                transport: {
                  request: async (args) => {
                    const peer = daPeerById.get(args.peer.peerId);
                    if (peer === undefined) {
                      throw new Error(`Unknown DA peer ${args.peer.peerId}`);
                    }
                    return transport.request({
                      peerIdentity: peer.identity,
                      peerId: peer.peerId,
                      multiaddr: peer.multiaddr,
                      protocol: args.protocol,
                      protocolId: daRequestResponseProtocolId(
                        deploymentFingerprintHex,
                        args.protocol,
                      ),
                      requestCbor: args.payload,
                      timeoutMs: args.timeoutMs,
                      signal: AbortSignal.any([
                        daAbort.signal,
                        args.signal,
                        AbortSignal.timeout(args.timeoutMs),
                      ]),
                      admission: daAdmission,
                    });
                  },
                },
              }),
            ];
          })()
        : [];
    const snapshotPeerSources =
      daTransport !== undefined && snapshotPeers.length > 0
        ? watcherLedgerSnapshotPeers({
            transport: daTransport,
            peers: snapshotPeers,
            deploymentFingerprint: deploymentFingerprintHex,
            timeoutMs: cfg.daRequestTimeoutMs ?? 15_000,
            signal: daAbort.signal,
            admission: daAdmission,
          })
        : [];
    const availabilityAuthority =
      daReader !== undefined
        ? undefined
        : (() => {
            const responseGeometry = SDKDa.availabilityResponseGeometry(
              cfg.daResponseGeometry ??
                SDKDa.DA_AVAILABILITY_RESPONSE_GEOMETRY_MEASUREMENT_CANDIDATE,
            );
            return () => ({
              deploymentIdentity: cfg.deployment.hubOracleMint,
              responseGeometry,
            });
          })();

    const identity = {
      hubOraclePolicyId: cfg.deployment.hubOracleMint,
      blueprintHash: cfg.blueprintHash,
      network: cfg.network,
    };
    userEvents = createWatcherFollowerUserEvents({
      store: follower.store,
      rawReads: follower.rawReads,
      proofRetention: follower.proofRetention,
      identity,
      scripts: cfg.userEventScripts,
    });
    const replaySource = createWatcherFollowerReplaySource({
      store: follower.store,
      userEvents,
      identity,
      scripts: cfg.userEventScripts,
      retention,
      minimumCheckpointDepth: Math.max(2, cfg.automaticRecoveryMaxDepth),
      observationAuthority: cfg.observationAuthority,
    });
    const source = createFollowerReplicaChainSource({
      store: follower.store,
      replaySource,
      l1SlotConfig: cfg.l1SlotConfig,
      releaseDepth: cfg.releaseDepth,
      securityParameter: cfg.automaticRecoveryMaxDepth,
      ...(daReader === undefined ? {} : { daReader }),
      daSources: () => retainedDaSources,
      ...(availabilityAuthority === undefined ? {} : { availabilityAuthority }),
      ...(snapshotPeerSources.length > 0
        ? { snapshotPeers: () => snapshotPeerSources }
        : {}),
    });

    ledger = openReplicaLedgerStore({
      path: join(init.dataDir, "ledger.sqlite"),
    });
    projection = new MgNodeProjectionStore({
      path: join(init.dataDir, "projection.sqlite"),
      indexHistory: init.indexHistory,
      archive: init.archive,
      blockMaturityMs: Number(cfg.retention?.maturityMs ?? 600_000),
    });

    let lastReady = false;
    const landed = await createLandedSync({
      store: ledger.store,
      projection,
      source,
      verifyScripts: init.verifyScripts,
      softFeedEnabled: init.softFeedEnabled !== false,
      followerReady: () => lastReady,
      emit: (message) => {
        if (!closed) send(message);
      },
    });
    landedSync = landed;

    if (init.p2pListen.length > 0) {
      peerServer = await startMgNodePeerServer({
        deploymentFingerprint: deploymentFingerprintHex,
        listenMultiaddrs: init.p2pListen,
        projection,
        ledgerStore: ledger.store,
      });
    }

    const readFollowerSnapshot = async (): Promise<SyncFollowerSnapshot> => {
      const status = follower.status();
      const currentSlot =
        status !== null &&
        "tip" in status &&
        status.tip !== undefined &&
        status.tip !== null
          ? status.tip.slot
          : 0;
      const readinessReasons = await follower.readiness().catch(() => [
        {
          reason: "follower_readiness_error",
          detail: "failed to read follower readiness",
        },
      ]);
      const schedule = await readActiveOperatorSchedule(
        follower.store,
        cfg.schedulerPolicyId,
      ).catch(() => null);
      return {
        currentSlot,
        reasons: readinessReasons.map((r) => `${r.reason}: ${r.detail}`),
        ...(schedule?.operatorKeyHash == null
          ? {}
          : { activeOperatorKey: schedule.operatorKeyHash }),
      };
    };

    let lastPublishedJson = "";
    const publishFollowerState = async (): Promise<SyncFollowerSnapshot> => {
      const snapshot = await readFollowerSnapshot();
      lastReady = snapshot.reasons.length === 0;
      const serialized = JSON.stringify(snapshot);
      if (!closed && serialized !== lastPublishedJson) {
        lastPublishedJson = serialized;
        send({ type: "followerState", snapshot });
      }
      return snapshot;
    };

    const triggerSync = (): Promise<EagerLandedTipSyncResult> =>
      landed.sync().finally(() => {
        if (!closed && !lastReady) {
          void publishFollowerState().catch(() => undefined);
        }
      });

    const runSyncSafe = (): void => {
      if (closed) return;
      void triggerSync().catch((error: unknown) => {
        if (!closed) send({ type: "syncError", message: errorMessage(error) });
      });
    };

    const initialFollowerState = await readFollowerSnapshot();
    lastReady = initialFollowerState.reasons.length === 0;
    lastPublishedJson = JSON.stringify(initialFollowerState);

    port.on("message", (msg: MainToSyncWorkerMessage) => {
      void (async () => {
        try {
          if (msg.type === "readHistoricalLedger") {
            const target = await ledger!.store.at(msg.utxosRoot);
            const map = await target.read(
              msg.outRefsHex.map((hex) => Buffer.from(hex, "hex")),
            );
            const entries: [string, string][] = [];
            for (const [key, value] of map) {
              if (value?.output !== undefined) {
                entries.push([key, value.output.toString("hex")]);
              }
            }
            send({ type: "rpcResult", id: msg.id, ok: true, value: entries });
            return;
          }
          if (msg.type === "syncNow") {
            const result = await triggerSync();
            send({ type: "rpcResult", id: msg.id, ok: true, value: result });
            return;
          }
          if (msg.type === "shutdown") {
            await cleanup();
            send({ type: "rpcResult", id: msg.id, ok: true, value: null });
            port.close();
          }
        } catch (error) {
          send({
            type: "rpcResult",
            id: msg.id,
            ok: false,
            message: errorMessage(error),
            notRetained: error instanceof LedgerNotRetained,
          });
        }
      })();
    });

    unsubFollower = follower.onChange(() => {
      void publishFollowerState().catch(() => undefined);
      runSyncSafe();
    });

    if (init.syncIntervalMs > 0) {
      syncTimer = setInterval(runSyncSafe, init.syncIntervalMs);
      syncTimer.unref?.();
    }

    send({
      type: "ready",
      ...(peerServer?.peerId === undefined
        ? {}
        : { peerId: peerServer.peerId }),
      multiaddrs: peerServer?.multiaddrs ?? [],
      followerState: initialFollowerState,
    });
    runSyncSafe();
  } catch (error) {
    await cleanup();
    send({ type: "startupError", message: errorMessage(error) });
    port.close();
  }
};

void startWorker(workerData as SyncWorkerInitPayload);
