#!/usr/bin/env node
import { readFileSync } from "node:fs";

import type { DeploymentManifestDa } from "@al-ft/midgard-core/deployment-manifest-identity";
import type { EventProjectionConfig } from "@al-ft/midgard-l1-follower/events";
import type { ReplicaPublicDaPeer } from "@al-ft/midgard-replica";
import type {
  WatcherObservationAuthority,
  WatcherProjectionDeployment,
  WatcherUserEventScripts,
} from "@al-ft/midgard-replica/l1-follower";
import type { Network } from "@lucid-evolution/lucid";

import { MG_NODE_HELP_TEXT, parseMgNodeCliArgs } from "./cli-args.js";
import { parseSequencerEndpointSpec } from "./submit/router.js";

type MgNodeConfigFile = Readonly<{
  deployment: WatcherProjectionDeployment;
  observationAuthority: WatcherObservationAuthority &
    Readonly<{ hubOracleOneShotOutRef: string }>;
  userEventScripts: WatcherUserEventScripts;
  eventProjection?: EventProjectionConfig;
  blueprintHash: string;
  schedulerPolicyId: string;
  network: Network;
  automaticRecoveryMaxDepth: number;
  releaseDepth: number;
  origin: Readonly<{
    slot: number;
    hash: string;
    hubOracleOneShotTxHash: string;
    hubOracleOneShotIndex: number;
  }> | null;
  node: Readonly<{
    binaryPath: string;
    socketPath: string;
    networkMagic: number;
    requestTimeoutMs?: number;
  }>;
  l1SlotConfig: Readonly<{
    zeroTime: number;
    zeroSlot: number;
    slotLength: number;
  }>;
  retention?: Readonly<{
    eventWaitMs: string | number;
    maximumAdmissionRangeMs: string | number;
    maximumProtectionWaitMs: string | number;
    ledgerRetentionMs: string | number;
    maturityMs: string | number;
  }>;
  minFeeA?: string | number;
  minFeeB?: string | number;
  maxSubmitTxCborBytes?: number;
  deploymentFingerprint?: string;
  da?: DeploymentManifestDa;
  celestiaRpcUrl?: string;
  celestiaAuthToken?: string;
  daPeers?: readonly ReplicaPublicDaPeer[];
  snapshotPeers?: readonly ReplicaPublicDaPeer[];
  daRequestTimeoutMs?: number;
  daResponseGeometry?: Readonly<{
    chunkByteLength: number;
    trancheByteLength: number;
    maxTrancheCount: number;
  }>;
  sequencers?: readonly string[];
  p2pListen?: readonly string[];
  softFeed?: boolean;
  softFeedPeers?: readonly string[];
}>;

const runCli = async (argv: readonly string[]): Promise<void> => {
  const opts = parseMgNodeCliArgs(argv);
  if (opts.help) {
    process.stdout.write(MG_NODE_HELP_TEXT);
    return;
  }
  if (opts.configPath === undefined) {
    throw new Error("--config <path> is required to start mg-node");
  }
  const cfg = JSON.parse(
    readFileSync(opts.configPath, "utf8"),
  ) as MgNodeConfigFile;

  const [
    { MIDGARD_CONSENSUS_LIMITS },
    { daDeploymentFingerprintFromHex, daRequestResponseProtocolId },
    { DaLibp2pRetainedDaSource },
    {
      createFollowerReplicaChainSource,
      createWatcherDaReaderFromManifest,
      readActiveOperatorSchedule,
      watcherLedgerSnapshotPeers,
      WatcherPublicDaLibp2pTransport,
    },
    {
      createWatcherFollowerReplaySource,
      createWatcherFollowerUserEvents,
      createWatcherReplayRetention,
      openWatcherFollowerRuntime,
    },
    SDKDa,
    { createFollowerL1EventsReader },
    { startMgNodeRuntime },
  ] = await Promise.all([
    import("@al-ft/midgard-core/consensus-profile"),
    import("@al-ft/midgard-core/da-transport"),
    import("@al-ft/midgard-fault-proofs/transition-trace/fetch"),
    import("@al-ft/midgard-replica"),
    import("@al-ft/midgard-replica/l1-follower"),
    import("@al-ft/midgard-sdk/da"),
    import("./projection/l1-events.js"),
    import("./runtime.js"),
  ]);

  // Validate and construct the Celestia DA reader before opening follower SQLite
  // or libp2p handles so missing/invalid Celestia config fails cleanly without leaks.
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
  const follower = openWatcherFollowerRuntime({
    deployment: {
      ...cfg.deployment,
      followedScripts,
    },
    ...(cfg.eventProjection === undefined
      ? {}
      : { eventProjection: cfg.eventProjection }),
    storePath: `${opts.dataDir}/follower.sqlite`,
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
  const daRequestTimeoutMs = cfg.daRequestTimeoutMs ?? 15_000;
  const deploymentFingerprintHex =
    cfg.deploymentFingerprint === undefined
      ? undefined
      : daDeploymentFingerprintFromHex(cfg.deploymentFingerprint).toString(
          "hex",
        );
  const daAbort = new AbortController();
  let daTransport:
    | InstanceType<typeof WatcherPublicDaLibp2pTransport>
    | undefined;
  if (allDaPeers.length > 0 && deploymentFingerprintHex !== undefined) {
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
    daTransport !== undefined &&
    daPeers.length > 0 &&
    deploymentFingerprintHex !== undefined
      ? (() => {
          const transport = daTransport;
          return [
            new DaLibp2pRetainedDaSource({
              sourceId: "mg-node-libp2p-da",
              deploymentFingerprint: deploymentFingerprintHex,
              peers: daPeers.map((peer) => ({ peerId: peer.peerId })),
              timeoutMs: daRequestTimeoutMs,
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
    daTransport !== undefined &&
    snapshotPeers.length > 0 &&
    deploymentFingerprintHex !== undefined
      ? watcherLedgerSnapshotPeers({
          transport: daTransport,
          peers: snapshotPeers,
          deploymentFingerprint: deploymentFingerprintHex,
          timeoutMs: daRequestTimeoutMs,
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
  const userEvents = createWatcherFollowerUserEvents({
    store: follower.store,
    rawReads: follower.rawReads,
    proofRetention: follower.proofRetention,
    identity,
    scripts: cfg.userEventScripts,
  });
  const retention = createWatcherReplayRetention({
    slotConfig: cfg.l1SlotConfig,
    eventWaitMs: BigInt(cfg.retention?.eventWaitMs ?? 600_000),
    maximumAdmissionRangeMs: BigInt(
      cfg.retention?.maximumAdmissionRangeMs ?? 600_000,
    ),
    maximumProtectionWaitMs: BigInt(
      cfg.retention?.maximumProtectionWaitMs ?? 600_000,
    ),
    ledgerRetentionMs: BigInt(cfg.retention?.ledgerRetentionMs ?? 3_600_000),
    maturityMs: BigInt(cfg.retention?.maturityMs ?? 600_000),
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

  const sequencers = [
    ...opts.sequencers,
    ...(cfg.sequencers ?? []).map(parseSequencerEndpointSpec),
  ];
  const p2pListen = [...opts.p2pListen, ...(cfg.p2pListen ?? [])];
  const softFeedEnabled = opts.softFeed || cfg.softFeed === true;
  const softFeedPeers = [...opts.softFeedPeers, ...(cfg.softFeedPeers ?? [])];
  const activeOperatorKey = async (): Promise<string | undefined> => {
    const schedule = await readActiveOperatorSchedule(
      follower.store,
      cfg.schedulerPolicyId,
    );
    return schedule?.operatorKeyHash ?? undefined;
  };

  const runtime = await startMgNodeRuntime({
    dataDir: opts.dataDir,
    source,
    l1SlotConfig: cfg.l1SlotConfig,
    l1Events: createFollowerL1EventsReader({
      store: follower.store,
      network: cfg.network,
    }),
    verifyScripts: opts.verifyScripts,
    indexHistory: opts.indexHistory,
    archive: opts.archive,
    syncIntervalMs: opts.syncIntervalMs,
    protocolInfo: {
      hubOraclePolicyId: cfg.deployment.hubOracleMint,
      network: cfg.network,
      minFeeA: BigInt(cfg.minFeeA ?? 44),
      minFeeB: BigInt(cfg.minFeeB ?? 155_381),
      maxSubmitTxCborBytes:
        cfg.maxSubmitTxCborBytes ??
        MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
      currentSlot: () => {
        const status = follower.status();
        return status !== null &&
          "tip" in status &&
          status.tip !== undefined &&
          status.tip !== null
          ? status.tip.slot
          : 0;
      },
    },
    readiness: async () => {
      const reasons = await follower.readiness();
      return {
        ready: reasons.length === 0,
        reasons: reasons.map((r) => `${r.reason}: ${r.detail}`),
      };
    },
    http: { host: opts.httpHost, port: opts.httpPort },
    ...(p2pListen.length > 0 && deploymentFingerprintHex !== undefined
      ? {
          p2p: {
            deploymentFingerprint: deploymentFingerprintHex,
            listenMultiaddrs: p2pListen,
          },
        }
      : {}),
    ...(softFeedEnabled
      ? {
          softFeed: {
            enabled: true,
            peers: softFeedPeers,
            activeOperatorKey,
          },
        }
      : {}),
    submit: {
      endpoints: sequencers,
      forwardClientIp: opts.forwardClientIp,
      activeOperatorKey,
    },
  });

  const logSyncError = (error: unknown): void => {
    process.stderr.write(
      `mg-node sync error: ${error instanceof Error ? error.message : String(error)}\n`,
    );
  };
  const unsubFollower = follower.onChange(() => {
    void runtime.sync().catch(logSyncError);
  });
  void runtime.sync().catch(logSyncError);

  process.stdout.write(
    `${JSON.stringify({
      event: "mg_node_started",
      http: runtime.httpAddress,
      peerId: runtime.peerServer?.peerId ?? runtime.softFeedSubscriber?.peerId,
      multiaddrs:
        runtime.peerServer?.multiaddrs ??
        runtime.softFeedSubscriber?.multiaddrs ??
        [],
      softFeed: softFeedEnabled,
    })}\n`,
  );

  const shutdown = async () => {
    unsubFollower();
    daAbort.abort();
    await runtime.close();
    await daTransport?.stop().catch(() => undefined);
    userEvents.close();
    await follower.close();
    process.exit(0);
  };
  process.once("SIGINT", () => void shutdown());
  process.once("SIGTERM", () => void shutdown());
};

runCli(process.argv.slice(2)).catch((error) => {
  process.stderr.write(
    `mg-node error: ${error instanceof Error ? error.message : String(error)}\n`,
  );
  process.exit(1);
});
