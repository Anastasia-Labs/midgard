#!/usr/bin/env node
import { readFileSync } from "node:fs";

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
    { daDeploymentFingerprintFromHex },
    {
      createFollowerReplicaChainSource,
      readActiveOperatorSchedule,
      WatcherPublicDaLibp2pTransport,
    },
    {
      createWatcherFollowerReplaySource,
      createWatcherFollowerUserEvents,
      createWatcherReplayRetention,
      openWatcherFollowerRuntime,
    },
    { createFollowerL1EventsReader },
    { startMgNodeRuntime },
  ] = await Promise.all([
    import("@al-ft/midgard-core/consensus-profile"),
    import("@al-ft/midgard-core/da-transport"),
    import("@al-ft/midgard-replica"),
    import("@al-ft/midgard-replica/l1-follower"),
    import("./projection/l1-events.js"),
    import("./runtime.js"),
  ]);

  const follower = openWatcherFollowerRuntime({
    deployment: cfg.deployment,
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

  const daTransport = new WatcherPublicDaLibp2pTransport();
  await daTransport.start();

  const identity = {
    hubOraclePolicyId: cfg.deployment.hubOracleMint,
    blueprintHash: cfg.blueprintHash,
    network: cfg.network as "Mainnet" | "Preprod" | "Preview",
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
    daSources: () => [],
    availabilityAuthority: () => {
      throw new Error("DA availability authority requires committee manifest");
    },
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
    ...(p2pListen.length > 0 && cfg.deploymentFingerprint !== undefined
      ? {
          p2p: {
            deploymentFingerprint: daDeploymentFingerprintFromHex(
              cfg.deploymentFingerprint,
            ).toString("hex"),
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

  const shutdown = async () => {
    await runtime.close();
    userEvents.close();
    await daTransport.stop();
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
