#!/usr/bin/env node
import { readFileSync } from "node:fs";

import { MG_NODE_HELP_TEXT, parseMgNodeCliArgs } from "./cli-args.js";
import { parseMgNodeTrustedProxyPeers } from "./http/client-ip.js";
import {
  buildMgNodeConfigFromManifest,
  type MgNodeConfigFile,
} from "./manifest-config.js";
import { startSoftFeedRelay } from "./soft-feed/relay.js";
import { parseSequencerEndpointSpec } from "./submit/router.js";
import { startMgNodeWorkerRuntime } from "./worker-runtime.js";

const runCli = async (argv: readonly string[]): Promise<void> => {
  const opts = parseMgNodeCliArgs(argv);
  if (opts.help) {
    process.stdout.write(MG_NODE_HELP_TEXT);
    return;
  }
  if (opts.softFeedRelay) {
    let policyId = opts.hubOraclePolicyId;
    if (policyId === undefined && opts.manifestPath !== undefined) {
      const raw = JSON.parse(readFileSync(opts.manifestPath, "utf8")) as {
        contracts?: Record<string, { scriptHash?: string }>;
      };
      policyId = raw.contracts?.hub_oracle_mint?.scriptHash;
    } else if (policyId === undefined && opts.configPath !== undefined) {
      const cfg = JSON.parse(
        readFileSync(opts.configPath, "utf8"),
      ) as MgNodeConfigFile;
      policyId = cfg.deployment.hubOracleMint;
    }
    if (policyId === undefined) {
      throw new Error(
        "--soft-feed-relay requires --hub-oracle-policy-id, --manifest, or --config",
      );
    }
    const listenMultiaddrs =
      opts.softFeedRelayListen.length > 0
        ? opts.softFeedRelayListen
        : opts.p2pListen.length > 0
          ? opts.p2pListen
          : ["/ip4/0.0.0.0/tcp/39010"];
    const relay = await startSoftFeedRelay({
      hubOraclePolicyId: policyId,
      listenMultiaddrs,
      upstreamPeers: opts.softFeedPeers,
    });
    process.stdout.write(
      `${JSON.stringify({
        event: "mg_node_soft_feed_relay_started",
        topic: relay.topic,
        peerId: relay.peerId,
        multiaddrs: relay.multiaddrs,
      })}\n`,
    );
    const shutdownRelay = async () => {
      await relay.close();
      process.exit(0);
    };
    process.once("SIGINT", () => void shutdownRelay());
    process.once("SIGTERM", () => void shutdownRelay());
    return;
  }
  if (opts.configPath !== undefined && opts.manifestPath !== undefined) {
    throw new Error(
      "Pass either --manifest <path> or --config <path>, not both",
    );
  }
  let cfg: MgNodeConfigFile;
  if (opts.manifestPath !== undefined) {
    cfg = buildMgNodeConfigFromManifest({
      manifestPath: opts.manifestPath,
      ...(opts.daManifestPath === undefined
        ? {}
        : { daManifestPath: opts.daManifestPath }),
      daPeers: opts.daPeers,
      ...(opts.nodeSocketPath === undefined
        ? {}
        : { nodeSocketPath: opts.nodeSocketPath }),
      ...(opts.nodeConfigPath === undefined
        ? {}
        : { nodeConfigPath: opts.nodeConfigPath }),
      ...(opts.transportBinaryPath === undefined
        ? {}
        : { transportBinaryPath: opts.transportBinaryPath }),
      ...(opts.networkMagic === undefined
        ? {}
        : { networkMagic: opts.networkMagic }),
      ...(opts.l1Origin === undefined ? {} : { l1Origin: opts.l1Origin }),
      ...(opts.celestiaRpcUrl === undefined
        ? {}
        : { celestiaRpcUrl: opts.celestiaRpcUrl }),
      ...(opts.celestiaAuthToken === undefined
        ? {}
        : { celestiaAuthToken: opts.celestiaAuthToken }),
      ...(opts.minFeeA === undefined ? {} : { minFeeA: opts.minFeeA }),
      ...(opts.minFeeB === undefined ? {} : { minFeeB: opts.minFeeB }),
    });
  } else if (opts.configPath !== undefined) {
    cfg = JSON.parse(readFileSync(opts.configPath, "utf8")) as MgNodeConfigFile;
  } else {
    throw new Error(
      "--manifest <path> or --config <path> is required to start mg-node",
    );
  }

  const sequencers = [
    ...opts.sequencers,
    ...(cfg.sequencers ?? []).map(parseSequencerEndpointSpec),
  ];
  const p2pListen = [...opts.p2pListen, ...(cfg.p2pListen ?? [])];
  const softFeedEnabled = opts.softFeed || cfg.softFeed === true;
  const softFeedPeers = [...opts.softFeedPeers, ...(cfg.softFeedPeers ?? [])];
  const forwardClientIp = opts.forwardClientIp || cfg.forwardClientIp === true;
  const submitLocalAddress = opts.submitLocalAddress ?? cfg.submitLocalAddress;
  const submitBatchEnabled =
    opts.submitBatchEnabled && cfg.submitBatchEnabled !== false;
  const submitBatchWindowMs =
    opts.submitBatchWindowMs ?? cfg.submitBatchWindowMs;
  const submitBatchMaxTxs = opts.submitBatchMaxTxs ?? cfg.submitBatchMaxTxs;
  const trustedProxyPeers = parseMgNodeTrustedProxyPeers([
    ...(cfg.trustedProxyPeers ?? []),
    ...(process.env.MG_NODE_TRUSTED_PROXY_PEERS === undefined
      ? []
      : [process.env.MG_NODE_TRUSTED_PROXY_PEERS]),
    ...opts.trustedProxyPeers,
  ]);

  const runtime = await startMgNodeWorkerRuntime({
    sync: {
      cfg,
      dataDir: opts.dataDir,
      verifyScripts: opts.verifyScripts,
      indexHistory: opts.indexHistory,
      archive: opts.archive,
      p2pListen,
      syncIntervalMs: opts.syncIntervalMs,
      softFeedEnabled,
    },
    http: {
      host: opts.httpHost,
      port: opts.httpPort,
      trustedProxyPeers,
    },
    submit: {
      endpoints: sequencers,
      forwardClientIp,
      ...(submitLocalAddress === undefined
        ? {}
        : { localAddress: submitLocalAddress }),
      batching: submitBatchEnabled
        ? {
            enabled: true,
            ...(submitBatchWindowMs === undefined
              ? {}
              : { flushWindowMs: submitBatchWindowMs }),
            ...(submitBatchMaxTxs === undefined
              ? {}
              : { maxBatchTxs: submitBatchMaxTxs }),
          }
        : false,
    },
    softFeed: {
      enabled: softFeedEnabled,
      peers: softFeedPeers,
      ...((opts.softFeedMaxTxs ?? cfg.softFeedMaxTxs) === undefined
        ? {}
        : { maxSoftTxs: opts.softFeedMaxTxs ?? cfg.softFeedMaxTxs }),
      ...((opts.softFeedMaxOutputs ?? cfg.softFeedMaxOutputs) === undefined
        ? {}
        : {
            maxSoftOutputs: opts.softFeedMaxOutputs ?? cfg.softFeedMaxOutputs,
          }),
      ...((opts.softFeedMaxBytes ?? cfg.softFeedMaxBytes) === undefined
        ? {}
        : { maxSoftBytes: opts.softFeedMaxBytes ?? cfg.softFeedMaxBytes }),
    },
    onSyncError: (message) => {
      process.stderr.write(`mg-node sync error: ${message}\n`);
    },
  });

  process.stdout.write(
    `${JSON.stringify({
      event: "mg_node_started",
      http: runtime.httpAddress,
      peerId: runtime.peerId,
      multiaddrs: runtime.multiaddrs,
      softFeed: softFeedEnabled,
    })}\n`,
  );

  const shutdown = async () => {
    await runtime.close();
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
