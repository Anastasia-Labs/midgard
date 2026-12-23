#!/usr/bin/env node
import { randomBytes } from "node:crypto";
import {
  existsSync,
  mkdirSync,
  readFileSync,
  realpathSync,
  writeFileSync,
} from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { identityFromSeedHex } from "@al-ft/midgard-core/da-libp2p-identity";

import {
  MG_NODE_HELP_TEXT,
  type MgNodeCliOptions,
  parseMgNodeCliArgs,
} from "./cli-args.js";
import { parseMgNodeTrustedProxyPeers } from "./http/client-ip.js";
import {
  buildMgNodeConfigFromManifest,
  type MgNodeConfigFile,
} from "./manifest-config.js";
import {
  type SoftFeedRelay,
  type SoftFeedRelayOptions,
  startSoftFeedRelay,
} from "./soft-feed/relay.js";
import { parseSequencerEndpointSpec } from "./submit/router.js";
import {
  type MgNodeWorkerRuntime,
  startMgNodeWorkerRuntime,
} from "./worker-runtime.js";

const OPERATOR_KEY_HASH_RE = /^[0-9a-f]{56}$/iu;

const formatConfigValue = (value: unknown): string =>
  typeof value === "object" && value !== null
    ? JSON.stringify(value)
    : String(
        value as string | number | boolean | bigint | symbol | null | undefined,
      );

const validateOptionalConfigInt = (
  value: unknown,
  field: string,
  min: number,
  max?: number,
): number | undefined => {
  if (value === undefined) return undefined;
  if (
    typeof value !== "number" ||
    !Number.isSafeInteger(value) ||
    value < min ||
    (max !== undefined && value > max)
  ) {
    const range =
      max === undefined
        ? `>= ${min.toString()}`
        : `[${min.toString()}, ${max.toString()}]`;
    throw new Error(
      `Invalid config field ${field}: expected safe integer ${range}, got ${formatConfigValue(value)}`,
    );
  }
  return value;
};

const parseConfigOperatorAllowlist = (value: unknown): readonly string[] => {
  if (value === undefined) return [];
  if (!Array.isArray(value)) {
    throw new Error(
      "Invalid config field softFeedRelayAllowedOperators: expected array of 56-hex operator key hashes",
    );
  }
  return value.map((entry) => {
    if (typeof entry !== "string" || !OPERATOR_KEY_HASH_RE.test(entry.trim())) {
      throw new Error(
        `Invalid config field softFeedRelayAllowedOperators entry (expected 56-hex operator vkh): ${formatConfigValue(entry)}`,
      );
    }
    return entry.trim().toLowerCase();
  });
};

export const validateMgNodeConfigNumerics = (
  cfg: MgNodeConfigFile,
): Readonly<{
  softFeedMaxTxs?: number;
  softFeedMaxOutputs?: number;
  softFeedMaxBytes?: number;
  submitBatchWindowMs?: number;
  submitBatchMaxTxs?: number;
}> => {
  validateOptionalConfigInt(
    cfg.maxSubmitTxCborBytes,
    "maxSubmitTxCborBytes",
    1,
    MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
  );
  const softFeedMaxTxs = validateOptionalConfigInt(
    cfg.softFeedMaxTxs,
    "softFeedMaxTxs",
    1,
  );
  const softFeedMaxOutputs = validateOptionalConfigInt(
    cfg.softFeedMaxOutputs,
    "softFeedMaxOutputs",
    1,
  );
  const softFeedMaxBytes = validateOptionalConfigInt(
    cfg.softFeedMaxBytes,
    "softFeedMaxBytes",
    1,
  );
  const submitBatchWindowMs = validateOptionalConfigInt(
    cfg.submitBatchWindowMs,
    "submitBatchWindowMs",
    0,
    1_000,
  );
  const submitBatchMaxTxs = validateOptionalConfigInt(
    cfg.submitBatchMaxTxs,
    "submitBatchMaxTxs",
    1,
    512,
  );
  return {
    ...(softFeedMaxTxs === undefined ? {} : { softFeedMaxTxs }),
    ...(softFeedMaxOutputs === undefined ? {} : { softFeedMaxOutputs }),
    ...(softFeedMaxBytes === undefined ? {} : { softFeedMaxBytes }),
    ...(submitBatchWindowMs === undefined ? {} : { submitBatchWindowMs }),
    ...(submitBatchMaxTxs === undefined ? {} : { submitBatchMaxTxs }),
  };
};

// Peers dial the relay by ID. Give each data directory its own transport
// identity, independent of the operator and DA signing keys.
const relayIdentity = async (dataDir: string) => {
  const path = join(dataDir, "soft-feed-relay.seed");
  if (!existsSync(path)) {
    mkdirSync(dataDir, { recursive: true });
    writeFileSync(path, randomBytes(32), { flag: "wx", mode: 0o600 });
  }
  return identityFromSeedHex(readFileSync(path).toString("hex"));
};

/**
 * The soft feed is on unless `--no-soft-feed` or the config's
 * `softFeed: false` turns it off.
 */
export const mgNodeSoftFeedEnabled = (
  opts: Pick<MgNodeCliOptions, "softFeed">,
  cfg: Pick<MgNodeConfigFile, "softFeed">,
): boolean => opts.softFeed && cfg.softFeed !== false;

export const resolveSoftFeedRelayStartOptions = (
  opts: MgNodeCliOptions,
): SoftFeedRelayOptions => {
  let policyId = opts.hubOraclePolicyId;
  let configAllowedOperators: readonly string[] = [];
  let parsedConfig: MgNodeConfigFile | undefined;
  if (opts.configPath !== undefined) {
    parsedConfig = JSON.parse(
      readFileSync(opts.configPath, "utf8"),
    ) as MgNodeConfigFile;
    configAllowedOperators = parseConfigOperatorAllowlist(
      parsedConfig.softFeedRelayAllowedOperators,
    );
  }
  if (policyId === undefined && opts.manifestPath !== undefined) {
    const raw = JSON.parse(readFileSync(opts.manifestPath, "utf8")) as {
      contracts?: Record<string, { scriptHash?: string }>;
    };
    policyId = raw.contracts?.hubOracleMint?.scriptHash;
  } else if (policyId === undefined && parsedConfig !== undefined) {
    policyId = parsedConfig.deployment?.hubOracleMint;
  }
  if (policyId === undefined) {
    throw new Error(
      "--soft-feed-relay requires --hub-oracle-policy-id, --manifest, or --config",
    );
  }
  const allowedOperatorKeys = [
    ...new Set([
      ...opts.softFeedRelayAllowedOperators,
      ...configAllowedOperators,
    ]),
  ];
  if (allowedOperatorKeys.length === 0) {
    throw new Error(
      "--soft-feed-relay requires at least one --soft-feed-relay-allowed-operator <56-hex-vkh> (or softFeedRelayAllowedOperators in --config)",
    );
  }
  const listenMultiaddrs =
    opts.softFeedRelayListen.length > 0
      ? opts.softFeedRelayListen
      : opts.p2pListen.length > 0
        ? opts.p2pListen
        : ["/ip4/0.0.0.0/tcp/39010"];
  return {
    hubOraclePolicyId: policyId,
    listenMultiaddrs,
    upstreamPeers: [
      ...opts.softFeedPeers,
      ...(parsedConfig?.softFeedPeers ?? []),
    ],
    allowedOperatorKeys,
  };
};

export type MgNodeCliRunResult =
  | Readonly<{ kind: "help" }>
  | Readonly<{ kind: "relay"; relay: SoftFeedRelay }>
  | Readonly<{ kind: "runtime"; runtime: MgNodeWorkerRuntime }>;

export const runMgNodeCli = async (
  argv: readonly string[],
  options: Readonly<{ registerSignals?: boolean }> = {},
): Promise<MgNodeCliRunResult> => {
  const registerSignals = options.registerSignals === true;
  const opts = parseMgNodeCliArgs(argv);
  if (opts.help) {
    process.stdout.write(MG_NODE_HELP_TEXT);
    return { kind: "help" };
  }
  if (opts.softFeedRelay) {
    const relay = await startSoftFeedRelay({
      ...resolveSoftFeedRelayStartOptions(opts),
      privateKey: (await relayIdentity(opts.dataDir)).privateKey,
    });
    process.stdout.write(
      `${JSON.stringify({
        event: "mg_node_soft_feed_relay_started",
        topic: relay.topic,
        peerId: relay.peerId,
        multiaddrs: relay.multiaddrs,
      })}\n`,
    );
    if (registerSignals) {
      const shutdownRelay = async () => {
        await relay.close();
        process.exit(0);
      };
      process.once("SIGINT", () => void shutdownRelay());
      process.once("SIGTERM", () => void shutdownRelay());
    }
    return { kind: "relay", relay };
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
      snapshotPeers: opts.snapshotPeers,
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
      ...(opts.maxSubmitTxCborBytes === undefined
        ? {}
        : { maxSubmitTxCborBytes: opts.maxSubmitTxCborBytes }),
    });
  } else if (opts.configPath !== undefined) {
    cfg = JSON.parse(readFileSync(opts.configPath, "utf8")) as MgNodeConfigFile;
  } else {
    throw new Error(
      "--manifest <path> or --config <path> is required to start mg-node",
    );
  }

  const validatedCfg = validateMgNodeConfigNumerics(cfg);
  const sequencers = [
    ...opts.sequencers,
    ...(cfg.sequencers ?? []).map(parseSequencerEndpointSpec),
  ];
  const p2pListen = [...opts.p2pListen, ...(cfg.p2pListen ?? [])];
  const softFeedEnabled = mgNodeSoftFeedEnabled(opts, cfg);
  const softFeedPeers = [...opts.softFeedPeers, ...(cfg.softFeedPeers ?? [])];
  const forwardClientIp = opts.forwardClientIp || cfg.forwardClientIp === true;
  const submitLocalAddress = opts.submitLocalAddress ?? cfg.submitLocalAddress;
  const submitBatchEnabled =
    opts.submitBatchEnabled && cfg.submitBatchEnabled !== false;
  const submitBatchWindowMs =
    opts.submitBatchWindowMs ?? validatedCfg.submitBatchWindowMs;
  const submitBatchMaxTxs =
    opts.submitBatchMaxTxs ?? validatedCfg.submitBatchMaxTxs;
  const softFeedMaxTxs = opts.softFeedMaxTxs ?? validatedCfg.softFeedMaxTxs;
  const softFeedMaxOutputs =
    opts.softFeedMaxOutputs ?? validatedCfg.softFeedMaxOutputs;
  const softFeedMaxBytes =
    opts.softFeedMaxBytes ?? validatedCfg.softFeedMaxBytes;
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
      archive: opts.archive,
      p2pListen,
      syncIntervalMs: opts.syncIntervalMs,
      softFeedEnabled,
    },
    http: {
      host: opts.httpHost,
      port: opts.httpPort,
      ...(opts.httpSocketPath === undefined
        ? {}
        : { socketPath: opts.httpSocketPath }),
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
      ...(softFeedMaxTxs === undefined ? {} : { maxSoftTxs: softFeedMaxTxs }),
      ...(softFeedMaxOutputs === undefined
        ? {}
        : { maxSoftOutputs: softFeedMaxOutputs }),
      ...(softFeedMaxBytes === undefined
        ? {}
        : { maxSoftBytes: softFeedMaxBytes }),
    },
    ...(opts.metricsListen === undefined
      ? {}
      : { metrics: opts.metricsListen }),
    onDisputed: ({ headerHash, kind, detail }) => {
      process.stderr.write(
        `mg-node refuses landed block ${headerHash} (${kind}): ${detail}\n`,
      );
    },
    onWorkerExit: (error) => {
      process.stderr.write(error.message + "\n");
      if (registerSignals) process.exit(1);
    },
    onSyncError: (message) => {
      process.stderr.write(`mg-node sync error: ${message}\n`);
    },
  });

  process.stdout.write(
    `${JSON.stringify({
      event: "mg_node_started",
      http: runtime.httpAddress,
      metrics: runtime.metricsAddress,
      peerId: runtime.peerId,
      multiaddrs: runtime.multiaddrs,
      softFeed: softFeedEnabled,
    })}\n`,
  );

  if (registerSignals) {
    const shutdown = async () => {
      await runtime.close();
      process.exit(0);
    };
    process.once("SIGINT", () => void shutdown());
    process.once("SIGTERM", () => void shutdown());
  }
  return { kind: "runtime", runtime };
};

const isCliEntrypoint = (): boolean => {
  const entry = process.argv[1];
  if (entry === undefined) return false;
  try {
    return realpathSync(entry) === realpathSync(fileURLToPath(import.meta.url));
  } catch {
    return false;
  }
};

if (isCliEntrypoint()) {
  runMgNodeCli(process.argv.slice(2), { registerSignals: true }).catch(
    (error) => {
      process.stderr.write(
        `mg-node error: ${error instanceof Error ? error.message : String(error)}\n`,
      );
      process.exit(1);
    },
  );
}
