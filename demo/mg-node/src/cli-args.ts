import type { ReplicaScriptVerificationMode } from "@al-ft/midgard-replica";

import {
  DEFAULT_MAX_SOFT_BYTES,
  DEFAULT_MAX_SOFT_OUTPUTS,
  DEFAULT_MAX_SOFT_TXS,
} from "./soft-feed/overlay.helpers.js";
import {
  parseSequencerEndpointSpec,
  type SequencerEndpoint,
} from "./submit/router.js";

export type MgNodeCliOptions = Readonly<{
  configPath?: string;
  manifestPath?: string;
  daManifestPath?: string;
  daPeers: readonly string[];
  snapshotPeers: readonly string[];
  nodeSocketPath?: string;
  nodeConfigPath?: string;
  transportBinaryPath?: string;
  networkMagic?: number;
  l1Origin?: string;
  celestiaRpcUrl?: string;
  celestiaAuthToken?: string;
  minFeeA?: string;
  minFeeB?: string;
  maxSubmitTxCborBytes?: number;
  dataDir: string;
  httpHost: string;
  httpPort: number;
  httpSocketPath?: string;
  metricsListen?: Readonly<{ host: string; port: number }>;
  verifyScripts: ReplicaScriptVerificationMode;
  archive: boolean;
  sequencers: readonly SequencerEndpoint[];
  p2pListen: readonly string[];
  softFeed: boolean;
  softFeedPeers: readonly string[];
  softFeedMaxTxs?: number;
  softFeedMaxOutputs?: number;
  softFeedMaxBytes?: number;
  softFeedRelay: boolean;
  softFeedRelayListen: readonly string[];
  softFeedRelayAllowedOperators: readonly string[];
  hubOraclePolicyId?: string;
  forwardClientIp: boolean;
  trustedProxyPeers: readonly string[];
  submitLocalAddress?: string;
  submitBatchEnabled: boolean;
  submitBatchWindowMs?: number;
  submitBatchMaxTxs?: number;
  syncIntervalMs: number;
  help: boolean;
}>;

export const MG_NODE_HELP_TEXT = `Usage: mg-node [options]

Keyless Midgard L2 replica, bounded SQLite read projection, public HTTP RPC,
local Rust UPLC evaluator (/tx/evaluate), multi-operator /submit router, and
libp2p retained-DA / ledger-snapshot peer server.

Options:
  --manifest <path>           Finalized contract-deployment-info.json (derives config automatically)
  --config <path>             Explicit deployment & L1 follower JSON config file (alternative to --manifest)
  --da-manifest <path>        Committee DA runtime manifest (committee-v1; or MIDGARD_DEPLOYMENT_MANIFEST_PATH)
  --da-peer <spec>            Public DA peer multiaddr or <id>=<multiaddr> (repeatable)
  --snapshot-peer <spec>      Node that serves the confirmed ledger to an empty data dir, as --da-peer (repeatable)
  --node-socket <path>        Local Cardano node socket path (or L1_NODE_SOCKET_PATH)
  --node-config <path>        Local Cardano node config.json for networkMagic (or L1_NODE_CONFIG_PATH)
  --transport-binary <path>   midgard-l1-node-transport binary (or L1_NODE_TRANSPORT_BINARY_PATH)
  --network-magic <int>       Cardano network magic override (defaults from --node-config or network)
  --l1-origin <slot.hash>     Override deployment L1 origin (or L1_ORIGIN / manifest.l1Origin)
  --celestia-rpc-url <url>    Celestia light/bridge RPC URL (celestia-v1; or CELESTIA_RPC_URL)
  --celestia-auth-token <tok> Celestia bearer token (or CELESTIA_AUTH_TOKEN / CELESTIA_AUTH_TOKEN_FILE)
  --min-fee-a <lovelace>      L2 min fee linear coefficient (or MIN_FEE_A)
  --min-fee-b <lovelace>      L2 min fee constant coefficient (or MIN_FEE_B)
  --max-submit-tx-cbor-bytes <n>  Largest transaction the operator accepts (default: the consensus limit)
  --data-dir <path>           State directory including relay identity (default: ./mg-node-data)
  --http-host <host>          HTTP listen host (default: 127.0.0.1)
  --http-port <port>          HTTP listen port (default: 3001)
  --http-socket <path>        Listen on this Unix socket instead of TCP, behind a reverse proxy
  --metrics-listen <host:port> Serve Prometheus GET /metrics here (off by default; not for public use)
  --verify-scripts <mode>     Plutus verification mode: full | optimistic (default: full)
  --archive                   Never prune transactions, events or DA payloads, and serve their history (GET /txs)
  --sequencer-url <spec>      Upstream mg-sequencer URL or <operatorKey>=<url> (repeatable)
  --p2p-listen <multiaddr>    Libp2p listen multiaddr for peer DA/snapshot serving (repeatable)
  --no-soft-feed              Disable the ephemeral libp2p soft-confirmation overlay (on by default)
  --soft-feed-peer <maddr>    Libp2p multiaddr to dial for soft-feed GossipSub (repeatable)
  --soft-feed-max-txs <n>     Max unconfirmed soft txs in overlay (default: ${DEFAULT_MAX_SOFT_TXS.toString()})
  --soft-feed-max-outputs <n> Max unconfirmed soft outputs in overlay (default: ${DEFAULT_MAX_SOFT_OUTPUTS.toString()})
  --soft-feed-max-bytes <n>   Max soft overlay data in bytes (default: ${DEFAULT_MAX_SOFT_BYTES.toString()})
  --soft-feed-relay           Run GossipSub soft-feed relay mode
  --soft-feed-relay-listen <maddr> Listen multiaddr for --soft-feed-relay (repeatable)
  --soft-feed-relay-allowed-operator <56-hex-vkh> Allowed operator key hash for --soft-feed-relay (repeatable)
  --hub-oracle-policy-id <hex> 28-byte hub-oracle policy id (for standalone --soft-feed-relay)
  --forward-client-ip         Forward X-Midgard-Client-IP to upstream mg-sequencer
  --trusted-proxy-peers <cidrs> Comma-separated reverse-proxy IP/CIDR list for X-Forwarded-For / X-Real-IP (repeatable; or MG_NODE_TRUSTED_PROXY_PEERS)
  --submit-local-address <ip> Optional source IP for outbound POST /submit sockets (e.g. 127.0.0.2)
  --submit-batch-window-ms <ms> Micro-batch coalescing flush window in ms (default: 5)
  --submit-batch-max-txs <n>  Max transactions per coalesced upstream batch (default: 128, max: 512)
  --no-submit-batch           Disable coalescing micro-batch forwarding (use direct per-tx POST /submit)
  --sync-interval-ms <ms>     L1+DA sync poll interval in ms (default: 1000)
  -h, --help                  Show this help message
`;

export const parseMgNodeCliArgs = (
  argv: readonly string[],
): MgNodeCliOptions => {
  let configPath: string | undefined;
  let manifestPath: string | undefined;
  let daManifestPath: string | undefined;
  const daPeers: string[] = [];
  const snapshotPeers: string[] = [];
  let nodeSocketPath: string | undefined;
  let nodeConfigPath: string | undefined;
  let transportBinaryPath: string | undefined;
  let networkMagic: number | undefined;
  let l1Origin: string | undefined;
  let celestiaRpcUrl: string | undefined;
  let celestiaAuthToken: string | undefined;
  let minFeeA: string | undefined;
  let minFeeB: string | undefined;
  let maxSubmitTxCborBytes: number | undefined;
  let dataDir = "./mg-node-data";
  let httpHost = "127.0.0.1";
  let httpPort = 3001;
  let httpSocketPath: string | undefined;
  let metricsListen: MgNodeCliOptions["metricsListen"];
  let verifyScripts: ReplicaScriptVerificationMode = "full";
  let archive = false;
  const sequencers: SequencerEndpoint[] = [];
  const p2pListen: string[] = [];
  let softFeed = true;
  const softFeedPeers: string[] = [];
  let softFeedMaxTxs: number | undefined;
  let softFeedMaxOutputs: number | undefined;
  let softFeedMaxBytes: number | undefined;
  let softFeedRelay = false;
  const softFeedRelayListen: string[] = [];
  const softFeedRelayAllowedOperators: string[] = [];
  let hubOraclePolicyId: string | undefined;
  let forwardClientIp = false;
  const trustedProxyPeers: string[] = [];
  let submitLocalAddress: string | undefined;
  let submitBatchEnabled = true;
  let submitBatchWindowMs: number | undefined;
  let submitBatchMaxTxs: number | undefined;
  let syncIntervalMs = 1_000;
  let help = false;

  const nextValue = (index: number, flag: string): string => {
    const val = argv[index + 1];
    if (val === undefined || val.startsWith("-")) {
      throw new Error(`Missing value for ${flag}`);
    }
    return val;
  };

  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]!;
    if (arg === "-h" || arg === "--help") {
      help = true;
    } else if (arg === "--config") {
      configPath = nextValue(i, arg);
      i += 1;
    } else if (arg === "--manifest") {
      manifestPath = nextValue(i, arg);
      i += 1;
    } else if (arg === "--da-manifest") {
      daManifestPath = nextValue(i, arg);
      i += 1;
    } else if (arg === "--da-peer") {
      daPeers.push(nextValue(i, arg));
      i += 1;
    } else if (arg === "--snapshot-peer") {
      snapshotPeers.push(nextValue(i, arg));
      i += 1;
    } else if (arg === "--node-socket") {
      nodeSocketPath = nextValue(i, arg);
      i += 1;
    } else if (arg === "--node-config") {
      nodeConfigPath = nextValue(i, arg);
      i += 1;
    } else if (arg === "--transport-binary") {
      transportBinaryPath = nextValue(i, arg);
      i += 1;
    } else if (arg === "--network-magic") {
      const parsed = Number(nextValue(i, arg));
      if (!Number.isSafeInteger(parsed) || parsed < 0) {
        throw new Error(`Invalid --network-magic: ${argv[i + 1]}`);
      }
      networkMagic = parsed;
      i += 1;
    } else if (arg === "--l1-origin") {
      l1Origin = nextValue(i, arg);
      i += 1;
    } else if (arg === "--celestia-rpc-url") {
      celestiaRpcUrl = nextValue(i, arg);
      i += 1;
    } else if (arg === "--celestia-auth-token") {
      celestiaAuthToken = nextValue(i, arg);
      i += 1;
    } else if (arg === "--min-fee-a") {
      minFeeA = nextValue(i, arg);
      i += 1;
    } else if (arg === "--min-fee-b") {
      minFeeB = nextValue(i, arg);
      i += 1;
    } else if (arg === "--max-submit-tx-cbor-bytes") {
      maxSubmitTxCborBytes = Number(nextValue(i, arg));
      i += 1;
    } else if (arg === "--data-dir") {
      dataDir = nextValue(i, arg);
      i += 1;
    } else if (arg === "--http-host") {
      httpHost = nextValue(i, arg);
      i += 1;
    } else if (arg === "--http-port") {
      const parsed = Number(nextValue(i, arg));
      if (!Number.isSafeInteger(parsed) || parsed < 0 || parsed > 65535) {
        throw new Error(`Invalid --http-port: ${argv[i + 1]}`);
      }
      httpPort = parsed;
      i += 1;
    } else if (arg === "--http-socket") {
      httpSocketPath = nextValue(i, arg);
      i += 1;
    } else if (arg === "--metrics-listen") {
      const value = nextValue(i, arg);
      const separator = value.lastIndexOf(":");
      const portText = value.slice(separator + 1);
      const port = Number(portText);
      if (separator < 1 || !/^\d+$/u.test(portText) || port > 65535) {
        throw new Error(
          `Invalid --metrics-listen (expected host:port): ${value}`,
        );
      }
      metricsListen = { host: value.slice(0, separator), port };
      i += 1;
    } else if (
      arg === "--verify-scripts" ||
      arg.startsWith("--verify-scripts=")
    ) {
      const mode = arg.includes("=")
        ? arg.slice(arg.indexOf("=") + 1)
        : nextValue(i, "--verify-scripts");
      if (!arg.includes("=")) i += 1;
      if (mode !== "full" && mode !== "optimistic") {
        throw new Error(`Invalid --verify-scripts mode: ${mode}`);
      }
      verifyScripts = mode;
    } else if (arg === "--archive") {
      archive = true;
    } else if (arg === "--sequencer-url") {
      sequencers.push(parseSequencerEndpointSpec(nextValue(i, arg)));
      i += 1;
    } else if (arg === "--p2p-listen") {
      p2pListen.push(nextValue(i, arg));
      i += 1;
    } else if (arg === "--no-soft-feed") {
      softFeed = false;
    } else if (arg === "--soft-feed-peer") {
      softFeedPeers.push(nextValue(i, arg));
      i += 1;
    } else if (arg === "--soft-feed-max-txs") {
      const parsed = Number(nextValue(i, arg));
      if (!Number.isSafeInteger(parsed) || parsed <= 0) {
        throw new Error(`Invalid --soft-feed-max-txs: ${argv[i + 1]}`);
      }
      softFeedMaxTxs = parsed;
      i += 1;
    } else if (arg === "--soft-feed-max-outputs") {
      const parsed = Number(nextValue(i, arg));
      if (!Number.isSafeInteger(parsed) || parsed <= 0) {
        throw new Error(`Invalid --soft-feed-max-outputs: ${argv[i + 1]}`);
      }
      softFeedMaxOutputs = parsed;
      i += 1;
    } else if (arg === "--soft-feed-max-bytes") {
      const parsed = Number(nextValue(i, arg));
      if (!Number.isSafeInteger(parsed) || parsed <= 0) {
        throw new Error(`Invalid --soft-feed-max-bytes: ${argv[i + 1]}`);
      }
      softFeedMaxBytes = parsed;
      i += 1;
    } else if (arg === "--soft-feed-relay") {
      softFeedRelay = true;
    } else if (arg === "--soft-feed-relay-listen") {
      softFeedRelayListen.push(nextValue(i, arg));
      i += 1;
    } else if (arg === "--soft-feed-relay-allowed-operator") {
      const rawKey = nextValue(i, arg).trim().toLowerCase();
      if (!/^[0-9a-f]{56}$/u.test(rawKey)) {
        throw new Error(
          `Invalid --soft-feed-relay-allowed-operator (expected 56-hex operator vkh): ${argv[i + 1]}`,
        );
      }
      softFeedRelayAllowedOperators.push(rawKey);
      i += 1;
    } else if (arg === "--hub-oracle-policy-id") {
      hubOraclePolicyId = nextValue(i, arg);
      i += 1;
    } else if (arg === "--forward-client-ip") {
      forwardClientIp = true;
    } else if (arg === "--trusted-proxy-peers") {
      trustedProxyPeers.push(nextValue(i, arg));
      i += 1;
    } else if (arg === "--submit-local-address") {
      submitLocalAddress = nextValue(i, arg);
      i += 1;
    } else if (arg === "--no-submit-batch") {
      submitBatchEnabled = false;
    } else if (arg === "--submit-batch-window-ms") {
      const parsed = Number(nextValue(i, arg));
      if (!Number.isSafeInteger(parsed) || parsed < 0 || parsed > 1_000) {
        throw new Error(`Invalid --submit-batch-window-ms: ${argv[i + 1]}`);
      }
      submitBatchWindowMs = parsed;
      i += 1;
    } else if (arg === "--submit-batch-max-txs") {
      const parsed = Number(nextValue(i, arg));
      if (!Number.isSafeInteger(parsed) || parsed < 1 || parsed > 512) {
        throw new Error(`Invalid --submit-batch-max-txs: ${argv[i + 1]}`);
      }
      submitBatchMaxTxs = parsed;
      i += 1;
    } else if (arg === "--sync-interval-ms") {
      const parsed = Number(nextValue(i, arg));
      if (!Number.isSafeInteger(parsed) || parsed <= 0) {
        throw new Error(`Invalid --sync-interval-ms: ${argv[i + 1]}`);
      }
      syncIntervalMs = parsed;
      i += 1;
    } else {
      throw new Error(`Unknown argument: ${arg}`);
    }
  }

  return {
    ...(configPath === undefined ? {} : { configPath }),
    ...(manifestPath === undefined ? {} : { manifestPath }),
    ...(daManifestPath === undefined ? {} : { daManifestPath }),
    daPeers,
    snapshotPeers,
    ...(nodeSocketPath === undefined ? {} : { nodeSocketPath }),
    ...(nodeConfigPath === undefined ? {} : { nodeConfigPath }),
    ...(transportBinaryPath === undefined ? {} : { transportBinaryPath }),
    ...(networkMagic === undefined ? {} : { networkMagic }),
    ...(l1Origin === undefined ? {} : { l1Origin }),
    ...(celestiaRpcUrl === undefined ? {} : { celestiaRpcUrl }),
    ...(celestiaAuthToken === undefined ? {} : { celestiaAuthToken }),
    ...(minFeeA === undefined ? {} : { minFeeA }),
    ...(minFeeB === undefined ? {} : { minFeeB }),
    ...(maxSubmitTxCborBytes === undefined ? {} : { maxSubmitTxCborBytes }),
    dataDir,
    httpHost,
    httpPort,
    ...(httpSocketPath === undefined ? {} : { httpSocketPath }),
    ...(metricsListen === undefined ? {} : { metricsListen }),
    verifyScripts,
    archive,
    sequencers,
    p2pListen,
    softFeed,
    softFeedPeers,
    ...(softFeedMaxTxs === undefined ? {} : { softFeedMaxTxs }),
    ...(softFeedMaxOutputs === undefined ? {} : { softFeedMaxOutputs }),
    ...(softFeedMaxBytes === undefined ? {} : { softFeedMaxBytes }),
    softFeedRelay,
    softFeedRelayListen,
    softFeedRelayAllowedOperators,
    ...(hubOraclePolicyId === undefined ? {} : { hubOraclePolicyId }),
    forwardClientIp,
    trustedProxyPeers,
    ...(submitLocalAddress === undefined ? {} : { submitLocalAddress }),
    submitBatchEnabled,
    ...(submitBatchWindowMs === undefined ? {} : { submitBatchWindowMs }),
    ...(submitBatchMaxTxs === undefined ? {} : { submitBatchMaxTxs }),
    syncIntervalMs,
    help,
  };
};
