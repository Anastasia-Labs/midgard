import type { ReplicaScriptVerificationMode } from "@al-ft/midgard-replica";

import {
  parseSequencerEndpointSpec,
  type SequencerEndpoint,
} from "./submit/router.js";

export type MgNodeCliOptions = Readonly<{
  configPath?: string;
  dataDir: string;
  httpHost: string;
  httpPort: number;
  verifyScripts: ReplicaScriptVerificationMode;
  indexHistory: boolean;
  archive: boolean;
  sequencers: readonly SequencerEndpoint[];
  p2pListen: readonly string[];
  softFeed: boolean;
  softFeedPeers: readonly string[];
  forwardClientIp: boolean;
  syncIntervalMs: number;
  help: boolean;
}>;

export const MG_NODE_HELP_TEXT = `Usage: mg-node [options]

Keyless Midgard L2 replica, bounded SQLite read projection, public HTTP RPC,
local Rust UPLC evaluator (/tx/evaluate), multi-operator /submit router, and
libp2p retained-DA / ledger-snapshot peer server.

Options:
  --config <path>             Deployment & L1 follower JSON config file
  --data-dir <path>           SQLite data directory (default: ./mg-node-data)
  --http-host <host>          HTTP listen host (default: 127.0.0.1)
  --http-port <port>          HTTP listen port (default: 3001)
  --verify-scripts <mode>     Plutus verification mode: full | optimistic (default: full)
  --index-history             Enable opt-in address_history indexing (GET /txs)
  --archive                   Disable tx/DA retention pruning and enable --index-history
  --sequencer-url <spec>      Upstream mg-sequencer URL or <operatorKey>=<url> (repeatable)
  --p2p-listen <multiaddr>    Libp2p listen multiaddr for peer DA/snapshot serving (repeatable)
  --soft-feed                 Enable opt-in ephemeral libp2p soft-confirmation overlay
  --soft-feed-peer <maddr>    Libp2p multiaddr to dial for soft-feed GossipSub (repeatable)
  --forward-client-ip         Forward X-Midgard-Client-IP to upstream mg-sequencer
  --sync-interval-ms <ms>     L1+DA sync poll interval in ms (default: 1000)
  -h, --help                  Show this help message
`;

export const parseMgNodeCliArgs = (
  argv: readonly string[],
): MgNodeCliOptions => {
  let configPath: string | undefined;
  let dataDir = "./mg-node-data";
  let httpHost = "127.0.0.1";
  let httpPort = 3001;
  let verifyScripts: ReplicaScriptVerificationMode = "full";
  let indexHistory = false;
  let archive = false;
  const sequencers: SequencerEndpoint[] = [];
  const p2pListen: string[] = [];
  let softFeed = false;
  const softFeedPeers: string[] = [];
  let forwardClientIp = false;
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
    } else if (arg === "--index-history") {
      indexHistory = true;
    } else if (arg === "--archive") {
      archive = true;
      indexHistory = true;
    } else if (arg === "--sequencer-url") {
      sequencers.push(parseSequencerEndpointSpec(nextValue(i, arg)));
      i += 1;
    } else if (arg === "--p2p-listen") {
      p2pListen.push(nextValue(i, arg));
      i += 1;
    } else if (arg === "--soft-feed") {
      softFeed = true;
    } else if (arg === "--soft-feed-peer") {
      softFeedPeers.push(nextValue(i, arg));
      i += 1;
    } else if (arg === "--forward-client-ip") {
      forwardClientIp = true;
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
    dataDir,
    httpHost,
    httpPort,
    verifyScripts,
    indexHistory,
    archive,
    sequencers,
    p2pListen,
    softFeed,
    softFeedPeers,
    forwardClientIp,
    syncIntervalMs,
    help,
  };
};
