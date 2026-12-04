import { readFileSync } from "node:fs";
import { dirname, isAbsolute, resolve } from "node:path";

import type { DeploymentManifestDa } from "@al-ft/midgard-core/deployment-manifest-identity";
import type { EventProjectionConfig } from "@al-ft/midgard-l1-follower/events";
import type { ReplicaPublicDaPeer } from "@al-ft/midgard-replica";
import type {
  WatcherObservationAuthority,
  WatcherProjectionDeployment,
  WatcherUserEventScripts,
} from "@al-ft/midgard-replica/l1-follower";
import {
  credentialToAddress,
  getAddressDetails,
  type Network,
  scriptHashToCredential,
} from "@lucid-evolution/lucid";

export type MgNodeConfigFile = Readonly<{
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

export type MgNodeManifestOverrides = Readonly<{
  manifestPath: string;
  daManifestPath?: string;
  daPeers?: readonly string[];
  nodeSocketPath?: string;
  nodeConfigPath?: string;
  transportBinaryPath?: string;
  networkMagic?: number;
  l1Origin?: string;
  celestiaRpcUrl?: string;
  celestiaAuthToken?: string;
  minFeeA?: string;
  minFeeB?: string;
  env?: NodeJS.ProcessEnv;
}>;

export type RawManifestContract = { readonly scriptHash?: unknown };
export type RawManifest = {
  readonly network?: unknown;
  readonly artifacts?: { readonly blueprintHash?: unknown };
  readonly hubOracleOneShot?: {
    readonly txHash?: unknown;
    readonly outputIndex?: unknown;
    readonly outRef?: unknown;
  };
  readonly contracts?: Record<string, RawManifestContract>;
  readonly da?: DeploymentManifestDa;
  readonly l1Finality?: {
    readonly confirmationDepth?: unknown;
    readonly automaticRecoveryMaxDepth?: unknown;
  };
  readonly l1SlotConfig?: {
    readonly zeroTime?: unknown;
    readonly zeroSlot?: unknown;
    readonly slotLength?: unknown;
  };
  readonly l1Origin?: { readonly slot?: unknown; readonly blockHash?: unknown };
  readonly consensusProfileDigest?: unknown;
  readonly availabilityChallenge?: {
    readonly responseGeometry?: {
      readonly chunkByteLength?: unknown;
      readonly trancheByteLength?: unknown;
      readonly maxTrancheCount?: unknown;
    };
  } | null;
  readonly deploymentProfile?: {
    readonly timing?: {
      readonly event_wait_ms?: unknown;
      readonly max_validity_range_ms?: unknown;
      readonly ledger_retention_ms?: unknown;
      readonly block_maturity_ms?: unknown;
    };
  };
};

export const NETWORK_DEFAULT_MAGIC: Partial<Record<Network, number>> = {
  Mainnet: 764824073,
  Preprod: 1,
  Preview: 2,
};

export const requireHash = (
  contracts: Record<string, RawManifestContract>,
  name: string,
): string => {
  const hash = contracts[name]?.scriptHash;
  if (typeof hash !== "string" || !/^[0-9a-f]{56}$/iu.test(hash)) {
    throw new Error(
      `Manifest is missing 28-byte scriptHash for contracts.${name}`,
    );
  }
  return hash.toLowerCase();
};

export const optionalHash = (
  contracts: Record<string, RawManifestContract>,
  name: string,
): string | undefined => {
  const hash = contracts[name]?.scriptHash;
  if (hash === undefined) return undefined;
  if (typeof hash !== "string" || !/^[0-9a-f]{56}$/iu.test(hash)) {
    throw new Error(`Manifest has invalid scriptHash for contracts.${name}`);
  }
  return hash.toLowerCase();
};

export const scriptAddressHex = (
  network: Network,
  scriptHash: string,
): string =>
  getAddressDetails(
    credentialToAddress(network, scriptHashToCredential(scriptHash)),
  ).address.hex.toLowerCase();

export const peerIdFromMultiaddr = (multiaddr: string): string => {
  const match = /\/p2p\/([^/]+)$/u.exec(multiaddr.trim());
  if (!match?.[1]) {
    throw new Error(
      `DA peer multiaddr must end in /p2p/<peerId>, got ${JSON.stringify(multiaddr)}`,
    );
  }
  return match[1];
};

export const parseDaPeerSpec = (spec: string): ReplicaPublicDaPeer => {
  const eq = spec.indexOf("=");
  const identity = eq > 0 ? spec.slice(0, eq).trim() : undefined;
  const multiaddr = (eq > 0 ? spec.slice(eq + 1) : spec).trim();
  const peerId = peerIdFromMultiaddr(multiaddr);
  return { identity: identity || peerId, peerId, multiaddr };
};

export const readNetworkMagicFromNodeConfig = (
  nodeConfigPath: string,
): number => {
  const config = JSON.parse(readFileSync(nodeConfigPath, "utf8")) as {
    ShelleyGenesisFile?: unknown;
    networkMagic?: unknown;
  };
  if (
    typeof config.networkMagic === "number" &&
    Number.isSafeInteger(config.networkMagic)
  ) {
    return config.networkMagic;
  }
  if (typeof config.ShelleyGenesisFile !== "string") {
    throw new Error(
      `${nodeConfigPath} must declare ShelleyGenesisFile (or pass --network-magic)`,
    );
  }
  const shelleyPath = isAbsolute(config.ShelleyGenesisFile)
    ? config.ShelleyGenesisFile
    : resolve(dirname(nodeConfigPath), config.ShelleyGenesisFile);
  const shelley = JSON.parse(readFileSync(shelleyPath, "utf8")) as {
    networkMagic?: unknown;
  };
  if (
    typeof shelley.networkMagic !== "number" ||
    !Number.isSafeInteger(shelley.networkMagic)
  ) {
    throw new Error(`${shelleyPath} is missing integer networkMagic`);
  }
  return shelley.networkMagic;
};

export const readDaManifestPeers = (
  daManifestPath: string,
): {
  readonly deploymentFingerprint?: string;
  readonly daPeers: readonly ReplicaPublicDaPeer[];
} => {
  const raw = JSON.parse(readFileSync(daManifestPath, "utf8")) as {
    deployment_fingerprint?: unknown;
    public_retained_da?: {
      peer_id?: unknown;
      announce_multiaddrs?: readonly unknown[];
    };
  };
  const deploymentFingerprint =
    typeof raw.deployment_fingerprint === "string"
      ? raw.deployment_fingerprint
      : undefined;
  const daPeers: ReplicaPublicDaPeer[] = [];
  const multiaddr = raw.public_retained_da?.announce_multiaddrs?.find(
    (entry): entry is string => typeof entry === "string" && entry.length > 0,
  );
  if (multiaddr !== undefined) {
    const peerId =
      typeof raw.public_retained_da?.peer_id === "string"
        ? raw.public_retained_da.peer_id
        : peerIdFromMultiaddr(multiaddr);
    daPeers.push({ identity: "public-retained-da", peerId, multiaddr });
  }
  return {
    ...(deploymentFingerprint === undefined ? {} : { deploymentFingerprint }),
    daPeers,
  };
};
