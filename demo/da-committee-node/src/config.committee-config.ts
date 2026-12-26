import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { type DeploymentManifestAvailabilityChallenge } from "@al-ft/midgard-core/deployment-manifest-identity";
import { type L1Origin } from "@al-ft/midgard-core/l1-origin";

import type { NativeTrieBuilderConfig } from "./config.member-settings.js";
import { type MidgardNodeDeployment } from "./l1/deployment.deployment-contract.js";

export type DaParamsConfig = {
  readonly committeeHex: string;
  readonly committeeSignersHash: string;
  readonly threshold: number;
};

export type LocalStateConfig = {
  readonly kind: "database";
  readonly url: string;
};

/** The Cardano network the committee's node runs, by its magic. */
export type CardanoL1SourceConfig = {
  readonly networkMagic: number;
};

/**
 * The committee's local node: its socket, configuration and the native
 * transport binary the L1 follower reads and submits through.
 */
export type NativeLedgerConfig = {
  readonly authorityNodeId: string;
  readonly socketPath: string;
  readonly nodeConfigPath: string;
  readonly binaryPath: string;
};

export type CommitteeConfig = {
  readonly network: string;
  readonly deploymentManifestPath: string;
  readonly contractDeploymentInfoPath: string;
  readonly deploymentFingerprint: string;
  readonly deploymentManifestSha256: string;
  readonly deploymentManifest: Record<string, unknown>;
  readonly contractDeploymentInfo: Record<string, unknown>;
  readonly availabilityChallenge: DeploymentManifestAvailabilityChallenge;
  readonly midgardNodeDeployment: MidgardNodeDeployment;
  /** Absent when no local node ledger is configured; reward-account reads then fail closed. */
  readonly nativeLedger?: NativeLedgerConfig;
  /** The operator-configured L1 origin point (`L1_ORIGIN`); absent when unset. */
  readonly l1Origin?: L1Origin;
  /**
   * The verified deployment manifest's `l1Origin`: the local node tip the
   * deployer recorded before it signed the hub-oracle nonce. The follower
   * starts there when `L1_ORIGIN` is unset, and a store origin after it is
   * R3. Absent for a manifest without `l1Origin`.
   */
  readonly recordedL1Origin?: L1Origin;
  readonly finalityDepth: number;
  /** Signed recovery horizon, distinct from confirmation admission. */
  readonly automaticRecoveryMaxDepth: number;
  readonly daTransport: Libp2pDaTransportConfig;
  readonly libp2pPrivateKeySource?: string;
  readonly signerIndex?: number;
  readonly signerKeySource?: string;
  readonly availabilityJournalPath?: string;
  readonly availabilitySubmitterKeySource?: string;
  readonly localState: LocalStateConfig;
  /** The member's blob directory (`DA_BLOB_STORE_PATH`). */
  readonly blobStorePath: string;
  readonly nativeTrieBuilder: NativeTrieBuilderConfig;
  readonly daParams: DaParamsConfig;
  readonly daParamsGovernorPolicyId: string;
  readonly daParamsGovernorAddress: string;
  readonly stateQueuePolicyId: string;
  readonly stateQueueAddress: string;
  readonly hubOraclePolicyId: string;
  readonly correctionLockAddress: string;
  readonly apiHost: string;
  readonly apiPort: number;
  readonly pollIntervalMs: number;
  /**
   * Longest time the committee may run without a fresh authenticated L1 view
   * before `/readyz` names `l1_view_unavailable`; a single tick in flight
   * longer than it fails `/healthz` (`committee_tick_hung`) and, at the next
   * poll interval, exits the process non-zero.
   */
  readonly l1ViewFatalMs: number;
};

/**
 * The configuration a committee L1 client factory reads: the committee
 * configuration plus the configured network magic.
 */
export type CommitteeL1ClientConfig = CommitteeConfig & {
  readonly cardanoL1Source: Pick<CardanoL1SourceConfig, "networkMagic">;
};

export type LoadedCommitteeConfig = CommitteeConfig & {
  readonly cardanoL1Source: CardanoL1SourceConfig;
};

export type Libp2pDaRole =
  | "committee"
  | "producer"
  | "watcher"
  | "challenger"
  | "retrieval";

export type Libp2pDaTransportLimits = {
  readonly maxPayloadBytes: number;
  readonly maxInlineResponseBytes: number;
  readonly maxChunkBytes: number;
  readonly maxStreamsPerPeer: number;
  readonly requestTimeoutMs: number;
};

export type Libp2pDaGossipConfig = {
  readonly maxGossipMessageBytes: number;
};

export type Libp2pDaPeerConfig = {
  readonly signerIndex: number;
  readonly daVkey: string;
  readonly peerId: string;
  readonly multiaddrs: readonly string[];
  readonly roles: readonly Libp2pDaRole[];
};

export type Libp2pDaTransportConfig = {
  readonly kind: "libp2p";
  readonly deploymentFingerprint: string;
  readonly threshold: number;
  readonly listenMultiaddrs: readonly string[];
  readonly announceMultiaddrs: readonly string[];
  readonly bootstrapMultiaddrs: readonly string[];
  readonly gossip: Libp2pDaGossipConfig;
  readonly limits: Libp2pDaTransportLimits;
  readonly retentionDays: number;
  readonly peers: readonly Libp2pDaPeerConfig[];
  /**
   * The producers whose offers and manifests the member accepts: the stack's
   * own producer and every admitted one.
   */
  readonly producerPeerIds: readonly string[];
};

export type PublicRetainedDaConfig = {
  readonly peerId: string;
  readonly privateKeySource: string;
  readonly listenMultiaddrs: readonly string[];
  readonly announceMultiaddrs: readonly string[];
  readonly protocols: readonly string[];
  readonly limits: {
    readonly maxStreamsPerPeer: number;
    readonly maxInflightRequests: number;
    readonly maxInflightRequestsPerPeer: number;
    readonly requestTimeoutMs: number;
  };
};

/** Minimal authority set for the separate public retained-DA executable. */
export type PublicRetainedDaRuntimeConfig = {
  readonly deploymentFingerprint: string;
  readonly publicRetainedDa: PublicRetainedDaConfig;
  readonly blobStorePath: string;
  readonly databaseUrl: string;
  readonly databaseRole: string;
};

export type Env = Record<string, string | undefined>;

export const LIBP2P_DA_TRANSPORT_LIMITS = {
  maxPayloadBytes: MIDGARD_CONSENSUS_LIMITS.maxDaPayloadBytes,
  maxInlineResponseBytes: 1_048_576,
  maxChunkBytes: 1_048_576,
  maxStreamsPerPeer: 16,
  requestTimeoutMs: 15_000,
} as const satisfies Libp2pDaTransportLimits;

export const LIBP2P_DA_GOSSIP_MAX_MESSAGE_BYTES = 65_536;

export const LIBP2P_DA_MIN_RETENTION_DAYS = 15;
