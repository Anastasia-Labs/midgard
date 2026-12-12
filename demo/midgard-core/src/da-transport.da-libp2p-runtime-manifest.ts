import { MIDGARD_CONSENSUS_LIMITS } from "./consensus-profile.js";
import type { DeploymentProfile } from "./deployment-profile.js";
import { SELECTED_DEPLOYMENT_PROFILE } from "./generated-deployment-profiles.js";

export const DA_TRANSPORT_PROTOCOL_VERSION = 1 as const;

/** The deployment fingerprint is the hub-oracle policy id. */
export const DA_DEPLOYMENT_FINGERPRINT_LENGTH = 28;

export const DA_HEADER_HASH_LENGTH = 28;

export const DA_GOSSIP_SIGNATURE_LENGTH = 64;

export const DA_RUNTIME_MANIFEST_SCHEMA_VERSION =
  "midgard-da-libp2p-runtime-manifest-v1";

export const DA_PUBLIC_RETAINED_DA_PROFILE = "public-retained-da-v1" as const;

export const DA_PUBLIC_RETAINED_DA_ACCESS_POLICY =
  "any_noise_authenticated_peer" as const;

/** Read requests served by nodes. Blob announcements have a separate stream. */
export const DaRequestResponseProtocol = {
  manifestByHeader: "manifest-by-header",
  blobById: "blob-by-id",
  ledgerSnapshot: "ledger-snapshot",
} as const;

export type DaRequestResponseProtocol =
  (typeof DaRequestResponseProtocol)[keyof typeof DaRequestResponseProtocol];

/** The public retained-data service serves only these two requests. */
export const DA_PUBLIC_RETAINED_DA_PROTOCOLS = [
  DaRequestResponseProtocol.manifestByHeader,
  DaRequestResponseProtocol.blobById,
] as const;

/** Shared by the generated public listener and its readers across all protocols. */
export const DA_PUBLIC_RETAINED_DA_REQUESTS_PER_PEER = 2;

export const DA_TRANSPORT_LIMITS = {
  maxPayloadBytes: MIDGARD_CONSENSUS_LIMITS.maxDaPayloadBytes,
  maxInlineResponseBytes: 1_048_576,
  maxChunkBytes: 1_048_576,
  maxGossipMessageBytes: 65_536,
  maxStreamsPerPeer: 16,
  requestTimeoutMs: 15_000,
  minimumRetentionDays: 15,
} as const;

/** The history period promised by the selected deployment for DA bootstrap. */
export const deploymentDaRetentionDays = (
  profile: DeploymentProfile = SELECTED_DEPLOYMENT_PROFILE,
): number =>
  "da_transport" in profile
    ? profile.da_transport.retention_days
    : DA_TRANSPORT_LIMITS.minimumRetentionDays;

export type DaLibp2pRuntimeManifest = {
  readonly schemaVersion: typeof DA_RUNTIME_MANIFEST_SCHEMA_VERSION;
  readonly network: string;
  readonly deployment: {
    readonly fingerprint: string;
  };
  readonly runtime_topology:
    | {
        readonly target: "producer";
        readonly profile: string;
        readonly producer_peer_id: string;
      }
    | {
        readonly target: "committee";
        readonly profile: string;
        readonly producer_peer_id: string;
        /** Every other producer whose offers and manifests the member accepts. */
        readonly admitted_producer_peer_ids: readonly string[];
        readonly local_signer_index: number;
      };
  readonly da_transport: {
    readonly kind: "libp2p";
    readonly no_http_da_transport: true;
    readonly listen_multiaddrs: readonly string[];
    readonly announce_multiaddrs: readonly string[];
    readonly bootstrap_multiaddrs: readonly string[];
    readonly gossip: {
      readonly strict_sign: true;
      readonly emit_self: false;
      readonly allowed_topics_only: true;
      readonly max_gossip_message_bytes: number;
    };
    readonly limits: {
      readonly max_payload_bytes: number;
      readonly max_inline_response_bytes: number;
      readonly max_chunk_bytes: number;
      readonly max_streams_per_peer: number;
      readonly request_timeout_ms: number;
    };
    readonly retention_days: number;
  };
  readonly public_retained_da: {
    readonly profile: typeof DA_PUBLIC_RETAINED_DA_PROFILE;
    readonly access_policy: typeof DA_PUBLIC_RETAINED_DA_ACCESS_POLICY;
    /** A dedicated, non-committee Noise identity. */
    readonly peer_id: string;
    readonly listen_multiaddrs: readonly string[];
    readonly announce_multiaddrs: readonly string[];
    readonly protocols: readonly (typeof DA_PUBLIC_RETAINED_DA_PROTOCOLS)[number][];
    readonly limits: {
      readonly max_streams_per_peer: number;
      readonly max_inflight_requests: number;
      readonly max_inflight_requests_per_peer: number;
      readonly request_timeout_ms: number;
    };
  };
  readonly da_committee: {
    readonly threshold: number;
    readonly members: readonly {
      readonly signer_index: number;
      readonly da_vkey: string;
      readonly peer_id: string;
      readonly multiaddrs: readonly string[];
      readonly roles: readonly string[];
    }[];
  };
};
